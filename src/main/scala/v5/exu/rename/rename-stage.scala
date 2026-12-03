//******************************************************************************
// Copyright (c) 2012 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// RISCV Processor Datapath: Rename Logic
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// Supports 1-cycle and 2-cycle latencies. (aka, passthrough versus registers between ren1 and ren2).
//    - ren1: read the map tables and allocate a new physical register from the freelist.
//    - ren2: read the busy table for the physical operands.
//
// Ren1 data is provided as an output to be fed directly into the ROB.

package boom.v5.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v5.common._
import boom.v5.util._

/**
 * IO bundle to interface with the Register Rename logic
 *
 * @param plWidth pipeline width
 * @param numIntPregs number of int physical registers
 * @param numFpPregs number of FP physical registers
 * @param numWbPorts number of int writeback ports
 * @param numWbPorts number of FP writeback ports
 */
class RenameStageIO(
  val plWidth: Int,
  val numPhysRegs: Int,
  val numWbPorts: Int)
  (implicit p: Parameters) extends BoomBundle


/**
 * IO bundle to debug the rename stage
 */
class DebugRenameStageIO(val numPhysRegs: Int)(implicit p: Parameters) extends BoomBundle
{
  val freelist  = Bits(numPhysRegs.W)
  val isprlist  = Bits(numPhysRegs.W)
  val busytable = UInt(numPhysRegs.W)
}

abstract class AbstractRenameStage(
  plWidth: Int,
  numPhysRegs: Int,
  numWbPorts: Int)
  (implicit p: Parameters) extends BoomModule
{
  val io = IO(new Bundle {
    val ren_stalls = Output(Vec(plWidth, Bool()))

    val kill = Input(Bool())

    val dec_fire  = Input(Vec(plWidth, Bool())) // will commit state updates
    val dec_uops  = Input(Vec(plWidth, new MicroOp()))

    // physical specifiers available AND busy/ready status available.
    val ren2_mask = Vec(plWidth, Output(Bool())) // mask of valid instructions
    val ren2_uops = Vec(plWidth, Output(new MicroOp()))

    // branch resolution (execute)
    val brupdate = Input(new BrUpdateInfo())

    val dis_fire  = Input(Vec(coreWidth, Bool()))
    val dis_ready = Input(Bool())
    // FastIssue: dispatch slot w issued in its dispatch cycle with a same-cycle fast wakeup of its pdst
    val dis_fast_issued = Input(Vec(plWidth, Bool()))

    // wakeup ports
    val wakeups = Flipped(Vec(numWbPorts, Valid(new ExeUnitResp(xLen))))

    // commit stage
    val com_valids = Input(Vec(plWidth, Bool()))
    val com_uops = Input(Vec(plWidth, new MicroOp()))
    val rbk_valids = Input(Vec(plWidth, Bool()))
    val rollback = Input(Bool())
    val fast_flush = Input(Bool())   // FastRecovery (FastFlushRestore): restore from the committed state this cycle

    val debug_rob_empty = Input(Bool())
    val debug = Output(new DebugRenameStageIO(numPhysRegs))

    val tma_kill_machine_clear = Output(UInt(log2Ceil(plWidth + 1).W))
    val tma_kill_branch_mispredict = Output(UInt(log2Ceil(plWidth + 1).W))
  })

  io.ren_stalls.foreach(_ := false.B)
  io.debug := DontCare

  def BypassAllocations(uop: MicroOp, older_uops: Seq[MicroOp], alloc_reqs: Seq[Bool]): MicroOp

  //-------------------------------------------------------------
  // Pipeline State & Wires

  // Stage 1
  val ren1_fire       = Wire(Vec(plWidth, Bool()))
  val ren1_uops       = Wire(Vec(plWidth, new MicroOp))


  // Stage 2
  val ren2_fire       = io.dis_fire
  val ren2_ready      = io.dis_ready
  val ren2_valids     = Wire(Vec(plWidth, Bool()))
  val ren2_uops       = Wire(Vec(plWidth, new MicroOp))
  val ren2_alloc_reqs = Wire(Vec(plWidth, Bool()))


  //-------------------------------------------------------------
  // pipeline registers

  for (w <- 0 until plWidth) {
    ren1_fire(w)          := io.dec_fire(w)
    ren1_uops(w)          := io.dec_uops(w)
  }

  

  for (w <- 0 until plWidth) {
    val r_valid  = RegInit(false.B)
    val r_uop    = Reg(new MicroOp)
    val next_uop = Wire(new MicroOp)

    next_uop := r_uop

    when (io.kill) {
      r_valid := false.B
    } .elsewhen (ren2_ready) {
      r_valid := ren1_fire(w)
      next_uop := ren1_uops(w)
    } .otherwise {
      r_valid := r_valid && !ren2_fire(w) // clear bit if uop gets dispatched
      next_uop := r_uop
    }

    r_uop := GetNewUopAndBrMask(BypassAllocations(next_uop, ren2_uops, ren2_alloc_reqs), io.brupdate)

    ren2_valids(w) := r_valid
    ren2_uops(w)   := r_uop
  }

  //-------------------------------------------------------------
  // Outputs

  io.ren2_mask := ren2_valids
  io.tma_kill_machine_clear := Mux(io.kill, PopCount(ren2_valids.asUInt), 0.U)
  io.tma_kill_branch_mispredict := Mux(io.kill, 0.U, PopCount((0 until plWidth).map(w =>
    ren2_valids(w) && IsKilledByBranch(io.brupdate, ren2_uops(w).br_mask))))


}


/**
 * Rename stage that connets the map table, free list, and busy table.
 * Can be used in both the FP pipeline and the normal execute pipeline.
 *
 * @param plWidth pipeline width
 * @param numWbPorts number of int writeback ports
 * @param numWbPorts number of FP writeback ports
 */
class RenameStage(
  plWidth: Int,
  numPhysRegs: Int,
  numWbPorts: Int,
  float: Boolean)
(implicit p: Parameters) extends AbstractRenameStage(plWidth, numPhysRegs, numWbPorts)(p)
{
  val pregSz = log2Ceil(numPhysRegs)
  val rtype = if (float) RT_FLT else RT_FIX

  //-------------------------------------------------------------
  // Helper Functions

  def BypassAllocations(uop: MicroOp, older_uops: Seq[MicroOp], alloc_reqs: Seq[Bool]): MicroOp = {
    val bypassed_uop = Wire(new MicroOp)
    bypassed_uop := uop

    val bypass_hits_rs1 = (older_uops zip alloc_reqs) map { case (r,a) => a && r.ldst === uop.lrs1 }
    val bypass_hits_rs2 = (older_uops zip alloc_reqs) map { case (r,a) => a && r.ldst === uop.lrs2 }
    val bypass_hits_rs3 = (older_uops zip alloc_reqs) map { case (r,a) => a && r.ldst === uop.lrs3 }
    val bypass_hits_dst = (older_uops zip alloc_reqs) map { case (r,a) => a && r.ldst === uop.ldst }

    val bypass_sel_rs1 = PriorityEncoderOH(bypass_hits_rs1.reverse).reverse
    val bypass_sel_rs2 = PriorityEncoderOH(bypass_hits_rs2.reverse).reverse
    val bypass_sel_rs3 = PriorityEncoderOH(bypass_hits_rs3.reverse).reverse
    val bypass_sel_dst = PriorityEncoderOH(bypass_hits_dst.reverse).reverse

    val do_bypass_rs1 = bypass_hits_rs1.reduce(_||_)
    val do_bypass_rs2 = bypass_hits_rs2.reduce(_||_)
    val do_bypass_rs3 = bypass_hits_rs3.reduce(_||_)
    val do_bypass_dst = bypass_hits_dst.reduce(_||_)

    val bypass_pdsts = older_uops.map(_.pdst)

    when (do_bypass_rs1) { bypassed_uop.prs1       := Mux1H(bypass_sel_rs1, bypass_pdsts) }
    when (do_bypass_rs2) { bypassed_uop.prs2       := Mux1H(bypass_sel_rs2, bypass_pdsts) }
    when (do_bypass_rs3) { bypassed_uop.prs3       := Mux1H(bypass_sel_rs3, bypass_pdsts) }
    when (do_bypass_dst) { bypassed_uop.stale_pdst := Mux1H(bypass_sel_dst, bypass_pdsts) }

    bypassed_uop.prs1_busy := uop.prs1_busy || do_bypass_rs1
    bypassed_uop.prs2_busy := uop.prs2_busy || do_bypass_rs2
    bypassed_uop.prs3_busy := uop.prs3_busy || do_bypass_rs3

    if (!float) {
      bypassed_uop.prs3      := DontCare
      bypassed_uop.prs3_busy := false.B
    }

    bypassed_uop
  }

  //-------------------------------------------------------------
  // Rename Structures

  val maptable = Module(new RenameMapTable(
    plWidth,
    32,
    numPhysRegs,
    false,
    float))
  val freelist = Module(new RenameFreeList(
    plWidth,
    numPhysRegs,
    if (float) 32 else 31))
  val busytable = Module(new RenameBusyTable(
    plWidth,
    numPhysRegs,
    numWbPorts,
    false,
    float))



  val ren2_br_tags    = Wire(Vec(plWidth, Valid(UInt(brTagSz.W))))

  // Commit/Rollback
  val com_valids      = Wire(Vec(plWidth, Bool()))
  val rbk_valids      = Wire(Vec(plWidth, Bool()))

  for (w <- 0 until plWidth) {
    ren2_alloc_reqs(w)    := ren2_uops(w).ldst_val && ren2_uops(w).dst_rtype === rtype && ren2_fire(w)
    ren2_br_tags(w).valid := ren2_fire(w) && ren2_uops(w).allocate_brtag

    com_valids(w)         := io.com_uops(w).ldst_val && io.com_uops(w).dst_rtype === rtype && io.com_valids(w)
    rbk_valids(w)         := io.com_uops(w).ldst_val && io.com_uops(w).dst_rtype === rtype && io.rbk_valids(w)
    ren2_br_tags(w).bits  := ren2_uops(w).br_tag
  }

  //-------------------------------------------------------------
  // Rename Table

  // Maptable inputs.
  val map_reqs   = Wire(Vec(plWidth, new MapReq(lregSz)))
  val remap_reqs = Wire(Vec(plWidth, new RemapReq(lregSz, pregSz)))

  // Generate maptable requests.
  for ((((ren1,ren2),com),w) <- (ren1_uops zip ren2_uops zip io.com_uops.reverse).zipWithIndex) {
    map_reqs(w).lrs1 := ren1.lrs1
    map_reqs(w).lrs2 := ren1.lrs2
    map_reqs(w).lrs3 := ren1.lrs3
    map_reqs(w).ldst := ren1.ldst

    remap_reqs(w).ldst := Mux(io.rollback, com.ldst      , ren2.ldst)
    remap_reqs(w).pdst := Mux(io.rollback, com.stale_pdst, ren2.pdst)
  }
  ren2_alloc_reqs zip rbk_valids.reverse zip remap_reqs map {
    case ((a,r),rr) => rr.valid := a || r}

  // Hook up inputs.
  maptable.io.map_reqs    := map_reqs
  maptable.io.remap_reqs  := remap_reqs
  maptable.io.ren_br_tags := ren2_br_tags
  maptable.io.brupdate      := io.brupdate
  maptable.io.rollback    := io.rollback

  // Maptable outputs.
  for ((uop, w) <- ren1_uops.zipWithIndex) {
    val mappings = maptable.io.map_resps(w)

    uop.prs1       := mappings.prs1
    uop.prs2       := mappings.prs2
    uop.prs3       := mappings.prs3 // only FP has 3rd operand
    uop.stale_pdst := mappings.stale_pdst
  }



  //-------------------------------------------------------------
  // Free List

  // Freelist inputs.
  freelist.io.reqs := ren2_alloc_reqs
  freelist.io.dealloc_pregs zip com_valids zip rbk_valids map
    {case ((d,c),r) => d.valid := c || r}
  freelist.io.dealloc_pregs zip io.com_uops map
    {case (d,c) => d.bits := Mux(io.rollback, c.pdst, c.stale_pdst)}
  freelist.io.ren_br_tags := ren2_br_tags
  freelist.io.brupdate := io.brupdate
  freelist.io.debug.pipeline_empty := io.debug_rob_empty

  // FastRecovery (FastFlushRestore): committed map, committed allocation list, busy clear. com_valids includes
  // predicated-off SFB uops; their pdst holds the right value, as the stock free list assumes.
  for (w <- 0 until plWidth) {
    maptable.io.com_reqs(w).valid := com_valids(w)
    maptable.io.com_reqs(w).ldst  := io.com_uops(w).ldst
    maptable.io.com_reqs(w).pdst  := io.com_uops(w).pdst
    freelist.io.com_pdsts(w).valid  := com_valids(w)
    freelist.io.com_pdsts(w).bits   := io.com_uops(w).pdst
    freelist.io.com_stales(w).valid := com_valids(w)
    freelist.io.com_stales(w).bits  := io.com_uops(w).stale_pdst
  }
  maptable.io.restore_commit := io.fast_flush
  freelist.io.restore_commit := io.fast_flush

  assert (ren2_alloc_reqs zip freelist.io.alloc_pregs map {case (r,p) => !r || p.bits =/= 0.U} reduce (_&&_),
           "[rename-stage] A uop is trying to allocate the zero physical register.")

  // Freelist outputs.
  for ((uop, w) <- ren2_uops.zipWithIndex) {
    val preg = freelist.io.alloc_pregs(w).bits
    uop.pdst := Mux(uop.ldst =/= 0.U || float.B, preg, 0.U)
  }

  //-------------------------------------------------------------
  // Busy Table

  busytable.io.ren_uops := ren2_uops  // expects pdst to be set up.
  busytable.io.rebusy_reqs := ren2_alloc_reqs
  busytable.io.rebusy_cancel := io.dis_fast_issued // FastIssue
  busytable.io.wb_valids := io.wakeups.map(_.valid)
  busytable.io.wb_pdsts := io.wakeups.map(_.bits.uop.pdst)
  busytable.io.clear_all := enableFastFlushRestore.B && io.fast_flush // FastRecovery

  assert (!(io.wakeups.map(x => x.valid && x.bits.uop.dst_rtype =/= rtype).reduce(_||_)),
   "[rename] Wakeup has wrong rtype.")

  for ((uop, w) <- ren2_uops.zipWithIndex) {
    val busy = busytable.io.busy_resps(w)

    uop.prs1_busy := uop.lrs1_rtype === rtype && busy.prs1_busy
    uop.prs2_busy := uop.lrs2_rtype === rtype && busy.prs2_busy
    uop.prs3_busy := uop.frs3_en && busy.prs3_busy

    val valid = ren2_valids(w)
    assert (!(valid && busy.prs1_busy && rtype === RT_FIX && uop.lrs1 === 0.U), "[rename] x0 is busy??")
    assert (!(valid && busy.prs2_busy && rtype === RT_FIX && uop.lrs2 === 0.U), "[rename] x0 is busy??")
  }

  //-------------------------------------------------------------
  // TimingBusyOH (timing, int rename): the rename-2 busy bits without the busy table's shift read (prs -> 180:1 srl,
  // ~2 ns) or the same-group bypass compares (r_uop ldst_val / ldst / lrs -> eq -> OR), which ran into the int / mem
  // IQs' dispatch-cycle select. Beside r_uop, each lane holds
  //  - its prs1 / prs2 two-level one-hot (16 low x numPhysRegs / 16 high bits). Like r_uop's prs it loads the map table
  //    read, the dispatching group's bypassed pdst or itself, but each source is decoded before those late selects
  //    (dis_ready / kill and the dis_fire-gated bypass), so no decoder follows them. The read is an AND-OR of the
  //    busy-table register;
  //  - the same-group bypass equalities against its older lanes (their ldst_val, dst_rtype and ldst against its lrs),
  //    loaded from decode with r_uop or held: those fields never change in rename-2. Only the older lanes' valid flops
  //    (TimingRenameBypass) meet them.
  // Same prs1_busy / prs2_busy as the shift read and BypassAllocations (asserted; also by the TimingRenameBypass one).
  val busyOhOn = enableTimingBusyOH && !float
  val oh_busy  = Array.fill(plWidth, 2)(false.B) // lane x operand (rs1, rs2)
  if (busyOhOn) {
    val loBits = 4
    val loN    = 1 << loBits
    val hiN    = (numPhysRegs + loN - 1) / loN
    def oh2(x: UInt): UInt = // [loN + hiN - 1 : loN] high one-hot, [loN - 1 : 0] low one-hot
      Cat(UIntToOH(x(pregSz-1, loBits), 1 << (pregSz - loBits))(hiN-1, 0), UIntToOH(x(loBits-1, 0), loN))
    val table = busytable.io.debug.busytable // the busy-table register (the shift read's operand)
    def ohRead(q: UInt): Bool = (0 until hiN).map { h =>
      val lows = (0 until loN).filter(l => h * loN + l < numPhysRegs)
      q(loN + h) && lows.map(l => q(l) && table(h * loN + l)).reduce(_||_)
    }.reduce(_||_)
    val load    = !io.kill && ren2_ready // r_uop takes ren1_uops (else it holds; AbstractRenameStage)
    val pdst_oh = ren2_uops.map(u => oh2(u.pdst))
    def hitf(o: MicroOp, lrs: UInt): Bool = o.ldst_val && o.dst_rtype === rtype && o.ldst === lrs
    for (w <- 0 until plWidth) {
      val mr  = maptable.io.map_resps(w)
      val ops = Seq((ren1_uops(w).lrs1, ren2_uops(w).lrs1, mr.prs1, ren2_uops(w).lrs1_rtype),
                    (ren1_uops(w).lrs2, ren2_uops(w).lrs2, mr.prs2, ren2_uops(w).lrs2_rtype))
      for (k <- 0 until 2) {
        val (lrs_ren1, lrs_ren2, map_prs, rt) = ops(k)
        // r_uop's prs: BypassAllocations(next_uop, ren2_uops, ren2_alloc_reqs) on next_uop = load ? ren1 : r_uop
        val n_lrs = Mux(load, lrs_ren1, lrs_ren2)
        val hits  = (0 until plWidth).map(j => ren2_alloc_reqs(j) && ren2_uops(j).ldst === n_lrs)
        val sel   = PriorityEncoderOH(hits.reverse).reverse
        val oh_q  = Reg(UInt((hiN + loN).W))
        oh_q := Mux(hits.reduce(_||_), Mux1H(sel, pdst_oh), Mux(load, oh2(map_prs), oh_q))
        val grp = (0 until w).map { j =>
          val hq = Reg(Bool())
          hq := Mux(load, hitf(ren1_uops(j), lrs_ren1), hq)
          hq && (if (enableRenBypassValid) ren2_valids(j) else ren2_fire(j))
        }.foldLeft(false.B)(_||_)
        oh_busy(w)(k) = (rt === rtype && ohRead(oh_q)) || grp
        // the shift read and the same-group bypass as the simulation reference
        val prs_now = if (k == 0) ren2_uops(w).prs1 else ren2_uops(w).prs2
        val lrs_now = if (k == 0) ren2_uops(w).lrs1 else ren2_uops(w).lrs2
        val ref_grp = (0 until w).map(j => hitf(ren2_uops(j), lrs_now) &&
                        (if (enableRenBypassValid) ren2_valids(j) else ren2_fire(j))).foldLeft(false.B)(_||_)
        assert(!ren2_valids(w) || oh_busy(w)(k) === ((rt === rtype && table(prs_now)) || ref_grp),
          "[rename] TimingBusyOH: the one-hot busy read differs from the shift read")
      }
    }
  }

  //-------------------------------------------------------------
  // Outputs

  for (w <- 0 until plWidth) {
    val can_allocate = freelist.io.alloc_pregs(w).valid

    // Push back against Decode stage if Rename1 can't proceed.
    io.ren_stalls(w) := (ren2_uops(w).dst_rtype === rtype) && !can_allocate

    // TimingRenameBypass: the output bypass of older same-group allocations is gated by the rename-2 valids, not
    // dis_fire: a dispatching lane's older valid lanes all dispatch with it (the stalls are a prefix OR), so every
    // dispatched uop gets the same bypass; the state updates below and above keep ren2_alloc_reqs (dis_fire)
    val ren2_bypass_reqs = (0 until plWidth).map(i =>
      if (enableRenBypassValid) ren2_uops(i).ldst_val && ren2_uops(i).dst_rtype === rtype && ren2_valids(i)
      else ren2_alloc_reqs(i))
    val bypassed_uop = Wire(new MicroOp)
    if (w > 0) bypassed_uop := BypassAllocations(ren2_uops(w), ren2_uops.slice(0,w), ren2_bypass_reqs.slice(0,w))
    else       bypassed_uop := ren2_uops(w)
    if (busyOhOn) { // TimingBusyOH: the same busy bits from the registered one-hot reads
      bypassed_uop.prs1_busy := oh_busy(w)(0)
      bypassed_uop.prs2_busy := oh_busy(w)(1)
    }
    if (enableRenBypassValid && w > 0) {
      // the dis_fire-gated bypass as the simulation reference: a dispatching lane's output is unchanged
      val ref_uop = BypassAllocations(ren2_uops(w), ren2_uops.slice(0,w), ren2_alloc_reqs.slice(0,w))
      assert(!ren2_fire(w) || (bypassed_uop.prs1 === ref_uop.prs1 && bypassed_uop.prs2 === ref_uop.prs2 &&
             bypassed_uop.prs3 === ref_uop.prs3 && bypassed_uop.stale_pdst === ref_uop.stale_pdst &&
             bypassed_uop.prs1_busy === ref_uop.prs1_busy && bypassed_uop.prs2_busy === ref_uop.prs2_busy &&
             bypassed_uop.prs3_busy === ref_uop.prs3_busy),
             "[rename] TimingRenameBypass: a dispatching uop's bypass differs from the dis_fire one")
    }

    io.ren2_uops(w) := GetNewUopAndBrMask(bypassed_uop, io.brupdate)
  }

  //-------------------------------------------------------------
  // Debug signals

  io.debug.freelist  := freelist.io.debug.freelist
  io.debug.isprlist  := freelist.io.debug.isprlist
  io.debug.busytable := busytable.io.debug.busytable
}

class PredRenameStage(
  plWidth: Int,
  numPhysRegs: Int,
  numWbPorts: Int)
  (implicit p: Parameters) extends AbstractRenameStage(plWidth, numPhysRegs, numWbPorts)(p)
{
  def BypassAllocations(uop: MicroOp, older_uops: Seq[MicroOp], alloc_reqs: Seq[Bool]): MicroOp = {
    uop
  }

  ren2_alloc_reqs := DontCare

  val busy_table = RegInit(VecInit(0.U(ftqSz.W).asBools))
  val to_busy = WireInit(VecInit(0.U(ftqSz.W).asBools))
  val unbusy = WireInit(VecInit(0.U(ftqSz.W).asBools))

  val current_ftq_idx = Reg(UInt(log2Ceil(ftqSz).W))
  var next_ftq_idx = current_ftq_idx

  // TimingRenameBypass: the outputs (pdst, ppred, ppred_busy) follow the rename-2 valids, the state (current_ftq_idx,
  // busy_table) dis_fire; equal for every dispatching lane (its older valid lanes dispatch with it)
  val to_busy_out = WireInit(VecInit(0.U(ftqSz.W).asBools))
  // TimingPredWakeSlot (timing): the outgoing ppred_busy leaves out this cycle's predicate wakeup (unbusy: the SFB
  // setter issuing on the SFB port, late through the int IQ's dispatch-cycle grants). The int IQ slot that takes the
  // dispatched uop applies that same wakeup to it (issue-slot.scala: pred_wakeup_port against next_uop, the incoming
  // uop), so its ppred bit is unchanged. Shadows are ALU ops (int IQ only). The busy table still clears on it.
  def unbusyOut(idx: UInt): Bool = if (enableTimingPredWakeSlot) false.B else unbusy(idx)
  var out_ftq_idx = current_ftq_idx
  for (w <- 0 until plWidth) {
    io.ren2_uops(w) := ren2_uops(w)

    val is_sfb_br = ren2_uops(w).is_sfb_br && ren2_fire(w)
    val is_sfb_shadow = ren2_uops(w).is_sfb_shadow && ren2_fire(w)

    val ftq_idx = ren2_uops(w).ftq_idx
    when (is_sfb_br) {
      to_busy(ftq_idx) := true.B
    }
    next_ftq_idx = Mux(is_sfb_br, ftq_idx, next_ftq_idx)

    if (enableRenBypassValid) {
      val out_sfb_br     = ren2_uops(w).is_sfb_br && ren2_valids(w)
      val out_sfb_shadow = ren2_uops(w).is_sfb_shadow && ren2_valids(w)
      when (out_sfb_br) {
        io.ren2_uops(w).pdst := ftq_idx
        to_busy_out(ftq_idx) := true.B
      }
      out_ftq_idx = Mux(out_sfb_br, ftq_idx, out_ftq_idx)
      when (out_sfb_shadow) {
        io.ren2_uops(w).ppred := out_ftq_idx
        io.ren2_uops(w).ppred_busy := (busy_table(out_ftq_idx) || to_busy_out(out_ftq_idx)) && !unbusyOut(out_ftq_idx)
      }
    } else {
      when (is_sfb_br) {
        io.ren2_uops(w).pdst := ftq_idx
      }
      when (is_sfb_shadow) {
        io.ren2_uops(w).ppred := next_ftq_idx
        io.ren2_uops(w).ppred_busy := (busy_table(next_ftq_idx) || to_busy(next_ftq_idx)) && !unbusyOut(next_ftq_idx)
      }
    }
  }

  for (w <- 0 until numWbPorts) {
    when (io.wakeups(w).valid) {
      unbusy(io.wakeups(w).bits.uop.pdst) := true.B
    }
  }

  current_ftq_idx := next_ftq_idx

  // FastRecovery (FastFlushRestore): no SFB predicate is outstanding after a flush restore
  busy_table := Mux(enableFastFlushRestore.B && io.fast_flush, VecInit(0.U(ftqSz.W).asBools),
                    VecInit(((busy_table.asUInt | to_busy.asUInt) & ~unbusy.asUInt).asBools))
}
