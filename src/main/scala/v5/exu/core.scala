//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// RISC-V Processor Core
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// BOOM has the following (conceptual) stages:
//   if0 - Instruction Fetch 0 (next-pc select)
//   if1 - Instruction Fetch 1 (I$ access)
//   if2 - Instruction Fetch 2 (instruction return)
//   if3 - Instruction Fetch 3 (enqueue to fetch buffer)
//   if4 - Instruction Fetch 4 (redirect from bpd)
//   dec - Decode
//   ren - Rename1
//   dis - Rename2/Dispatch
//   iss - Issue
//   rrd - Register Read
//   exe - Execute
//   mem - Memory
//   sxt - Sign-extend
//   wb  - Writeback
//   com - Commit

package boom.v5.exu

import java.nio.file.{Paths}

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import pmu.PMUScopeKey

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket.Instructions._
import freechips.rocketchip.tile.{TraceBundle}
import freechips.rocketchip.rocket.{Causes, PRV, TracedInstruction}
import freechips.rocketchip.util.{Str, UIntIsOneOf, CoreMonitorBundle}
import freechips.rocketchip.devices.tilelink.{PLICConsts, CLINTConsts}

import boom.v5.common._
import boom.v5.ifu.{GlobalHistory, HasBoomFrontendParameters}
import boom.v5.exu.FUConstants._
import boom.v5.util._
import midas.targetutils.SynthesizePrintf

/**
 * Top level core object that connects the Frontend to the rest of the pipeline.
 */
class BoomCore()(implicit p: Parameters) extends BoomModule
  with HasBoomFrontendParameters // TODO: Don't add this trait
{
  val io = IO(new Bundle {
    val hartid = Input(UInt(hartIdLen.W))
    val interrupts = Input(new freechips.rocketchip.rocket.CoreInterrupts(false))
    val ifu = new boom.v5.ifu.BoomFrontendIO
    val ptw = Flipped(new freechips.rocketchip.rocket.DatapathPTWIO())
    val rocc = Flipped(new freechips.rocketchip.tile.RoCCCoreIO())
    val lsu = Flipped(new boom.v5.lsu.LSUCoreIO)
    val ptw_tlb = new freechips.rocketchip.rocket.TLBPTWIO()
    val trace = Output(new TraceBundle)
    // Instructions retired this cycle (what debug_irt_reg counts), for
    // instret-gated debug devices outside the tile (BoomTile.retiredNode).
    val retired = Output(UInt(log2Ceil(coreWidth + 1).W))
    val fcsr_rm = UInt(freechips.rocketchip.tile.FPConstants.RM_SZ.W)
    val tma_counters = if (boomParams.enableTMACounters)
      Some(Output(Vec(BoomPerfCounterConsts.NUM_COUNTERS, UInt(xLen.W)))) else None
    val pipeline_trace_ctrl = if (boomParams.enablePipelineTrace)
      Some(Input(new Bundle {
        val trace_enable    = Bool()
        val periodic_en     = Bool()
        val interval_period = UInt(64.W)
        val interval_length = UInt(64.W)
        val start_instret   = UInt(64.W)
      })) else None
  })

  io.ptw_tlb := DontCare
  io.ptw := DontCare
  io.ifu := DontCare

  //**********************************
  // construct all of the modules

  // Only holds integer-registerfile execution units.
  val exe_units = new boom.v5.exu.ExecutionUnits(fpu=false)
  val jmp_unit_idx = exe_units.jmp_unit_idx
  val jmp_unit = exe_units(jmp_unit_idx)
  // SfbPort3: the SFB predicate setters' unit (int port sfbPort), source of the predicate wakeup / bypass / write port
  // (the jump unit without the design)
  val sfb_unit_idx = exe_units.sfb_unit_idx
  val sfb_unit = exe_units(sfb_unit_idx)

  // Meanwhile, the FP pipeline holds the FP issue window, FP regfile, and FP arithmetic units.
  var fp_pipeline: FpPipeline = null
  if (usingFPU) fp_pipeline = Module(new FpPipeline)

  // ********************************************************
  // Clear fp_pipeline before use
  if (usingFPU) {
    fp_pipeline.io.ll_wports := DontCare
    fp_pipeline.io.wb_valids := DontCare
    fp_pipeline.io.wb_pdsts  := DontCare
  }

  val numIrfWritePorts        = exe_units.numIrfWritePorts + memWidth
  val numLlIrfWritePorts      = exe_units.numLlIrfWritePorts
  val numIrfReadPorts         = exe_units.numIrfReadPorts

  val numFastWakeupPorts      = exe_units.count(_.bypassable)
  val numAlwaysBypassable     = exe_units.count(_.alwaysBypassable)

  val numIntIssueWakeupPorts  = numIrfWritePorts + numFastWakeupPorts - numAlwaysBypassable // + memWidth for ll_wb
  // SpecHitWake: one register-read confirm per bypassable int unit; each is also a rename (busy-table) wakeup port
  val numSpecConfirmPorts     = if (enableSpecHitWake) numFastWakeupPorts else 0
  val numIntRenameWakeupPorts = numIntIssueWakeupPorts + numSpecConfirmPorts
  val numFpWakeupPorts        = if (usingFPU) fp_pipeline.io.wakeups.length else 0

  val decode_units     = for (w <- 0 until decodeWidth) yield { val d = Module(new DecodeUnit); d }
  val dec_brmask_logic = Module(new BranchMaskGenerationLogic(coreWidth))
  val rename_stage     = Module(new RenameStage(coreWidth, numIntPhysRegs, numIntRenameWakeupPorts, false))
  val fp_rename_stage  = if (usingFPU) Module(new RenameStage(coreWidth, numFpPhysRegs, numFpWakeupPorts, true)) else null
  val pred_rename_stage = Module(new PredRenameStage(coreWidth, ftqSz, 1))
  val rename_stages    = if (usingFPU) Seq(rename_stage, fp_rename_stage, pred_rename_stage) else Seq(rename_stage, pred_rename_stage)

  // StoreDataPort-Split: the mem IQ gets numStdPorts store-data ports after its memWidth AGU ports (memIssueParam and
  // memWidth are unchanged)
  val mem_iss_unit     = Module(new IssueUnitCollapsing(
                             memIssueParam.copy(issueWidth = memIssueParam.issueWidth + numStdPorts),
                             numIntIssueWakeupPorts, numSpecConfirmPorts))
  mem_iss_unit.suggestName("mem_issue_unit")
  val int_iss_unit     = Module(new IssueUnitCollapsing(intIssueParam, numIntIssueWakeupPorts, numSpecConfirmPorts))
  int_iss_unit.suggestName("int_issue_unit")

  val issue_units      = Seq(mem_iss_unit, int_iss_unit)
  // DispatchPack (RankAdmit): rank-based IQ admission; port w is still lane w (FastIssue's iss_dis_oh relies on it).
  // Merge: replaces the iter-0 DemandDispatcher, which admits by the same per-queue rank but routes a lane's uop to
  // dispatch port rank, so ports are not lanes and FastIssue's dispatch-cycle issue would cancel the wrong re-busy.
  val dispatcher       = Module(if (enableRankAdmit) new RankAdmitDispatcher else new BasicDispatcher)

  val iregfile         = Module(new RegisterFileSynthesizable(
                             numIntPhysRegs,
                             numIrfReadPorts,
                             numIrfWritePorts,
                             xLen,
                             Seq.fill(memWidth) {true} ++ exe_units.bypassable_write_port_mask)) // bypassable ll_wb
  val pregfile         = Module(new RegisterFileSynthesizable(
                            ftqSz,
                            exe_units.numIrfReaders,
                            1,
                            1,
                            Seq(true))) // The jmp unit is always bypassable
  pregfile.io := DontCare // Only use the IO if enableSFBOpt

  // wb arbiter for the 0th ll writeback
  // TODO: should this be a multi-arb?
  val ll_wbarb         = Module(new Arbiter(new ExeUnitResp(xLen), 1 +
                                                                   (if (usingFPU) 1 else 0) +
                                                                   (if (usingRoCC) 1 else 0)))
  val iregister_read   = Module(new RegisterRead(
                           issue_units.map(_.issueWidth).sum,
                           exe_units.withFilter(_.readsIrf).map(_.supportedFuncUnits).toSeq,
                           numIrfReadPorts,
                           exe_units.withFilter(_.readsIrf).map(_.numIrfReadPorts).toSeq, // StoreDataPort-Split: was 2
                           exe_units.numTotalBypassPorts,
                           sfb_unit.numBypassStages, // SfbPort3: predicate bypass ports (was jmp_unit's)
                           xLen))
  val rob              = Module(new Rob(
                           numIrfWritePorts + numFpWakeupPorts, // +memWidth for ll writebacks
                           numFpWakeupPorts))
  // Used to wakeup registers in rename and issue. ROB needs to listen to something else.
  val int_iss_wakeups  = Wire(Vec(numIntIssueWakeupPorts, Valid(new ExeUnitResp(xLen))))
  val int_ren_wakeups  = Wire(Vec(numIntRenameWakeupPorts, Valid(new ExeUnitResp(xLen))))
  val pred_wakeup  = Wire(Valid(new ExeUnitResp(1)))

  require (exe_units.length == issue_units.map(_.issueWidth).sum)

  //***********************************
  // Pipeline State Registers and Wires

  // Decode/Rename1 Stage
  val dec_valids = Wire(Vec(coreWidth, Bool()))  // are the decoded instruction valid? It may be held up though.
  val dec_uops   = Wire(Vec(coreWidth, new MicroOp()))
  val dec_fire   = Wire(Vec(coreWidth, Bool()))  // can the instruction fire beyond decode?
                                                    // (can still be stopped in ren or dis)
  val dec_ready  = Wire(Bool())
  val dec_drain  = Wire(Bool())  // SeamlessFetch (FB realign): retire a drained partial fetch-buffer row
  val dec_xcpts  = Wire(Vec(coreWidth, Bool()))
  val ren_stalls = Wire(Vec(coreWidth, Bool()))
  val branch_mask_full = Wire(Vec(coreWidth, Bool()))
  val dec_finished_mask = RegInit(0.U(coreWidth.W))
  val dec_unfinished_frontend_fault = RegInit(false.B)

  // Rename2/Dispatch stage
  val dis_valids = Wire(Vec(coreWidth, Bool()))
  val dis_uops   = Wire(Vec(coreWidth, new MicroOp))
  val dis_fire   = Wire(Vec(coreWidth, Bool()))
  val dis_ready  = Wire(Bool())

  // Issue Stage/Register Read
  val iss_valids = Wire(Vec(exe_units.numIrfReaders, Bool()))
  val iss_uops   = Wire(Vec(exe_units.numIrfReaders, new MicroOp()))
  // FastIssue: per issue port, the one-hot dispatch slot it issues in its dispatch cycle (0 for a queued uop)
  val iss_dis_oh = Wire(Vec(exe_units.numIrfReaders, UInt(coreWidth.W)))
  val bypasses   = Wire(Vec(exe_units.numTotalBypassPorts, Valid(new ExeUnitResp(xLen))))
  val pred_bypasses = Wire(Vec(sfb_unit.numBypassStages, Valid(new ExeUnitResp(1)))) // SfbPort3: from sfb_unit
  require(jmp_unit.bypassable)
  require(sfb_unit.bypassable)

  // --------------------------------------
  // Dealing with branch resolutions

  // The individual branch resolutions from each ALU
  val brinfos = Reg(Vec(exe_units.alu_units.length, new BrResolutionInfo()))
  // Pre-decoded one-hot of each ALU's branch tag, registered alongside brinfos so the
  // (1.U << br_tag) decoder is hoisted off the high-fanout brupdate.b1 broadcast cone.
  // br_tag is assigned at rename (known many cycles early), so decoding it before this
  // register adds no delay to a slack-critical path while removing a barrel shifter from
  // the launch cone of resolve_mask/mispredict_mask. Equivalent to (valid << br_tag).
  val brinfo_tag_ohs = Reg(Vec(exe_units.alu_units.length, UInt(maxBrCount.W)))

  // "Merged" branch update info from all ALUs
  // brmask contains masks for rapidly clearing mispredicted instructions
  // brindices contains indices to reset pointers for allocated structures
  //           brindices is delayed a cycle
  val brupdate  = Wire(new BrUpdateInfo)
  val b1    = Wire(new BrUpdateMasks)
  val b2    = Reg(new BrResolutionInfo)

  brupdate.b1 := b1
  brupdate.b2 := b2

  for (((b, oh), a) <- brinfos zip brinfo_tag_ohs zip exe_units.alu_units) {
    b := a.io.brinfo
    b.valid := a.io.brinfo.valid && !rob.io.flush.valid
    oh := UIntToOH(a.io.brinfo.uop.br_tag, maxBrCount)
  }
  // TimingB1Kill: next cycle's b1 masks from the ALUs' E-cycle resolutions (the values brinfos / brinfo_tag_ohs
  // register). With the flag the masks are registered as such: the b1 broadcast starts at a flop instead of after the
  // valid / mispredict AND and the 4-way OR, and register read uses the mispredict mask to precompute the AGU's kill.
  val b1_next_resolve    = (brinfos zip exe_units.alu_units).map { case (_, a) =>
    Mux(a.io.brinfo.valid && !rob.io.flush.valid, UIntToOH(a.io.brinfo.uop.br_tag, maxBrCount), 0.U) }.reduce(_|_)
  val b1_next_mispredict = (brinfos zip exe_units.alu_units).map { case (_, a) =>
    Mux(a.io.brinfo.valid && !rob.io.flush.valid && a.io.brinfo.mispredict, UIntToOH(a.io.brinfo.uop.br_tag, maxBrCount),
        0.U) }.reduce(_|_)
  if (enableB1KillReg) {
    b1.resolve_mask    := RegNext(b1_next_resolve, 0.U(maxBrCount.W))
    b1.mispredict_mask := RegNext(b1_next_mispredict, 0.U(maxBrCount.W))
  } else {
  b1.resolve_mask    := (brinfos zip brinfo_tag_ohs).map { case (x, oh) => Mux(x.valid, oh, 0.U) }.reduce(_|_)
  b1.mispredict_mask := (brinfos zip brinfo_tag_ohs).map { case (x, oh) => Mux(x.valid && x.mispredict, oh, 0.U) }.reduce(_|_)
  }

  // Find the oldest mispredict and use it to update indices
  var mispredict_val = false.B
  var oldest_mispredict = brinfos(0)
  for (b <- brinfos) {
    val use_this_mispredict = !mispredict_val ||
    b.valid && b.mispredict && IsOlder(b.uop.rob_idx, oldest_mispredict.uop.rob_idx, rob.io.rob_head_idx)

    mispredict_val = mispredict_val || (b.valid && b.mispredict)
    oldest_mispredict = Mux(use_this_mispredict, b, oldest_mispredict)
  }

  b2.mispredict  := mispredict_val
  b2.cfi_type    := oldest_mispredict.cfi_type
  b2.taken       := oldest_mispredict.taken
  b2.pc_sel      := oldest_mispredict.pc_sel
  b2.uop         := UpdateBrMask(brupdate, oldest_mispredict.uop)
  b2.jalr_target := RegNext(jmp_unit.io.brinfo.jalr_target)
  b2.target_offset := oldest_mispredict.target_offset

  val oldest_mispredict_ftq_idx = oldest_mispredict.uop.ftq_idx

  //-------------------------------------------------------------
  // FastRecovery (ExecuteRedirect): mispredict redirect in the execute cycle E of a conditional branch, at b1 for JALRs
  // and conditional candidates not fired at E, and at the stock b2 for anything else.
  //  RRD (E-1): the two oldest valid conditional branches / JALRs in register read on the ALU ports (by ROB age) read
  //             their FTQ PC, entry and ghist on get_pc(2)/(3); the data returns registered at E.
  //  E:         each candidate's other-direction redirect (target, ghist) is formed from registered data only; the
  //             ALU's combinational brinfo.mispredict picks the oldest mispredicting conditional candidate (xr_fire).
  //             The younger candidate fires only if the older is not a valid JALR (its mispredict is used at b1).
  //  b1:        a JALR, or a conditional candidate not fired at E, from the registered brinfos (early_fire).
  // Priority: ROB flush > xr_fire > early_fire > stock b2 > flush_frontend / b1-mask flush. In the fired branch's b1
  // (xr_shadow) early_fire, the stock b2 and both no-val flush terms are dropped; its own stock b2 (b2_xr_done,
  // b2_early_done) is dropped too. Rename, ROB, LSU, IQs and branch masks keep the stock brupdate; the frontend gets
  // fe_b2 (the fired branch in its redirect cycle, so the FTQ rewrites the entry and starts the BPD repair then).
  val xr_fire       = WireInit(false.B)
  val xr_shadow     = RegNext(xr_fire, false.B)    // E+1: the fired branch's b1
  val b2_xr_done    = RegNext(xr_shadow, false.B)  // E+2: the fired branch's b2
  val xr_target     = WireInit(0.U(vaddrBitsExtended.W))
  val xr_ghist      = Wire(new GlobalHistory)
  val xr_b2         = Wire(new BrResolutionInfo)
  val xr_rob_idx    = WireInit(0.U(robAddrSz.W))
  val early_fire    = WireInit(false.B)
  val b2_early_done = RegNext(early_fire, false.B)
  val er_target     = WireInit(0.U(vaddrBitsExtended.W))
  val er_ghist      = Wire(new GlobalHistory)
  val er_b1         = Wire(new BrResolutionInfo)
  xr_ghist := DontCare
  xr_b2    := DontCare
  er_ghist := DontCare
  er_b1    := DontCare

  // The stock b2 redirect (below) as values: target and ghist of a mispredict resolution b, given its FTQ data
  def mispredictRedirectLogic(b: BrResolutionInfo, f_pc: UInt, f_entry: boom.v5.ifu.FTQBundle,
                              f_ghist: GlobalHistory): (UInt, GlobalHistory) = {
    val block_pc = AlignPCToBoundary(f_pc, icBlockBytes)
    val uop_maybe_pc = block_pc + b.uop.pc_lob // SeamlessFetch: + (pc_lob may be >= 64)
    val npc = uop_maybe_pc + Mux(b.uop.is_rvc || b.uop.edge_inst, 2.U, 4.U)
    val jal_br_target = Wire(UInt(vaddrBitsExtended.W))
    jal_br_target := (uop_maybe_pc.asSInt + b.target_offset +
      (Fill(vaddrBitsExtended-1, b.uop.edge_inst) << 1).asSInt).asUInt
    val bj_addr = Mux(b.cfi_type === CFI_JALR, b.jalr_target, jal_br_target)
    val target  = Mux(b.pc_sel === PC_PLUS4, npc, bj_addr)
    val use_same_ghist = (b.cfi_type === CFI_BR &&
                          !b.taken &&
                          bankAlign(block_pc) === bankAlign(npc))
    val cfi_idx = (b.uop.pc_lob ^
      Mux(f_entry.start_bank === 1.U, 1.U << log2Ceil(bankBytes), 0.U))(log2Ceil(fetchWidth), 1)
    val next_ghist = f_ghist.update(
      f_entry.br_mask.asUInt,
      b.taken,
      b.cfi_type === CFI_BR,
      cfi_idx,
      true.B,
      f_pc,
      f_entry.cfi_is_call && f_entry.cfi_idx.bits === cfi_idx,
      f_entry.cfi_is_ret  && f_entry.cfi_idx.bits === cfi_idx)
    val ghist = WireInit(Mux(use_same_ghist, f_ghist, next_ghist))
    ghist.current_saw_branch_not_taken := use_same_ghist
    (target, ghist)
  }
  // TimingRedirectSplit: every candidate's computation in its own RedirectCalc instance (redirect-calc.scala), so no
  // shifter / adder is shared behind the E-cycle (xe0, xr_fire) or b1 (early_fire) select
  def mispredictRedirect(b: BrResolutionInfo, f_pc: UInt, f_entry: boom.v5.ifu.FTQBundle,
                         f_ghist: GlobalHistory): (UInt, GlobalHistory) = {
    if (enableRedirectSplit) {
      val rc = Module(new RedirectCalc(mispredictRedirectLogic))
      rc.io.b       := b
      rc.io.f_pc    := f_pc
      rc.io.f_entry := f_entry
      rc.io.f_ghist := f_ghist
      (rc.io.target, rc.io.ghist)
    } else {
      mispredictRedirectLogic(b, f_pc, f_entry, f_ghist)
    }
  }

  if (enableEarlyRedirect) {
    // Register-read port index of each ALU unit, in exe_units.alu_units order (= brinfos order)
    val aluPorts: Seq[Int] = {
      var rrd_idx = 0
      val ports = scala.collection.mutable.ArrayBuffer[Int]()
      for (i <- 0 until exe_units.length) {
        if (exe_units(i).readsIrf) {
          if (exe_units(i).hasAlu) ports += rrd_idx
          rrd_idx += 1
        }
      }
      ports.take(coreWidth).toSeq
    }
    val nCand = aluPorts.length
    require (nCand >= 1 && nCand <= coreWidth)

    // RRD (E-1): rank the valid candidates by ROB age; ranks 0 and 1 read the FTQ
    val r_uops = aluPorts.map(p => iregister_read.io.rrd_uops(p))
    val r_val  = (aluPorts zip r_uops).map { case (p, u) =>
      iregister_read.io.rrd_valids(p) && ((u.is_br && !u.is_sfb) || u.is_jalr) && !rob.io.flush.valid }
    val r_rank = (0 until nCand).map { i =>
      val older = (0 until nCand).filter(_ != i).map(j =>
        r_val(j) && IsOlder(r_uops(j).rob_idx, r_uops(i).rob_idx, rob.io.rob_head_idx))
      if (older.isEmpty) 0.U else PopCount(older)
    }
    val r_sel  = (0 until 2).map(r => VecInit((0 until nCand).map(i => r_val(i) && r_rank(i) === r.U)))
    for (r <- 0 until 2) {
      io.ifu.get_pc(2 + r).ftq_idx := Mux1H(r_sel(r), r_uops.map(_.ftq_idx))
    }

    // E: the candidates' ALU brinfos (combinational) and FTQ data (registered by the FTQ)
    val x_val = (0 until 2).map(r => RegNext(r_sel(r).asUInt.orR, false.B))
    val x_idx = (0 until 2).map(r => RegNext(OHToUInt(r_sel(r).asUInt)))
    val alu_brinfos = VecInit(exe_units.alu_units.take(nCand).map(_.io.brinfo).toSeq)
    val x_bi = (0 until 2).map(r => alu_brinfos(x_idx(r)))
    val fire_ok = !rob.io.flush.valid && !RegNext(rob.io.flush.valid)

    if (enableExecuteRedirect) {
      // TimingXrBranch: a valid non-SFB conditional branch's ALU mispredict is its resolved direction (pc_sel, from the
      // rs1 / rs2 compare) against its predicted one; the same value, without the JALR target add and next-PC compare
      // that the jump unit's brinfo.mispredict also carries (they sat in front of xr_fire, ~2 ns)
      def xMisp(r: Int): Bool =
        if (enableXrBranchOnly) (x_bi(r).pc_sel === PC_BRJMP) =/= x_bi(r).uop.taken else x_bi(r).mispredict
      val xe0 = x_val(0) && x_bi(0).valid && x_bi(0).uop.is_br && !x_bi(0).uop.is_sfb && xMisp(0)
      val xe1 = !xe0 && x_val(1) && x_bi(1).valid && x_bi(1).uop.is_br && !x_bi(1).uop.is_sfb && xMisp(1) &&
                !(x_val(0) && x_bi(0).valid && x_bi(0).uop.is_jalr)
      xr_fire := (xe0 || xe1) && fire_ok
      // Each candidate's other-direction redirect, without the compare: a mispredicted conditional branch goes the
      // way it was not predicted
      val xr_bis = (0 until 2).map { r =>
        val b = WireInit(x_bi(r))
        b.valid      := true.B
        b.mispredict := true.B
        b.taken      := !x_bi(r).uop.taken
        b.cfi_type   := CFI_BR
        b.pc_sel     := Mux(x_bi(r).uop.taken, PC_PLUS4, PC_BRJMP)
        b
      }
      val x_redirects = (0 until 2).map(r => mispredictRedirect(xr_bis(r), io.ifu.get_pc(2 + r).pc,
                                                                io.ifu.get_pc(2 + r).entry, io.ifu.get_pc(2 + r).ghist))
      xr_target  := Mux(xe0, x_redirects(0)._1, x_redirects(1)._1)
      xr_ghist   := Mux(xe0, x_redirects(0)._2, x_redirects(1)._2)
      xr_b2      := Mux(xe0, xr_bis(0), xr_bis(1))
      xr_rob_idx := Mux(xe0, x_bi(0).uop.rob_idx, x_bi(1).uop.rob_idx)
    }

    // b1 (EarlyRedirect): the same two candidates' registered brinfos and FTQ data
    val er_val   = x_val.map(v => RegNext(v, false.B))
    val er_idx   = x_idx.map(i => RegNext(i))
    val er_pc    = (0 until 2).map(r => RegNext(io.ifu.get_pc(2 + r).pc))
    val er_entry = (0 until 2).map(r => RegNext(io.ifu.get_pc(2 + r).entry))
    val er_gh    = (0 until 2).map(r => RegNext(io.ifu.get_pc(2 + r).ghist))
    val er_bi    = (0 until 2).map(r => brinfos(er_idx(r)))
    val e0 = er_val(0) && er_bi(0).valid && er_bi(0).mispredict
    val e1 = !e0 && er_val(1) && er_bi(1).valid && er_bi(1).mispredict
    early_fire := (e0 || e1) && fire_ok && !xr_shadow
    er_b1 := Mux(e0, er_bi(0), er_bi(1))
    er_b1.jalr_target := RegNext(jmp_unit.io.brinfo.jalr_target)
    val er_redirect = mispredictRedirect(er_b1, Mux(e0, er_pc(0), er_pc(1)), Mux(e0, er_entry(0), er_entry(1)),
                                         Mux(e0, er_gh(0), er_gh(1)))
    er_target := er_redirect._1
    er_ghist  := er_redirect._2

    assert (!b2_xr_done || (brupdate.b2.mispredict && brupdate.b2.uop.rob_idx === RegNext(RegNext(xr_rob_idx))),
      "[ExecuteRedirect] b2 two cycles after an E redirect must be the same branch")
    assert (!b2_early_done || (brupdate.b2.mispredict && brupdate.b2.uop.rob_idx === RegNext(er_b1.uop.rob_idx)),
      "[EarlyRedirect] b2 after an early redirect must be the same branch")
  }


  assert (!((brupdate.b1.mispredict_mask =/= 0.U || brupdate.b2.mispredict)
    && rob.io.commit.rollback), "Can't have a mispredict during rollback.")

  io.ifu.brupdate := brupdate
  if (enableEarlyRedirect) {
    // FastRecovery (ExecuteRedirect): the frontend's b2 view (fe_b2). The FTQ rewrites the redirected entry and starts its
    // BPD repair only for a b2 mispredict that arrives with io.redirect, so it gets the fired branch in its redirect cycle
    // and no mispredict for the stock b2 of an already redirected branch (or of a younger one, in the fired branch's b1).
    val fe_b2 = WireInit(brupdate.b2)
    when (xr_fire) {
      fe_b2 := xr_b2
    } .elsewhen (early_fire) {
      fe_b2 := er_b1
    } .elsewhen (xr_shadow || b2_xr_done || b2_early_done) {
      fe_b2.mispredict := false.B
    }
    io.ifu.brupdate.b1 := brupdate.b1
    io.ifu.brupdate.b2 := fe_b2
  }

  for (eu <- exe_units) {
    eu.io.brupdate := brupdate
  }

  if (usingFPU) {
    fp_pipeline.io.brupdate := brupdate
  }

  // Load/Store Unit & ExeUnits
  val mem_units = exe_units.memory_units
  val mem_resps = mem_units.map(_.io.ll_iresp)
  for (i <- 0 until memWidth) {
    mem_units(i).io.lsu_io <> io.lsu.exe(i)
  }
  // TimingB1Kill: the LSU's incoming request valid from flops: the AGU's valid (register read's valid, an FU_MEM uop)
  // with its b1 kill precomputed in register read, in place of the AGU's IsKilledByBranch on the live b1 mask (the
  // registered brinfos -> b1 mask -> AND / OR-reduce -> LSU will_fire -> DTLB request -> STQ / LDQ chain). Same valid.
  if (enableB1KillReg) {
    val memRrdPorts: Seq[Int] = {
      var rrd_idx = 0
      val ports = scala.collection.mutable.ArrayBuffer[Int]()
      for (i <- 0 until exe_units.length) {
        if (exe_units(i).readsIrf) {
          if (exe_units(i).hasMem) ports += rrd_idx
          rrd_idx += 1
        }
      }
      ports.toSeq
    }
    require(memRrdPorts.length == memWidth && mem_units.forall(_.readsIrf))
    for (i <- 0 until memWidth) {
      val rp = memRrdPorts(i)
      io.lsu.exe(i).req.valid := iregister_read.io.exe_reqs(rp).valid &&
                                 iregister_read.io.exe_reqs(rp).bits.uop.fu_code_is(FU_MEM) &&
                                 !iregister_read.io.exe_b1kill(rp)
    }
  }

  //-------------------------------------------------------------
  // Uarch Hardware Performance Events (HPEs)

  // Helper: is the pipeline in a recovery/flush state where no useful work happens?
  // Note: io.ifu.redirect_flush is intentionally excluded — it stays high for hundreds
  // of cycles after a mispredict (via b1.mispredict_mask and flush_frontend). Post-redirect
  // frontend stalls (icache refill, pipeline refill) should be classified as frontend_bound,
  // not lumped into bad_speculation.
  val tma_in_recovery = rob.io.commit.rollback ||
                        brupdate.b2.mispredict ||
                        rob.io.flush.valid ||
                        RegNext(rob.io.flush.valid) ||
                        RegNext(RegNext(rob.io.flush.valid))

  // Detect branch misprediction vs other machine clears for TMA L2
  val tma_is_branch_mispredict_recovery = brupdate.b2.mispredict
  val tma_is_machine_clear = tma_in_recovery && !brupdate.b2.mispredict

  // Detect fetch buffer delivering valid uops to decode
  val tma_fetch_valid = io.ifu.fetchpacket.valid

  // Detect memory-related backend stalls (any slot blocked by LSU)
  val tma_memory_stall = (0 until coreWidth).map(w =>
    dis_valids(w) && (
      (io.lsu.ldq_full(w) && dis_uops(w).uses_ldq) ||
      (io.lsu.stq_full(w) && dis_uops(w).uses_stq)
    )).reduce(_||_)

  // Instruction mix signals at retire
  // Note: ctrl.is_load/is_sta/is_std are set during register-read (after ROB enqueue),
  // so they are NOT valid at commit time. Use uses_ldq/uses_stq instead.
  val tma_retired_loads = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).uses_ldq }))
  val tma_retired_stores = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).uses_stq }))
  val tma_retired_branches = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_br }))
  val tma_retired_jals = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_jal }))
  val tma_retired_jalrs = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_jalr }))
  val tma_retired_fp = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).fp_val }))
  val tma_retired_amo = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_amo }))
  val tma_retired_system = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_unique }))

  // Stall reason signals
  val tma_rob_full       = !rob.io.ready
  val tma_ldq_full       = io.lsu.ldq_full.reduce(_||_)
  val tma_stq_full       = io.lsu.stq_full.reduce(_||_)
  val tma_int_iq_full    = !int_iss_unit.io.dis_uops(0).ready
  val tma_mem_iq_full    = !mem_iss_unit.io.dis_uops(0).ready
  val tma_branch_mask_full_any = branch_mask_full.reduce(_||_)
  val tma_ren_stall_any  = ren_stalls.reduce(_||_)

  // Branch predictor source tracking at retire
  val tma_br_correct_bpd = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_br &&
    !rob.io.commit.uops(w).taken && // not mispredicted (if taken was set correctly at commit)
    (rob.io.commit.uops(w).debug_fsrc === BSRC_2) }))
  val tma_br_correct_btb = PopCount(VecInit((0 until coreWidth) map { w =>
    rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_br &&
    (rob.io.commit.uops(w).debug_fsrc === BSRC_1) }))

  val perfEvents = new freechips.rocketchip.rocket.EventSets(Seq(
    // EventSet 0: Exceptions and basic events
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("exception",                         () => rob.io.com_xcpt.valid),
      ("flush",                             () => rob.io.flush.valid),
      ("branch resolved",                   () => b2.valid),
      ("nop",                               () => false.B))),

    // EventSet 1: Branch prediction events
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("branch misprediction",              () => b2.mispredict),
      ("control-flow target misprediction", () => b2.mispredict && b2.cfi_type === CFI_JALR),
      ("branch mispredict from BPD",        () => b2.mispredict && b2.uop.debug_fsrc === BSRC_2),
      ("branch mispredict from BTB",        () => b2.mispredict && b2.uop.debug_fsrc === BSRC_1))),

    // EventSet 2: Cache and TLB events
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("I$ miss",     () => io.ifu.perf.acquire),
      ("D$ miss",     () => io.lsu.perf.acquire),
      ("D$ release",  () => io.lsu.perf.release),
      ("ITLB miss",   () => io.ifu.perf.tlbMiss),
      ("DTLB miss",   () => io.lsu.perf.tlbMiss),
      ("L2 TLB miss", () => io.ptw.perf.l2miss))),

    // EventSet 3: Instruction mix at retire
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("retired loads",    () => tma_retired_loads > 0.U),
      ("retired stores",   () => tma_retired_stores > 0.U),
      ("retired branches", () => tma_retired_branches > 0.U),
      ("retired jals",     () => tma_retired_jals > 0.U),
      ("retired jalrs",    () => tma_retired_jalrs > 0.U),
      ("retired fp",       () => tma_retired_fp > 0.U),
      ("retired amo",      () => tma_retired_amo > 0.U),
      ("retired system",   () => tma_retired_system > 0.U))),

    // EventSet 4: Backend stall reasons (cycle-level)
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("ROB full",              () => tma_rob_full),
      ("LDQ full",              () => tma_ldq_full),
      ("STQ full",              () => tma_stq_full),
      ("int IQ full",           () => tma_int_iq_full),
      ("mem IQ full",           () => tma_mem_iq_full),
      ("branch mask full",      () => tma_branch_mask_full_any),
      ("rename stall",          () => tma_ren_stall_any),
      ("pipeline flush",        () => rob.io.flush.valid))),

    // EventSet 5: Frontend events (cycle-level)
    new freechips.rocketchip.rocket.EventSet((mask, hits) => (mask & hits).orR, Seq(
      ("fetch buffer empty",    () => !tma_fetch_valid && !tma_in_recovery),
      ("rollback cycles",       () => rob.io.commit.rollback),
      ("recovery cycles",       () => tma_in_recovery),
      ("dispatch ready",        () => dis_ready)))))

  val csr = Module(new freechips.rocketchip.rocket.CSRFile(perfEvents, boomParams.customCSRs.decls))
  csr.io.inst foreach { c => c := DontCare }
  csr.io.rocc_interrupt := io.rocc.interrupt
  csr.io.mhtinst_read_pseudo := false.B

  val custom_csrs = Wire(new BoomCustomCSRs)
  custom_csrs.csrs.foreach { c => c.stall := false.B; c.set := false.B; c.sdata := DontCare }

  (custom_csrs.csrs zip csr.io.customCSRs).map { case (lhs, rhs) => lhs <> rhs }

  csr.io.counters foreach { c => c.inc := RegNext(perfEvents.evaluate(c.eventSel)) }

  //****************************************
  // Time Stamp Counter & Retired Instruction Counter
  // (only used for printf and vcd dumps - the actual counters are in the CSRFile)
  val debug_tsc_reg = RegInit(0.U(xLen.W))
  val debug_irt_reg = RegInit(0.U(xLen.W))
  val debug_brs     = Reg(Vec(4, UInt(xLen.W)))
  val debug_jals    = Reg(Vec(4, UInt(xLen.W)))
  val debug_jalrs   = Reg(Vec(4, UInt(xLen.W)))

  for (j <- 0 until 4) {
    debug_brs(j) := debug_brs(j) + PopCount(VecInit((0 until coreWidth) map {i =>
      rob.io.commit.arch_valids(i) &&
      (rob.io.commit.uops(i).debug_fsrc === j.U) &&
      rob.io.commit.uops(i).is_br
    }))
    debug_jals(j) := debug_jals(j) + PopCount(VecInit((0 until coreWidth) map {i =>
      rob.io.commit.arch_valids(i) &&
      (rob.io.commit.uops(i).debug_fsrc === j.U) &&
      rob.io.commit.uops(i).is_jal
    }))
    debug_jalrs(j) := debug_jalrs(j) + PopCount(VecInit((0 until coreWidth) map {i =>
      rob.io.commit.arch_valids(i) &&
      (rob.io.commit.uops(i).debug_fsrc === j.U) &&
      rob.io.commit.uops(i).is_jalr
    }))
  }

  dontTouch(debug_brs)
  dontTouch(debug_jals)
  dontTouch(debug_jalrs)

  debug_tsc_reg := debug_tsc_reg + 1.U
  debug_irt_reg := debug_irt_reg + PopCount(rob.io.commit.arch_valids.asUInt)
  dontTouch(debug_tsc_reg)
  dontTouch(debug_irt_reg)
  io.retired := PopCount(rob.io.commit.arch_valids.asUInt)

  //****************************************
  // Print-out information about the machine

  val issStr =
    if (enableAgePriorityIssue) " (Age-based Priority)"
    else " (Unordered Priority)"

  // val btbStr =
  //   if (enableBTB) ("" + boomParams.btb.nSets * boomParams.btb.nWays + " entries (" + boomParams.btb.nSets + " x " + boomParams.btb.nWays + " ways)")
  //   else 0
  val btbStr = ""

  val fpPipelineStr =
    if (usingFPU) fp_pipeline.toString
    else ""

  override def toString: String =
    (BoomCoreStringPrefix("====Overall Core Params====") + "\n"
    + exe_units.toString + "\n"
    + fpPipelineStr + "\n"
    + rob.toString + "\n"
    + BoomCoreStringPrefix(
        "===Other Core Params===",
        "Fetch Width           : " + fetchWidth,
        "Decode Width          : " + coreWidth,
        "Issue Width           : " + issueParams.map(_.issueWidth).sum,
        "ROB Size              : " + numRobEntries,
        "Issue Window Size     : " + issueParams.map(_.numEntries) + issStr,
        "Load/Store Unit Size  : " + numLdqEntries + "/" + numStqEntries,
        "Num Int Phys Registers: " + numIntPhysRegs,
        "Num FP  Phys Registers: " + numFpPhysRegs,
        "Max Branch Count      : " + maxBrCount)
    + iregfile.toString + "\n"
    + BoomCoreStringPrefix(
        "Num Slow Wakeup Ports : " + numIrfWritePorts,
        "Num Fast Wakeup Ports : " + exe_units.count(_.bypassable),
        "Num Bypass Ports      : " + exe_units.numTotalBypassPorts) + "\n"
    + BoomCoreStringPrefix(
        "DCache Ways           : " + dcacheParams.nWays,
        "DCache Sets           : " + dcacheParams.nSets,
        "DCache nMSHRs         : " + dcacheParams.nMSHRs,
        "ICache Ways           : " + icacheParams.nWays,
        "ICache Sets           : " + icacheParams.nSets,
        "D-TLB Ways            : " + dcacheParams.nTLBWays,
        "I-TLB Ways            : " + icacheParams.nTLBWays,
        "Paddr Bits            : " + paddrBits,
        "Vaddr Bits            : " + vaddrBits) + "\n"
    + BoomCoreStringPrefix(
        "Using FPU Unit?       : " + usingFPU.toString,
        "Using FDivSqrt?       : " + usingFDivSqrt.toString,
        "Using VM?             : " + usingVM.toString) + "\n")

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Fetch Stage/Frontend ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------
  io.ifu.redirect_val         := false.B
  io.ifu.redirect_flush       := false.B

  // Breakpoint info
  io.ifu.status  := csr.io.status
  io.ifu.bp      := csr.io.bp
  io.ifu.mcontext := csr.io.mcontext
  io.ifu.scontext := csr.io.scontext

  io.ifu.flush_icache := (0 until coreWidth).map { i =>
    (rob.io.commit.arch_valids(i) && rob.io.commit.uops(i).is_fencei) ||
    (RegNext(dec_valids(i) && dec_uops(i).is_jalr && csr.io.status.debug))
  }.reduce(_||_)

  // Observe the selected redirect arm, including priority over branch recovery.
  val pmu_branch_redirect = if (usingPMU) Some(WireInit(false.B)) else None

  // TODO FIX THIS HACK
  // The below code works because of two quirks with the flush mechanism
  //  1 ) All flush_on_commit instructions are also is_unique,
  //      In the future, this constraint will be relaxed.
  //  2 ) We send out flush signals one cycle after the commit signal. We need to
  //      mux between one/two cycle delay for the following cases:
  //       ERETs are reported to the CSR two cycles before we send the flush
  //       Exceptions are reported to the CSR on the cycle we send the flush
  // This discrepency should be resolved elsewhere.
  // TimingDispatchKill: io.ifu.redirect_flush without its E-cycle term. Every branch of the redirect chain below sets
  // redirect_flush, so it is the OR of their conditions, which is this OR xr_fire (asserted after the chain).
  val dis_late_kill = if (enableDisLateKill) xr_fire else false.B
  val redirect_flush_early = RegNext(rob.io.flush.valid) || early_fire ||
    (brupdate.b2.mispredict && !xr_shadow && !b2_xr_done && !b2_early_done) ||
    ((rob.io.flush_frontend || brupdate.b1.mispredict_mask =/= 0.U) && !xr_shadow)
  if (enableDisLateKill) {
    assert(io.ifu.redirect_flush === (redirect_flush_early || xr_fire),
      "[core] TimingDispatchKill: redirect_flush is not its early terms or xr_fire")
  }
  // TimingRedirectSplit: the stock b2 redirect's (target, ghist) from its own RedirectCalc as well (built outside the
  // when chain below, whose conditions would otherwise gate the instance's input connections)
  val b2_split = if (enableRedirectSplit && enableEarlyRedirect) {
    Some(mispredictRedirect(brupdate.b2, io.ifu.get_pc(1).pc, io.ifu.get_pc(1).entry, io.ifu.get_pc(1).ghist))
  } else None
  when (RegNext(rob.io.flush.valid)) {
    io.ifu.redirect_val   := true.B
    io.ifu.redirect_flush := true.B
    val flush_typ = RegNext(rob.io.flush.bits.flush_typ)
    // Clear the global history when we flush the ROB (exceptions, AMOs, unique instructions, etc.)
    val new_ghist = WireInit((0.U).asTypeOf(new GlobalHistory))
    new_ghist.current_saw_branch_not_taken := true.B
    new_ghist.ras_idx := io.ifu.get_pc(0).entry.ras_idx
    io.ifu.redirect_ghist := new_ghist
    when (FlushTypes.useCsrEvec(flush_typ)) {
      io.ifu.redirect_pc  := Mux(flush_typ === FlushTypes.eret,
                                 RegNext(RegNext(csr.io.evec)),
                                 csr.io.evec)
    } .otherwise {
      val flush_pc = (AlignPCToBoundary(io.ifu.get_pc(0).pc, icBlockBytes)
                      + RegNext(rob.io.flush.bits.pc_lob)
                      - Mux(RegNext(rob.io.flush.bits.edge_inst), 2.U, 0.U))
      val flush_pc_next = flush_pc + Mux(RegNext(rob.io.flush.bits.is_rvc), 2.U, 4.U)
      io.ifu.redirect_pc := Mux(FlushTypes.useSamePC(flush_typ),
                                flush_pc, flush_pc_next)

    }
    io.ifu.redirect_ftq_idx := RegNext(rob.io.flush.bits.ftq_idx)
  } .elsewhen (xr_fire) {
    if (usingPMU) { pmu_branch_redirect.get := true.B }
    // FastRecovery (ExecuteRedirect): E-cycle redirect of the oldest mispredicting conditional candidate
    io.ifu.redirect_val     := true.B
    io.ifu.redirect_flush   := true.B
    io.ifu.redirect_pc      := xr_target
    io.ifu.redirect_ftq_idx := xr_b2.uop.ftq_idx
    io.ifu.redirect_ghist   := xr_ghist
  } .elsewhen (early_fire) {
    if (usingPMU) { pmu_branch_redirect.get := true.B }
    // FastRecovery (EarlyRedirect): b1 redirect of a JALR or a conditional candidate not fired at E
    io.ifu.redirect_val     := true.B
    io.ifu.redirect_flush   := true.B
    io.ifu.redirect_pc      := er_target
    io.ifu.redirect_ftq_idx := er_b1.uop.ftq_idx
    io.ifu.redirect_ghist   := er_ghist
  } .elsewhen (brupdate.b2.mispredict && !RegNext(rob.io.flush.valid) &&
               !xr_shadow && !b2_xr_done && !b2_early_done && b2_split.isDefined.B) {  // TimingRedirectSplit
    if (usingPMU) { pmu_branch_redirect.get := true.B }
    io.ifu.redirect_val     := true.B
    io.ifu.redirect_pc      := b2_split.map(_._1).getOrElse(0.U)
    io.ifu.redirect_flush   := true.B
    io.ifu.redirect_ftq_idx := brupdate.b2.uop.ftq_idx
    io.ifu.redirect_ghist   := b2_split.map(_._2).getOrElse(0.U.asTypeOf(new GlobalHistory))
  } .elsewhen (brupdate.b2.mispredict && !RegNext(rob.io.flush.valid) &&
               !xr_shadow && !b2_xr_done && !b2_early_done) {   // FastRecovery: not an already redirected branch
    if (usingPMU) { pmu_branch_redirect.get := true.B }
    val block_pc = AlignPCToBoundary(io.ifu.get_pc(1).pc, icBlockBytes)
    val uop_maybe_pc = block_pc + brupdate.b2.uop.pc_lob // SeamlessFetch: + (pc_lob may be >= 64)
    val npc = uop_maybe_pc + Mux(brupdate.b2.uop.is_rvc || brupdate.b2.uop.edge_inst, 2.U, 4.U)
    val jal_br_target = Wire(UInt(vaddrBitsExtended.W))
    jal_br_target := (uop_maybe_pc.asSInt + brupdate.b2.target_offset +
      (Fill(vaddrBitsExtended-1, brupdate.b2.uop.edge_inst) << 1).asSInt).asUInt
    val bj_addr = Mux(brupdate.b2.cfi_type === CFI_JALR, brupdate.b2.jalr_target, jal_br_target)
    val mispredict_target = Mux(brupdate.b2.pc_sel === PC_PLUS4, npc, bj_addr)
    io.ifu.redirect_val     := true.B
    io.ifu.redirect_pc      := mispredict_target
    io.ifu.redirect_flush   := true.B
    io.ifu.redirect_ftq_idx := brupdate.b2.uop.ftq_idx
    val use_same_ghist = (brupdate.b2.cfi_type === CFI_BR &&
                          !brupdate.b2.taken &&
                          bankAlign(block_pc) === bankAlign(npc))
    val ftq_entry = io.ifu.get_pc(1).entry
    val cfi_idx = (brupdate.b2.uop.pc_lob ^
      Mux(ftq_entry.start_bank === 1.U, 1.U << log2Ceil(bankBytes), 0.U))(log2Ceil(fetchWidth), 1)
    val ftq_ghist = io.ifu.get_pc(1).ghist
    val next_ghist = ftq_ghist.update(
      ftq_entry.br_mask.asUInt,
      brupdate.b2.taken,
      brupdate.b2.cfi_type === CFI_BR,
      cfi_idx,
      true.B,
      io.ifu.get_pc(1).pc,
      ftq_entry.cfi_is_call && ftq_entry.cfi_idx.bits === cfi_idx,
      ftq_entry.cfi_is_ret  && ftq_entry.cfi_idx.bits === cfi_idx)


    io.ifu.redirect_ghist   := Mux(
      use_same_ghist,
      ftq_ghist,
      next_ghist)
    io.ifu.redirect_ghist.current_saw_branch_not_taken := use_same_ghist
  } .elsewhen ((rob.io.flush_frontend || brupdate.b1.mispredict_mask =/= 0.U) && !xr_shadow) {
    // ExecuteRedirect: no flush in the E-fired branch's b1 (xr_shadow). This flush has no redirect_val, so it would
    // kill the refetch started at E, and that branch's stock b2 redirect is dropped, so fetch would never restart.
    // Both terms can wait: a b1 mispredict there is that branch or a younger one; a flush_frontend (ROB r_xcpt_val)
    // there is either a wrong-path exception younger than that branch, which this cycle's b1 mask kills, or an older
    // one, which stays pending and is flushed here next cycle.
    io.ifu.redirect_flush   := true.B
  }

  // Tell the FTQ it can deallocate entries by passing youngest ftq_idx.
  val youngest_com_idx = (coreWidth-1).U - PriorityEncoder(rob.io.commit.valids.reverse)
  io.ifu.commit.valid := rob.io.commit.valids.reduce(_|_) || rob.io.com_xcpt.valid
  io.ifu.commit.bits  := Mux(rob.io.com_xcpt.valid,
                             rob.io.com_xcpt.bits.ftq_idx,
                             rob.io.commit.uops(youngest_com_idx).ftq_idx)

  assert(!(rob.io.commit.valids.reduce(_|_) && rob.io.com_xcpt.valid),
    "ROB can't commit and except in same cycle!")

  for (i <- 0 until memWidth) {
    when (RegNext(io.lsu.exe(i).req.bits.sfence.valid)) {
      io.ifu.sfence := RegNext(io.lsu.exe(i).req.bits.sfence)
    }
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Branch Prediction ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Decode Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // track mask of finished instructions in the bundle
  // use this to mask out insts coming from FetchBuffer that have been finished
  // for example, back pressure may cause us to only issue some instructions from FetchBuffer
  // but on the next cycle, we only want to retry a subset (dec_finished_mask declared earlier for TMA)

  //-------------------------------------------------------------
  // Pull out instructions and send to the Decoders

  io.ifu.fetchpacket.ready := dec_ready || dec_drain // SeamlessFetch: a drain is signalled as a dequeue
  val dec_fbundle = io.ifu.fetchpacket.bits

  //-------------------------------------------------------------
  // Decoders

  for (w <- 0 until coreWidth) {
    dec_valids(w)                      := io.ifu.fetchpacket.valid && dec_fbundle.uops(w).valid &&
                                          !dec_finished_mask(w)
    decode_units(w).io.enq.uop         := dec_fbundle.uops(w).bits
    decode_units(w).io.status          := csr.io.status
    decode_units(w).io.csr_decode      <> csr.io.decode(w)
    decode_units(w).io.interrupt       := csr.io.interrupt
    decode_units(w).io.interrupt_cause := csr.io.interrupt_cause

    dec_uops(w) := decode_units(w).io.deq.uop
  }

  //-------------------------------------------------------------
  // FTQ GetPC Port Arbitration

  val jmp_pc_req  = Wire(Decoupled(UInt(log2Ceil(ftqSz).W)))
  val xcpt_pc_req = Wire(Decoupled(UInt(log2Ceil(ftqSz).W)))
  val flush_pc_req = Wire(Decoupled(UInt(log2Ceil(ftqSz).W)))

  val ftq_arb = Module(new Arbiter(UInt(log2Ceil(ftqSz).W), 3))

  // Order by the oldest. Flushes come from the oldest instructions in pipe
  // Decoding exceptions come from youngest
  ftq_arb.io.in(0) <> flush_pc_req
  ftq_arb.io.in(1) <> jmp_pc_req
  ftq_arb.io.in(2) <> xcpt_pc_req

  // Hookup FTQ
  io.ifu.get_pc(0).ftq_idx := ftq_arb.io.out.bits
  ftq_arb.io.out.ready  := true.B

  // Branch Unit Requests (for JALs) (Should delay issue of JALs if this not ready)
  jmp_pc_req.valid := RegNext(iss_valids(jmp_unit_idx) && iss_uops(jmp_unit_idx).fu_code === FU_JMP)
  jmp_pc_req.bits  := RegNext(iss_uops(jmp_unit_idx).ftq_idx)

  jmp_unit.io.get_ftq_pc := DontCare
  jmp_unit.io.get_ftq_pc.pc               := io.ifu.get_pc(0).pc
  jmp_unit.io.get_ftq_pc.entry            := io.ifu.get_pc(0).entry
  jmp_unit.io.get_ftq_pc.next_val         := io.ifu.get_pc(0).next_val
  jmp_unit.io.get_ftq_pc.next_pc          := io.ifu.get_pc(0).next_pc


  // Frontend Exception Requests
  val xcpt_idx = PriorityEncoder(dec_xcpts)
  xcpt_pc_req.valid    := dec_xcpts.reduce(_||_)
  xcpt_pc_req.bits     := dec_uops(xcpt_idx).ftq_idx
  //rob.io.xcpt_fetch_pc := RegEnable(io.ifu.get_pc.fetch_pc, dis_ready)
  // SPURGIGA fix: the FTQ read is registered, so get_pc(0).pc carries the exception's fetch PC only in the cycle after
  // decode's request was granted. The ROB latches it when it enqueues the exception uop, which is later than that if
  // rename-2 holds the uop at dispatch (its lane stalled while older lanes dispatched); by then get_pc(0) serves another
  // requester or idles on a stale index, giving a wrong tval (epc, read at commit, is unaffected). Hold the PC from the
  // cycle its read returns until the next one. Decode cannot fire again while rename-2 holds a uop (dis_ready), so the
  // held PC always belongs to the next exception the ROB enqueues.
  val xcpt_req_fired = RegNext(xcpt_pc_req.fire && dec_fire(xcpt_idx), false.B)
  val xcpt_pc_held   = RegEnable(io.ifu.get_pc(0).pc, xcpt_req_fired)
  rob.io.xcpt_fetch_pc := Mux(xcpt_req_fired, io.ifu.get_pc(0).pc, xcpt_pc_held)

  flush_pc_req.valid   := rob.io.flush.valid
  flush_pc_req.bits    := rob.io.flush.bits.ftq_idx

  // Mispredict requests (to get the correct target)
  io.ifu.get_pc(1).ftq_idx := oldest_mispredict_ftq_idx


  //-------------------------------------------------------------
  // Decode/Rename1 pipeline logic

  dec_xcpts := dec_uops zip dec_valids map {case (u,v) => u.exception && v}
  val dec_xcpt_stall = dec_xcpts.reduce(_||_) && !xcpt_pc_req.ready
  // stall fetch/dcode because we ran out of branch tags (Wire declared earlier for TMA)

  // FastRecovery (FastFlushRestore): two cycles after a ROB flush (T+2, the cycle the stock ROB decides on its rollback
  // walk) every rename stage restores its committed map / allocation list and clears its busy table, and the ROB snaps
  // its tail to its head. Decode is held in T+1 and T+2 so it never reads the map table before the restore lands
  // (the frontend cannot deliver before T+3 anyway).
  val ffr_fire = enableFastFlushRestore.B && RegNext(RegNext(rob.io.flush.valid, false.B), false.B)
  val ffr_hold = enableFastFlushRestore.B && (RegNext(rob.io.flush.valid, false.B) ||
                                               RegNext(RegNext(rob.io.flush.valid, false.B), false.B))

  val dec_hazards = (0 until coreWidth).map(w =>
                      dec_valids(w) &&
                      (  !dis_ready
                      || rob.io.commit.rollback
                      || dec_xcpt_stall
                      || branch_mask_full(w)
                      || brupdate.b1.mispredict_mask =/= 0.U
                      || brupdate.b2.mispredict
                      || io.ifu.redirect_flush
                      || ffr_hold))   // FastRecovery

  val dec_stalls = dec_hazards.scanLeft(false.B) ((s,h) => s || h).takeRight(coreWidth)
  dec_fire := (0 until coreWidth).map(w => dec_valids(w) && !dec_stalls(w))

  // all decoders are empty and ready for new instructions
  dec_ready := dec_fire.last

  // SeamlessFetch (FB realign): every valid lane of an incomplete FB row is decoded by the end of this cycle and the
  // last lane holds nothing; the fetch buffer then retires the row and puts its tail at lane 0 of the next row, so the
  // next packet fills decode lanes 0..3 instead of finishing this row's lanes.
  val dec_lanes_done = (0 until coreWidth).map(w =>
    !dec_fbundle.uops(w).valid || dec_finished_mask(w) || dec_fire(w)).reduce(_&&_)
  dec_drain := enableFBRealign.B && io.ifu.fetchpacket.valid &&
    !dec_fbundle.uops(coreWidth-1).valid && dec_lanes_done && !io.ifu.redirect_flush

  when (dec_ready || io.ifu.redirect_flush || dec_drain) {
    dec_finished_mask := 0.U
    dec_unfinished_frontend_fault := false.B
  } .otherwise {
    dec_finished_mask := dec_fire.asUInt | dec_finished_mask
    dec_unfinished_frontend_fault := !dec_stalls.last
  }

  //-------------------------------------------------------------
  // Branch Mask Logic

  dec_brmask_logic.io.brupdate := brupdate
  dec_brmask_logic.io.flush_pipeline := RegNext(rob.io.flush.valid)

  for (w <- 0 until coreWidth) {
    dec_brmask_logic.io.is_branch(w) := !dec_finished_mask(w) && dec_uops(w).allocate_brtag
    dec_brmask_logic.io.will_fire(w) :=  dec_fire(w) &&
                                         dec_uops(w).allocate_brtag // ren, dis can back pressure us
    dec_uops(w).br_tag  := dec_brmask_logic.io.br_tag(w)
    dec_uops(w).br_mask := dec_brmask_logic.io.br_mask(w)
  }

  branch_mask_full := dec_brmask_logic.io.is_full

  //****************************************
  // TMA (Top-Down Microarchitectural Analysis) Counters
  // Always-on 64-bit counters for slot-based TMA accounting.
  // Gated by enableTMACounters parameter.
  // Placed here because it needs dec_stalls, dec_finished_mask, branch_mask_full etc.

  if (boomParams.enableTMACounters) {
    //------------------------------------------------------
    // TMA Level 1: classify each pipeline slot each cycle
    // Frontend/backend bound are classified at decode time (where the stall is observable).
    // Retiring is counted at commit time (arch_valids) to match instret.
    // Bad speculation is derived as the remainder to preserve the tiling invariant.
    val tma_slot_frontend_bound = Wire(Vec(coreWidth, Bool()))
    val tma_slot_backend_bound  = Wire(Vec(coreWidth, Bool()))
    val tma_slot_bad_spec = Wire(Vec(coreWidth, Bool()))

    for (w <- 0 until coreWidth) {

      // If we're recovering, then it's not frontend or backend bound
      when (tma_in_recovery) {
        tma_slot_frontend_bound(w) := false.B
        tma_slot_backend_bound(w)  := false.B
        tma_slot_bad_spec(w) := true.B
      }

      // When there is no uop in decode slot AND it's not because of a
      // partial packet the last cycle, then that slot is frontend bound
      .elsewhen ( !dec_valids(w) && !dec_finished_mask(w) ) {
        tma_slot_frontend_bound(w) := true.B
        tma_slot_backend_bound(w) := false.B
        tma_slot_bad_spec(w) := false.B
      }
      // When a slot is blocked by a dec_finished_mask from a previous cycle,
      // classify based on why the row didn't complete:
      //   - dec_unfinished_frontend_fault = true  -> frontend couldn't fill the row
      //   - dec_unfinished_frontend_fault = false -> backend backpressure stalled decode
      .elsewhen ( dec_finished_mask(w) && dec_unfinished_frontend_fault ) {
        tma_slot_frontend_bound(w) := true.B
        tma_slot_backend_bound(w) := false.B
        tma_slot_bad_spec(w) := false.B
      }
      .elsewhen ( dec_finished_mask(w) && !dec_unfinished_frontend_fault ) {
        tma_slot_frontend_bound(w) := false.B
        tma_slot_backend_bound(w) := true.B
        tma_slot_bad_spec(w) := false.B
      }
      // When there is a uop in decode, but it cannot move on because of
      // a stall in decode, then that slot is backend bound
      .elsewhen ( dec_valids(w) && dec_stalls(w) ) {
        tma_slot_frontend_bound(w) := false.B
        tma_slot_backend_bound(w) := true.B
        tma_slot_bad_spec(w) := false.B
      }
      .otherwise {
        tma_slot_frontend_bound(w) := false.B
        tma_slot_backend_bound(w) := false.B
        tma_slot_bad_spec(w) := false.B
      }
    }



    // --- Critical-path retiming of TMA observability accumulation ---
    // These counters are dontTouch'd diagnostics consumed offline, so attributing
    // each event one cycle later is functionally and IPC-neutral. Registering the
    // per-cycle classification/increment terms one stage before the 64-bit
    // accumulators pulls the wide adds and multi-term reductions (which were
    // chaining late dcache/lsu/dispatch signals straight into the counters) out
    // of the long combinational cone.
    val tma_slot_frontend_bound_r = RegNext(tma_slot_frontend_bound, VecInit(Seq.fill(coreWidth)(false.B)))
    val tma_slot_backend_bound_r  = RegNext(tma_slot_backend_bound,  VecInit(Seq.fill(coreWidth)(false.B)))
    val tma_slot_bad_spec_r       = RegNext(tma_slot_bad_spec,       VecInit(Seq.fill(coreWidth)(false.B)))
    val tma_in_recovery_r         = RegNext(tma_in_recovery, false.B)
    val tma_fetch_valid_r         = RegNext(tma_fetch_valid, false.B)
    def tmaPipe(x: UInt): UInt    = RegNext(x, 0.U(x.getWidth.W))

    // TMA L1 counters
    // Retiring is counted at commit (arch_valids), not decode, to match instret.
    // Bad speculation is derived at read time as the aggregate remainder:
    //   bad_spec = coreWidth * cycles - retiring - frontend_bound - backend_bound
    // This avoids per-cycle unsigned underflow from the commit/decode temporal mismatch,
    // and correctly absorbs wrong-path slots that were classified as frontend/backend at decode.
    val tma_ctr_retiring       = RegInit(0.U(xLen.W))
    val tma_ctr_frontend_bound = RegInit(0.U(xLen.W))
    val tma_ctr_backend_bound  = RegInit(0.U(xLen.W))
    val tma_ctr_bad_spec       = RegInit(0.U(xLen.W))

    tma_ctr_retiring       := tma_ctr_retiring       + tmaPipe(PopCount(rob.io.commit.arch_valids.asUInt))
    tma_ctr_frontend_bound := tma_ctr_frontend_bound + PopCount(tma_slot_frontend_bound_r.asUInt)
    tma_ctr_backend_bound  := tma_ctr_backend_bound  + PopCount(tma_slot_backend_bound_r.asUInt)
    tma_ctr_bad_spec       := tma_ctr_bad_spec       + tmaPipe(PopCount(tma_slot_bad_spec_r.asUInt) + rob.io.tma_killed_by_branch_count + rob.io.tma_killed_by_rollback_count + rename_stage.io.tma_kill_machine_clear + rename_stage.io.tma_kill_branch_mispredict)

    dontTouch(tma_ctr_retiring)
    dontTouch(tma_ctr_frontend_bound)
    dontTouch(tma_ctr_backend_bound)
    dontTouch(tma_ctr_bad_spec)

    // TMA Level 2 counters
    val tma_ctr_fetch_latency   = RegInit(0.U(xLen.W))
    val tma_ctr_fetch_bandwidth = RegInit(0.U(xLen.W))

    val frontend_slots_this_cycle = PopCount(tma_slot_frontend_bound_r.asUInt)
    when (!tma_in_recovery_r && !tma_fetch_valid_r) {
      tma_ctr_fetch_latency := tma_ctr_fetch_latency + frontend_slots_this_cycle
    } .elsewhen (!tma_in_recovery_r && tma_fetch_valid_r && frontend_slots_this_cycle > 0.U) {
      tma_ctr_fetch_bandwidth := tma_ctr_fetch_bandwidth + frontend_slots_this_cycle
    }

    dontTouch(tma_ctr_fetch_latency)
    dontTouch(tma_ctr_fetch_bandwidth)

    val tma_ctr_branch_mispredict = RegInit(0.U(xLen.W))
    val tma_ctr_machine_clears   = RegInit(0.U(xLen.W))

    tma_ctr_branch_mispredict := tma_ctr_branch_mispredict + rob.io.tma_killed_by_branch_count + rename_stage.io.tma_kill_branch_mispredict + Mux(tma_is_branch_mispredict_recovery, coreWidth.U, 0.U)
    tma_ctr_machine_clears := tma_ctr_machine_clears + rob.io.tma_killed_by_rollback_count + rename_stage.io.tma_kill_machine_clear + Mux(tma_is_machine_clear, coreWidth.U, 0.U)

    // when (tma_in_recovery) {
    //   when (tma_is_branch_mispredict_recovery) {
    //     tma_ctr_branch_mispredict := tma_ctr_branch_mispredict + coreWidth.U
    //   } .elsewhen (tma_is_machine_clear) {
    //     tma_ctr_machine_clears := tma_ctr_machine_clears + coreWidth.U
    //   }
    // }

    dontTouch(tma_ctr_branch_mispredict)
    dontTouch(tma_ctr_machine_clears)

    val tma_ctr_memory_bound = RegInit(0.U(xLen.W))
    val tma_ctr_core_bound   = RegInit(0.U(xLen.W))

    // Declared convention (matches Intel TMA practice): memory wins on
    // overlap — a cycle is memory-bound if a demand L1D refill is in
    // flight, or memory structures (LDQ/STQ/mem-IQ) backpressure dispatch.
    val tma_mem_backpressure = (0 until coreWidth).map(w =>
      dis_valids(w) && ((io.lsu.ldq_full(w) && dis_uops(w).uses_ldq) ||
                        (io.lsu.stq_full(w) && dis_uops(w).uses_stq))).reduce(_||_) ||
      tma_mem_iq_full
    val tma_backend_cycle_is_memory = tma_mem_backpressure || io.lsu.refill_in_flight

    val mem_bound_slots = Mux(tma_backend_cycle_is_memory,
                              PopCount(tma_slot_backend_bound.asUInt), 0.U)
    // master registers the slot vectors by one cycle (tma_slot_backend_bound_r);
    // register the memory count identically so mem + core == backend stays exact.
    val mem_bound_slots_r = RegNext(mem_bound_slots, 0.U(mem_bound_slots.getWidth.W))
    tma_ctr_memory_bound := tma_ctr_memory_bound + mem_bound_slots_r
    tma_ctr_core_bound   := tma_ctr_core_bound + (PopCount(tma_slot_backend_bound_r.asUInt) - mem_bound_slots_r)

    dontTouch(tma_ctr_memory_bound)
    dontTouch(tma_ctr_core_bound)

    // Instruction mix at retire
    val tma_ctr_retired_loads    = RegInit(0.U(xLen.W))
    val tma_ctr_retired_stores   = RegInit(0.U(xLen.W))
    val tma_ctr_retired_branches = RegInit(0.U(xLen.W))
    val tma_ctr_retired_jals     = RegInit(0.U(xLen.W))
    val tma_ctr_retired_jalrs    = RegInit(0.U(xLen.W))
    val tma_ctr_retired_fp       = RegInit(0.U(xLen.W))
    val tma_ctr_retired_amo      = RegInit(0.U(xLen.W))
    val tma_ctr_retired_system   = RegInit(0.U(xLen.W))

    tma_ctr_retired_loads    := tma_ctr_retired_loads    + tma_retired_loads
    tma_ctr_retired_stores   := tma_ctr_retired_stores   + tma_retired_stores
    tma_ctr_retired_branches := tma_ctr_retired_branches + tma_retired_branches
    tma_ctr_retired_jals     := tma_ctr_retired_jals     + tma_retired_jals
    tma_ctr_retired_jalrs    := tma_ctr_retired_jalrs    + tma_retired_jalrs
    tma_ctr_retired_fp       := tma_ctr_retired_fp       + tma_retired_fp
    tma_ctr_retired_amo      := tma_ctr_retired_amo      + tma_retired_amo
    tma_ctr_retired_system   := tma_ctr_retired_system   + tma_retired_system

    dontTouch(tma_ctr_retired_loads)
    dontTouch(tma_ctr_retired_stores)
    dontTouch(tma_ctr_retired_branches)
    dontTouch(tma_ctr_retired_jals)
    dontTouch(tma_ctr_retired_jalrs)
    dontTouch(tma_ctr_retired_fp)
    dontTouch(tma_ctr_retired_amo)
    dontTouch(tma_ctr_retired_system)

    // Stall reason counters
    val tma_ctr_rob_full          = RegInit(0.U(xLen.W))
    val tma_ctr_ldq_full          = RegInit(0.U(xLen.W))
    val tma_ctr_stq_full          = RegInit(0.U(xLen.W))
    val tma_ctr_int_iq_full       = RegInit(0.U(xLen.W))
    val tma_ctr_mem_iq_full       = RegInit(0.U(xLen.W))
    val tma_ctr_branch_mask_full  = RegInit(0.U(xLen.W))
    val tma_ctr_rename_stall      = RegInit(0.U(xLen.W))
    val tma_ctr_flush_cycles      = RegInit(0.U(xLen.W))
    val tma_ctr_rollback_cycles   = RegInit(0.U(xLen.W))

    tma_ctr_rob_full         := tma_ctr_rob_full         + tma_rob_full
    tma_ctr_ldq_full         := tma_ctr_ldq_full         + tma_ldq_full
    tma_ctr_stq_full         := tma_ctr_stq_full         + tma_stq_full
    tma_ctr_int_iq_full      := tma_ctr_int_iq_full      + tma_int_iq_full
    tma_ctr_mem_iq_full      := tma_ctr_mem_iq_full      + tma_mem_iq_full
    tma_ctr_branch_mask_full := tma_ctr_branch_mask_full + tma_branch_mask_full_any
    tma_ctr_rename_stall     := tma_ctr_rename_stall     + tma_ren_stall_any
    tma_ctr_flush_cycles     := tma_ctr_flush_cycles     + rob.io.flush.valid
    tma_ctr_rollback_cycles  := tma_ctr_rollback_cycles  + rob.io.commit.rollback

    dontTouch(tma_ctr_rob_full)
    dontTouch(tma_ctr_ldq_full)
    dontTouch(tma_ctr_stq_full)
    dontTouch(tma_ctr_int_iq_full)
    dontTouch(tma_ctr_mem_iq_full)
    dontTouch(tma_ctr_branch_mask_full)
    dontTouch(tma_ctr_rename_stall)
    dontTouch(tma_ctr_flush_cycles)
    dontTouch(tma_ctr_rollback_cycles)

    // Cache/TLB event counters
    val tma_ctr_icache_miss    = RegInit(0.U(xLen.W))
    val tma_ctr_icache_lookups = RegInit(0.U(xLen.W)) // Resolved I-cache lookup outcomes (io.resp.valid || s2_miss); miss-rate denominator
    val tma_ctr_dcache_miss  = RegInit(0.U(xLen.W))
    val tma_ctr_dcache_rel   = RegInit(0.U(xLen.W))
    val tma_ctr_itlb_miss    = RegInit(0.U(xLen.W))
    val tma_ctr_dtlb_miss    = RegInit(0.U(xLen.W))
    val tma_ctr_l2tlb_miss   = RegInit(0.U(xLen.W))

    tma_ctr_icache_miss    := tma_ctr_icache_miss + io.ifu.perf.acquire
    tma_ctr_icache_lookups := tma_ctr_icache_lookups + io.ifu.perf.lookups
    tma_ctr_dcache_miss := tma_ctr_dcache_miss + io.lsu.perf.acquire
    tma_ctr_dcache_rel  := tma_ctr_dcache_rel  + io.lsu.perf.release
    tma_ctr_itlb_miss   := tma_ctr_itlb_miss   + io.ifu.perf.tlbMiss
    tma_ctr_dtlb_miss   := tma_ctr_dtlb_miss   + io.lsu.perf.tlbMiss
    tma_ctr_l2tlb_miss  := tma_ctr_l2tlb_miss  + io.ptw.perf.l2miss

    // L1D demand line misses by permission requested, and L1D accesses (core extra counters 114-116)
    val tma_ctr_dcache_load_miss  = RegInit(0.U(xLen.W))
    val tma_ctr_dcache_store_miss = RegInit(0.U(xLen.W))
    tma_ctr_dcache_load_miss  := tma_ctr_dcache_load_miss  + io.lsu.perf.acquireLoad
    tma_ctr_dcache_store_miss := tma_ctr_dcache_store_miss + io.lsu.perf.acquireStore
    val tma_ctr_dcache_accesses   = RegInit(0.U(xLen.W))
    tma_ctr_dcache_accesses   := tma_ctr_dcache_accesses   + io.lsu.perf.dcacheAccesses
    dontTouch(tma_ctr_dcache_load_miss)
    dontTouch(tma_ctr_dcache_store_miss)
    dontTouch(tma_ctr_dcache_accesses)

    dontTouch(tma_ctr_icache_miss)
    dontTouch(tma_ctr_icache_lookups)
    dontTouch(tma_ctr_dcache_miss)
    dontTouch(tma_ctr_dcache_rel)
    dontTouch(tma_ctr_itlb_miss)
    dontTouch(tma_ctr_dtlb_miss)
    dontTouch(tma_ctr_l2tlb_miss)

    // Branch prediction source counters
    val tma_ctr_br_mispredict      = RegInit(0.U(xLen.W))
    val tma_ctr_br_resolve         = RegInit(0.U(xLen.W))
    val tma_ctr_jalr_mispredict    = RegInit(0.U(xLen.W))
    val tma_ctr_br_mispred_bpd     = RegInit(0.U(xLen.W))
    val tma_ctr_br_mispred_btb     = RegInit(0.U(xLen.W))

    // b2.valid is never set in BOOM v3 — b2 only captures mispredict info.
    // Use brinfos (per-ALU branch resolution outputs) for resolve counting.
    tma_ctr_br_mispredict   := tma_ctr_br_mispredict   + b2.mispredict
    tma_ctr_br_resolve      := tma_ctr_br_resolve      + PopCount(brinfos.map(_.valid))
    tma_ctr_jalr_mispredict := tma_ctr_jalr_mispredict + (b2.mispredict && b2.cfi_type === CFI_JALR)
    tma_ctr_br_mispred_bpd  := tma_ctr_br_mispred_bpd + (b2.mispredict && b2.uop.debug_fsrc === BSRC_2)
    tma_ctr_br_mispred_btb  := tma_ctr_br_mispred_btb + (b2.mispredict && b2.uop.debug_fsrc === BSRC_1)

    dontTouch(tma_ctr_br_mispredict)
    dontTouch(tma_ctr_br_resolve)
    dontTouch(tma_ctr_jalr_mispredict)
    dontTouch(tma_ctr_br_mispred_bpd)
    dontTouch(tma_ctr_br_mispred_btb)

    // --- Pipeline & Execution counters ---
    val tma_ctr_dispatch_slots_valid = RegInit(0.U(xLen.W))
    val tma_ctr_issued_int           = RegInit(0.U(xLen.W))
    val tma_ctr_issued_mem           = RegInit(0.U(xLen.W))
    val tma_ctr_issued_mul           = RegInit(0.U(xLen.W))
    val tma_ctr_issued_div           = RegInit(0.U(xLen.W))
    val tma_ctr_flush_xcpt           = RegInit(0.U(xLen.W))
    val tma_ctr_flush_eret           = RegInit(0.U(xLen.W))
    val tma_ctr_flush_refetch        = RegInit(0.U(xLen.W))
    val tma_ctr_flush_next           = RegInit(0.U(xLen.W))
    val tma_ctr_dis_stall            = RegInit(0.U(xLen.W))

    tma_ctr_dispatch_slots_valid := tma_ctr_dispatch_slots_valid + PopCount(dis_valids)
    tma_ctr_issued_int  := tma_ctr_issued_int  + PopCount(int_iss_unit.io.iss_valids)
    tma_ctr_issued_mem  := tma_ctr_issued_mem  + PopCount(mem_iss_unit.io.iss_valids)
    // TimingIssFuMask (timing): only the issue ports whose unit has a multiplier / divider can issue an FU_MUL / FU_DIV
    // uop (a grant needs fu_code & fu_types(port) =/= 0; decode gives MUL / DIV uops that single FU bit, and fu_types
    // carries it only on those units), so the other ports' terms are always 0 and are left out: the counts are the same,
    // and the mem IQ's / other int ports' grant -> uop mux paths no longer reach these TMA counters. Asserted below.
    def issPortsWith(has: ExecutionUnit => Boolean): Seq[Int] = {
      val ports = scala.collection.mutable.ArrayBuffer[Int]()
      var k = 0
      for (w <- 0 until exe_units.length) { if (exe_units(w).readsIrf) { if (has(exe_units(w))) ports += k; k += 1 } }
      ports.toSeq
    }
    val tmaMulPorts = if (enableTimingIssFuMask) issPortsWith(_.hasMul) else (0 until exe_units.numIrfReaders)
    val tmaDivPorts = if (enableTimingIssFuMask) issPortsWith(_.hasDiv) else (0 until exe_units.numIrfReaders)
    if (enableTimingIssFuMask) {
      for (i <- 0 until exe_units.numIrfReaders) {
        if (!tmaMulPorts.contains(i)) assert(!(iss_valids(i) && iss_uops(i).fu_code_is(FU_MUL)),
          "[core] TimingIssFuMask: an FU_MUL uop issued on a port without a multiplier")
        if (!tmaDivPorts.contains(i)) assert(!(iss_valids(i) && iss_uops(i).fu_code_is(FU_DIV)),
          "[core] TimingIssFuMask: an FU_DIV uop issued on a port without a divider")
      }
    }
    tma_ctr_issued_mul  := tma_ctr_issued_mul  + PopCount(VecInit(tmaMulPorts.map(i => iss_valids(i) && iss_uops(i).fu_code_is(FU_MUL))))
    tma_ctr_issued_div  := tma_ctr_issued_div  + PopCount(VecInit(tmaDivPorts.map(i => iss_valids(i) && iss_uops(i).fu_code_is(FU_DIV))))
    tma_ctr_flush_xcpt    := tma_ctr_flush_xcpt    + (rob.io.flush.valid && rob.io.flush.bits.flush_typ === FlushTypes.xcpt)
    tma_ctr_flush_eret    := tma_ctr_flush_eret    + (rob.io.flush.valid && rob.io.flush.bits.flush_typ === FlushTypes.eret)
    tma_ctr_flush_refetch := tma_ctr_flush_refetch + (rob.io.flush.valid && rob.io.flush.bits.flush_typ === FlushTypes.refetch)
    tma_ctr_flush_next    := tma_ctr_flush_next    + (rob.io.flush.valid && rob.io.flush.bits.flush_typ === FlushTypes.next)
    tma_ctr_dis_stall     := tma_ctr_dis_stall     + !dis_ready

    dontTouch(tma_ctr_dispatch_slots_valid)
    dontTouch(tma_ctr_issued_int)
    dontTouch(tma_ctr_issued_mem)
    dontTouch(tma_ctr_issued_mul)
    dontTouch(tma_ctr_issued_div)
    dontTouch(tma_ctr_flush_xcpt)
    dontTouch(tma_ctr_flush_eret)
    dontTouch(tma_ctr_flush_refetch)
    dontTouch(tma_ctr_flush_next)
    dontTouch(tma_ctr_dis_stall)

    // --- Branch Prediction counters ---
    val tma_ctr_br_cond_mispredict     = RegInit(0.U(xLen.W))
    val tma_ctr_br_indirect_mispredict = RegInit(0.U(xLen.W))
    val tma_ctr_br_ret_mispredict      = RegInit(0.U(xLen.W))
    val tma_ctr_br_no_prediction       = RegInit(0.U(xLen.W))

    val tma_ftq1_is_ret = io.ifu.get_pc(1).entry.cfi_is_ret
    tma_ctr_br_cond_mispredict     := tma_ctr_br_cond_mispredict     + (b2.mispredict && b2.cfi_type === CFI_BR)
    tma_ctr_br_indirect_mispredict := tma_ctr_br_indirect_mispredict + (b2.mispredict && b2.cfi_type === CFI_JALR && !tma_ftq1_is_ret)
    tma_ctr_br_ret_mispredict      := tma_ctr_br_ret_mispredict      + (b2.mispredict && b2.cfi_type === CFI_JALR && tma_ftq1_is_ret)
    tma_ctr_br_no_prediction       := tma_ctr_br_no_prediction       + PopCount(VecInit(brinfos.map(bi => bi.valid && bi.uop.debug_fsrc === BSRC_C)))

    dontTouch(tma_ctr_br_cond_mispredict)
    dontTouch(tma_ctr_br_indirect_mispredict)
    dontTouch(tma_ctr_br_ret_mispredict)
    dontTouch(tma_ctr_br_no_prediction)

    // --- Fetch & Decode counters ---
    val tma_ctr_fetch_bubble_raw      = RegInit(0.U(xLen.W))
    val tma_ctr_fetch_slots_delivered = RegInit(0.U(xLen.W))
    val tma_ctr_decode_backend_stall  = RegInit(0.U(xLen.W))
    val tma_ctr_int_iq_empty          = RegInit(0.U(xLen.W))
    val tma_ctr_mem_iq_empty          = RegInit(0.U(xLen.W))
    val tma_ctr_sfb_opt_events        = RegInit(0.U(xLen.W))

    tma_ctr_fetch_bubble_raw      := tma_ctr_fetch_bubble_raw      + !io.ifu.fetchpacket.valid
    tma_ctr_fetch_slots_delivered := tma_ctr_fetch_slots_delivered + Mux(io.ifu.fetchpacket.valid,
      PopCount(VecInit((0 until coreWidth).map(w => dec_fbundle.uops(w).valid))), 0.U)
    tma_ctr_decode_backend_stall  := tma_ctr_decode_backend_stall  + (io.ifu.fetchpacket.valid && !dis_ready)
    tma_ctr_int_iq_empty          := tma_ctr_int_iq_empty          + int_iss_unit.io.event_empty
    tma_ctr_mem_iq_empty          := tma_ctr_mem_iq_empty          + mem_iss_unit.io.event_empty
    // TimingIssFuMask: an SFB setter (is_sfb_br) is decoded FU_SFB (SfbPort3; else FU_JMP), so it issues only on the
    // ports whose unit has that FU; the other ports' terms (the mem IQ's among them) are always 0. Asserted.
    val tmaSfbPorts = if (!enableTimingIssFuMask) (0 until exe_units.numIrfReaders)
                      else if (enableSfbPort) issPortsWith(_.hasSfb) else issPortsWith(_.hasJmpUnit)
    if (enableTimingIssFuMask) {
      for (i <- 0 until exe_units.numIrfReaders) {
        if (!tmaSfbPorts.contains(i)) assert(!(iss_valids(i) && iss_uops(i).is_sfb_br),
          "[core] TimingIssFuMask: an SFB setter issued on a port without its FU")
      }
    }
    tma_ctr_sfb_opt_events        := tma_ctr_sfb_opt_events        + PopCount(VecInit(tmaSfbPorts.map(i => iss_valids(i) && iss_uops(i).is_sfb_br)))

    dontTouch(tma_ctr_fetch_bubble_raw)
    dontTouch(tma_ctr_fetch_slots_delivered)
    dontTouch(tma_ctr_decode_backend_stall)
    dontTouch(tma_ctr_int_iq_empty)
    dontTouch(tma_ctr_mem_iq_empty)
    dontTouch(tma_ctr_sfb_opt_events)

    // --- Memory ordering counters (60-67) ---
    val tma_ctr_stld_fwd_stall_cycles       = RegInit(0.U(xLen.W))
    val tma_ctr_stld_fwd_success            = RegInit(0.U(xLen.W))
    val tma_ctr_stld_fwd_wakeup_retries     = RegInit(0.U(xLen.W))
    val tma_ctr_stld_block_load_wakeup      = RegInit(0.U(xLen.W))
    val tma_ctr_mem_order_failures          = RegInit(0.U(xLen.W))
    val tma_ctr_load_ordering_failures      = RegInit(0.U(xLen.W))
    val tma_ctr_load_spec_mispredict        = RegInit(0.U(xLen.W))
    val tma_ctr_load_nack_retries           = RegInit(0.U(xLen.W))

    if (boomParams.enableMemOrderCounters) {
      tma_ctr_stld_fwd_stall_cycles   := tma_ctr_stld_fwd_stall_cycles + tmaPipe(io.lsu.perf.stldForwardStall)
      tma_ctr_stld_fwd_success        := tma_ctr_stld_fwd_success + tmaPipe(io.lsu.perf.stldForwardSuccess)
      tma_ctr_stld_fwd_wakeup_retries := tma_ctr_stld_fwd_wakeup_retries + tmaPipe(io.lsu.perf.stldForwardWakeupRetry)
      tma_ctr_stld_block_load_wakeup  := tma_ctr_stld_block_load_wakeup + io.lsu.perf.stldBlockLoadWakeup
      tma_ctr_mem_order_failures      := tma_ctr_mem_order_failures +
        (io.lsu.lxcpt.valid && io.lsu.lxcpt.bits.cause === MINI_EXCEPTION_MEM_ORDERING)
      tma_ctr_load_ordering_failures  := tma_ctr_load_ordering_failures + io.lsu.perf.loadOrderingFailure
      tma_ctr_load_spec_mispredict    := tma_ctr_load_spec_mispredict + io.lsu.ld_miss
      tma_ctr_load_nack_retries       := tma_ctr_load_nack_retries + io.lsu.perf.loadNackRetry
    }

    dontTouch(tma_ctr_stld_fwd_stall_cycles)
    dontTouch(tma_ctr_stld_fwd_success)
    dontTouch(tma_ctr_stld_fwd_wakeup_retries)
    dontTouch(tma_ctr_stld_block_load_wakeup)
    dontTouch(tma_ctr_mem_order_failures)
    dontTouch(tma_ctr_load_ordering_failures)
    dontTouch(tma_ctr_load_spec_mispredict)
    dontTouch(tma_ctr_load_nack_retries)

    // --- Data dependency counters (68-74) ---
    val tma_ctr_dep_stall_cycles         = RegInit(0.U(xLen.W))
    val tma_ctr_operand_wait_slot_cycles = RegInit(0.U(xLen.W))
    val tma_ctr_iq_dispatched_ready      = RegInit(0.U(xLen.W))
    val tma_ctr_iq_dispatched_not_ready  = RegInit(0.U(xLen.W))
    val tma_ctr_issued_with_poison       = RegInit(0.U(xLen.W))
    val tma_ctr_ldspec_squash_grants     = RegInit(0.U(xLen.W))
    val tma_ctr_spec_ld_wakeup_events    = RegInit(0.U(xLen.W))

    if (boomParams.enableDataDepCounters) {
      val any_dep_stall = issue_units.map(_.io.perf_dep.dep_stall).reduce(_||_)
      tma_ctr_dep_stall_cycles := tma_ctr_dep_stall_cycles + any_dep_stall

      val total_not_ready = issue_units.map(_.io.perf_dep.not_ready_slots).reduce(_ +& _)
      tma_ctr_operand_wait_slot_cycles := tma_ctr_operand_wait_slot_cycles + total_not_ready

      val total_disp_ready = issue_units.map(_.io.perf_dep.iq_dispatched_ready).reduce(_ +& _)
      val total_disp_not_ready = issue_units.map(_.io.perf_dep.iq_dispatched_not_ready).reduce(_ +& _)
      tma_ctr_iq_dispatched_ready     := tma_ctr_iq_dispatched_ready     + total_disp_ready
      tma_ctr_iq_dispatched_not_ready := tma_ctr_iq_dispatched_not_ready + total_disp_not_ready

      val total_poison = issue_units.map(_.io.perf_dep.issued_with_poison).reduce(_ +& _)
      tma_ctr_issued_with_poison := tma_ctr_issued_with_poison + total_poison

      val total_squash = issue_units.map(_.io.perf_dep.squash_grants).reduce(_ +& _)
      tma_ctr_ldspec_squash_grants := tma_ctr_ldspec_squash_grants + total_squash

      tma_ctr_spec_ld_wakeup_events := tma_ctr_spec_ld_wakeup_events +
        PopCount(io.lsu.spec_ld_wakeup.map(_.valid))
    }

    dontTouch(tma_ctr_dep_stall_cycles)
    dontTouch(tma_ctr_operand_wait_slot_cycles)
    dontTouch(tma_ctr_iq_dispatched_ready)
    dontTouch(tma_ctr_iq_dispatched_not_ready)
    dontTouch(tma_ctr_issued_with_poison)
    dontTouch(tma_ctr_ldspec_squash_grants)
    dontTouch(tma_ctr_spec_ld_wakeup_events)

    // OOO engine counters (92-98)
    // Physical register exhaustion: subset decomposition of rename_stall.
    // int_preg_stall + fp_preg_stall <= rename_stall (predicate stalls not decomposed).
    val tma_ctr_int_preg_stall    = RegInit(0.U(xLen.W))
    val tma_ctr_fp_preg_stall     = RegInit(0.U(xLen.W))
    // Retirement width distribution: cycles with exactly N instructions retired.
    // retire_width_0 + ... + retire_width_4 == cycles (for coreWidth <= 4).
    val tma_ctr_retire_width_0    = RegInit(0.U(xLen.W))
    val tma_ctr_retire_width_1    = RegInit(0.U(xLen.W))
    val tma_ctr_retire_width_2    = RegInit(0.U(xLen.W))
    val tma_ctr_retire_width_3    = RegInit(0.U(xLen.W))
    val tma_ctr_retire_width_4    = RegInit(0.U(xLen.W))

    if (boomParams.enableOOOEngineCounters) {
      // INT freelist exhaustion: any slot's INT rename can't allocate
      val int_ren_stall = rename_stage.io.ren_stalls.reduce(_||_)
      tma_ctr_int_preg_stall := tma_ctr_int_preg_stall + int_ren_stall

      // FP freelist exhaustion: any slot's FP rename can't allocate
      if (usingFPU) {
        val fp_ren_stall = fp_rename_stage.io.ren_stalls.reduce(_||_)
        tma_ctr_fp_preg_stall := tma_ctr_fp_preg_stall + fp_ren_stall
      }

      // Retirement width distribution
      val retire_count = PopCount(rob.io.commit.arch_valids.asUInt)
      tma_ctr_retire_width_0 := tma_ctr_retire_width_0 + (retire_count === 0.U)
      tma_ctr_retire_width_1 := tma_ctr_retire_width_1 + (retire_count === 1.U)
      if (coreWidth >= 2) {
        tma_ctr_retire_width_2 := tma_ctr_retire_width_2 + (retire_count === 2.U)
      }
      if (coreWidth >= 3) {
        tma_ctr_retire_width_3 := tma_ctr_retire_width_3 + (retire_count === 3.U)
      }
      if (coreWidth >= 4) {
        tma_ctr_retire_width_4 := tma_ctr_retire_width_4 + (retire_count === 4.U)
      }
    }

    dontTouch(tma_ctr_int_preg_stall)
    dontTouch(tma_ctr_fp_preg_stall)
    dontTouch(tma_ctr_retire_width_0)
    dontTouch(tma_ctr_retire_width_1)
    dontTouch(tma_ctr_retire_width_2)
    dontTouch(tma_ctr_retire_width_3)
    dontTouch(tma_ctr_retire_width_4)

    // --- L3 TMA Counters (100-108) ---
    // Intel-inspired BOOM-native observability counters.
    // These are raw occupancy / throughput counters, NOT parent-gated decomposition counters.
    // The existing TMA L1/L2 parents are slot-based; these L3 counters are cycle-based.
    // Do not subtract these from slot-based parents without acknowledging the unit mismatch.

    // Memory Bound L3: cycles with at least one demand L1D MSHR in its refill path active.
    // Uses refill_in_flight which covers the full demand miss handling pipeline
    // (from MSHR allocation through refill, drain, and metadata write).
    // This is broader than pure "waiting for refill data" but narrower than "any MSHR allocated"
    // because it excludes prefetch-only MSHRs.
    val tma_ctr_l1d_miss_pending = RegInit(0.U(xLen.W))
    tma_ctr_l1d_miss_pending := tma_ctr_l1d_miss_pending + io.lsu.refill_in_flight
    dontTouch(tma_ctr_l1d_miss_pending)

    // Core Bound L3: cycles with any divider (INT or FP) busy.
    // div_busy = !div.io.req.ready || (req.valid && fu_code_is(FU_DIV)), i.e. divider cannot accept new work.
    val tma_ctr_divider_active = RegInit(0.U(xLen.W))
    val any_int_div_busy = exe_units.anyDivBusy
    val any_fp_div_busy  = if (usingFPU) fp_pipeline.io.perf_fdiv_busy else false.B
    tma_ctr_divider_active := tma_ctr_divider_active + (any_int_div_busy || any_fp_div_busy)
    dontTouch(tma_ctr_divider_active)

    // Core Bound L3: issue port utilization (INT + FP).
    // These count cycles by issue-port activity threshold, NOT execution completion.
    // "issued" = uop leaves issue queue into register-read stage.
    // Invariant: no_issue + issued_c1 == cycles (every cycle is either 0 or >= 1 issued).
    // Monotonicity: issued_c3 <= issued_c2 <= issued_c1 <= cycles.
    // On narrower BOOM configs (e.g. 2-wide), issued_c3 may be rarely active.
    val int_issue_count = PopCount(VecInit((0 until exe_units.numIrfReaders).map(i => iss_valids(i))))
    val fp_issue_count  = if (usingFPU) PopCount(fp_pipeline.io.perf_iss_valids) else 0.U
    val total_issue_count = int_issue_count +& fp_issue_count

    val tma_ctr_no_issue  = RegInit(0.U(xLen.W))
    val tma_ctr_issued_c1 = RegInit(0.U(xLen.W))
    val tma_ctr_issued_c2 = RegInit(0.U(xLen.W))
    val tma_ctr_issued_c3 = RegInit(0.U(xLen.W))
    tma_ctr_no_issue  := tma_ctr_no_issue  + (total_issue_count === 0.U)
    tma_ctr_issued_c1 := tma_ctr_issued_c1 + (total_issue_count >= 1.U)
    tma_ctr_issued_c2 := tma_ctr_issued_c2 + (total_issue_count >= 2.U)
    tma_ctr_issued_c3 := tma_ctr_issued_c3 + (total_issue_count >= 3.U)
    dontTouch(tma_ctr_no_issue)
    dontTouch(tma_ctr_issued_c1)
    dontTouch(tma_ctr_issued_c2)
    dontTouch(tma_ctr_issued_c3)

    // Fetch Latency L3: I-cache stall cycles.
    // Counts cycles where frontend s2 stage has a valid request but I-cache hasn't responded
    // and it's not a TLB miss (mutually exclusive with itlb_stall in s2).
    val tma_ctr_icache_stall = RegInit(0.U(xLen.W))
    tma_ctr_icache_stall := tma_ctr_icache_stall + io.ifu.perf.icacheStall
    dontTouch(tma_ctr_icache_stall)

    // Fetch Latency L3: I-TLB stall cycles.
    // Counts cycles where frontend s2 stage has a valid request and ITLB miss is active.
    // Guarded by s2_valid to avoid counting stale register state.
    val tma_ctr_itlb_stall = RegInit(0.U(xLen.W))
    tma_ctr_itlb_stall := tma_ctr_itlb_stall + io.ifu.perf.itlbStall
    dontTouch(tma_ctr_itlb_stall)

    // Fetch Latency L3: branch mispredict recovery cycles.
    // Counts cycles where the frontend has not yet delivered a valid fetch packet
    // after a branch mispredict (b2.mispredict). The FSM arms on b2.mispredict and
    // clears on the first cycle where fetchpacket.valid is true. Only cycles where
    // fetchpacket.valid is false while the FSM is armed are counted.
    // Intentionally scoped to branch mispredicts only, not general frontend resteers
    // (machine clears, RAS corrections, BTB corrections are excluded).
    // If a new b2.mispredict fires while already armed, the FSM stays armed (when-priority).
    val tma_ctr_branch_mispredict_recovery = RegInit(0.U(xLen.W))
    val in_branch_mispredict_recovery = RegInit(false.B)
    when (brupdate.b2.mispredict) {
      in_branch_mispredict_recovery := true.B
    } .elsewhen (io.ifu.fetchpacket.valid) {
      in_branch_mispredict_recovery := false.B
    }
    tma_ctr_branch_mispredict_recovery := tma_ctr_branch_mispredict_recovery +
      (in_branch_mispredict_recovery && !io.ifu.fetchpacket.valid)
    dontTouch(tma_ctr_branch_mispredict_recovery)

    // Populate MMIO counter output vector
    io.tma_counters.get := VecInit(Seq(
      debug_tsc_reg,                // 0: cycles
      debug_irt_reg,                // 1: instret
      tma_ctr_retiring,             // 2: tma_retiring
      tma_ctr_bad_spec,             // 3: tma_bad_speculation (derived)
      tma_ctr_frontend_bound,       // 4: tma_frontend_bound
      tma_ctr_backend_bound,        // 5: tma_backend_bound
      tma_ctr_fetch_latency,        // 6: tma_fetch_latency
      tma_ctr_fetch_bandwidth,      // 7: tma_fetch_bandwidth
      tma_ctr_branch_mispredict,    // 8: tma_branch_mispredict
      tma_ctr_machine_clears,       // 9: tma_machine_clears
      tma_ctr_memory_bound,         // 10: tma_memory_bound
      tma_ctr_core_bound,           // 11: tma_core_bound
      tma_ctr_retired_loads,        // 12: retired_loads
      tma_ctr_retired_stores,       // 13: retired_stores
      tma_ctr_retired_branches,     // 14: retired_branches
      tma_ctr_retired_jals,         // 15: retired_jals
      tma_ctr_retired_jalrs,        // 16: retired_jalrs
      tma_ctr_retired_fp,           // 17: retired_fp
      tma_ctr_retired_amo,          // 18: retired_amo
      tma_ctr_retired_system,       // 19: retired_system
      tma_ctr_rob_full,             // 20: rob_full_cycles
      tma_ctr_ldq_full,             // 21: ldq_full_cycles
      tma_ctr_stq_full,             // 22: stq_full_cycles
      tma_ctr_int_iq_full,          // 23: int_iq_full_cycles
      tma_ctr_mem_iq_full,          // 24: mem_iq_full_cycles
      tma_ctr_branch_mask_full,     // 25: branch_mask_full_cycles
      tma_ctr_rename_stall,         // 26: rename_stall_cycles
      tma_ctr_flush_cycles,         // 27: flush_cycles
      tma_ctr_rollback_cycles,      // 28: rollback_cycles
      tma_ctr_icache_miss,          // 29: icache_miss
      tma_ctr_dcache_miss,          // 30: dcache_miss
      tma_ctr_dcache_rel,           // 31: dcache_release
      tma_ctr_itlb_miss,            // 32: itlb_miss
      tma_ctr_dtlb_miss,            // 33: dtlb_miss
      tma_ctr_l2tlb_miss,           // 34: l2tlb_miss
      tma_ctr_br_mispredict,        // 35: br_mispredict
      tma_ctr_br_resolve,           // 36: br_resolve
      tma_ctr_jalr_mispredict,      // 37: jalr_mispredict
      tma_ctr_br_mispred_bpd,       // 38: br_mispredict_bpd
      tma_ctr_br_mispred_btb,       // 39: br_mispredict_btb
      // New core counters (40-59)
      tma_ctr_dispatch_slots_valid, // 40: dispatch_slots_valid
      tma_ctr_issued_int,           // 41: issued_int_total
      tma_ctr_issued_mem,           // 42: issued_mem_total
      tma_ctr_issued_mul,           // 43: issued_mul_total
      tma_ctr_issued_div,           // 44: issued_div_total
      tma_ctr_flush_xcpt,           // 45: flush_xcpt_events
      tma_ctr_flush_eret,           // 46: flush_eret_events
      tma_ctr_flush_refetch,        // 47: flush_refetch_events
      tma_ctr_flush_next,           // 48: flush_next_events
      tma_ctr_dis_stall,            // 49: dis_stall_cycles
      tma_ctr_br_cond_mispredict,   // 50: br_cond_mispredict
      tma_ctr_br_indirect_mispredict, // 51: br_indirect_mispredict
      tma_ctr_br_ret_mispredict,    // 52: br_ret_mispredict
      tma_ctr_br_no_prediction,     // 53: br_no_prediction
      tma_ctr_fetch_bubble_raw,     // 54: fetch_bubble_raw
      tma_ctr_fetch_slots_delivered,// 55: fetch_slots_delivered
      tma_ctr_decode_backend_stall, // 56: decode_backend_stall
      tma_ctr_int_iq_empty,         // 57: int_iq_empty_cycles
      tma_ctr_mem_iq_empty,         // 58: mem_iq_empty_cycles
      tma_ctr_sfb_opt_events        // 59: sfb_opt_events
    ) ++ Seq(
      // Memory ordering counters (60-67)
      tma_ctr_stld_fwd_stall_cycles,   // 60
      tma_ctr_stld_fwd_success,        // 61
      tma_ctr_stld_fwd_wakeup_retries, // 62
      tma_ctr_stld_block_load_wakeup,  // 63
      tma_ctr_mem_order_failures,      // 64
      tma_ctr_load_ordering_failures,  // 65
      tma_ctr_load_spec_mispredict,    // 66
      tma_ctr_load_nack_retries        // 67
    ) ++ Seq(
      // Data dependency counters (68-74)
      tma_ctr_dep_stall_cycles,         // 68
      tma_ctr_operand_wait_slot_cycles, // 69
      tma_ctr_iq_dispatched_ready,      // 70
      tma_ctr_iq_dispatched_not_ready,  // 71
      tma_ctr_issued_with_poison,       // 72
      tma_ctr_ldspec_squash_grants,     // 73
      tma_ctr_spec_ld_wakeup_events     // 74
    ) ++ Seq.fill(BoomPerfCounterConsts.L2_INLINE_NUM_COUNTERS)(0.U(xLen.W)) ++ Seq(
      // OOO engine counters (92-98)
      tma_ctr_int_preg_stall,           // 92: int_preg_stall_cycles
      tma_ctr_fp_preg_stall,            // 93: fp_preg_stall_cycles
      tma_ctr_retire_width_0,           // 94: retire_width_0_cycles
      tma_ctr_retire_width_1,           // 95: retire_width_1_cycles
      tma_ctr_retire_width_2,           // 96: retire_width_2_cycles
      tma_ctr_retire_width_3,           // 97: retire_width_3_cycles
      tma_ctr_retire_width_4            // 98: retire_width_4_cycles
    ) ++ Seq(
      // Fetch/decode counters (99)
      tma_ctr_icache_lookups            // 99: icache_lookups (io.resp.valid || s2_miss; miss-rate denominator)
    ) ++ Seq(
      // L3 TMA counters (100-108): Intel-inspired BOOM-native observability counters
      tma_ctr_l1d_miss_pending,         // 100: l1d_miss_pending (cycles with demand L1D refill path active)
      tma_ctr_divider_active,           // 101: divider_active (cycles with any INT/FP divider busy)
      tma_ctr_no_issue,                 // 102: no_issue (cycles with zero uops issued)
      tma_ctr_issued_c1,                // 103: issued_c1 (cycles with >= 1 uop issued)
      tma_ctr_issued_c2,                // 104: issued_c2 (cycles with >= 2 uops issued)
      tma_ctr_issued_c3,                // 105: issued_c3 (cycles with >= 3 uops issued)
      tma_ctr_icache_stall,             // 106: icache_stall (cycles frontend stalled on I-cache miss)
      tma_ctr_itlb_stall,              // 107: itlb_stall (cycles frontend stalled on ITLB miss)
      tma_ctr_branch_mispredict_recovery // 108: branch_mispredict_recovery (mispredict-to-first-fetch cycles)
    ) ++ Seq.fill(BoomPerfCounterConsts.L2_EXTRA_NUM_COUNTERS)(0.U(xLen.W))
      // L2 extra counters (appended to avoid shifting existing counter indices; overridden in tile.scala):
      // 109-113: l2_l1pf_miss, l2_demand_miss_{read_data,read_instruct,write,upgrade}
    ++ Seq(
      // Core extra counters (114-116)
      tma_ctr_dcache_load_miss,         // 114: dcache_load_miss
      tma_ctr_dcache_store_miss,        // 115: dcache_store_miss
      tma_ctr_dcache_accesses           // 116: total_l1_d_accesses
    )
    )
  } // end enableTMACounters

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Register Rename Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // Inputs
  for (rename <- rename_stages) {
    rename.io.kill := io.ifu.redirect_flush
    rename.io.brupdate := brupdate

    rename.io.debug_rob_empty := rob.io.empty

    rename.io.dec_fire := dec_fire
    rename.io.dec_uops := dec_uops

    rename.io.dis_fire := dis_fire
    rename.io.dis_ready := dis_ready
    rename.io.dis_fast_issued := VecInit(Seq.fill(coreWidth)(false.B)) // FastIssue: the int stage's is set below

    rename.io.com_valids := rob.io.commit.valids
    rename.io.com_uops := rob.io.commit.uops
    rename.io.rbk_valids := rob.io.commit.rbk_valids
    rename.io.rollback := rob.io.commit.rollback
    rename.io.fast_flush := ffr_fire   // FastRecovery: restore from the committed state (a no-op on flush_on_commit flushes)
  }


  // Outputs
  dis_uops := rename_stage.io.ren2_uops
  dis_valids := rename_stage.io.ren2_mask
  ren_stalls := rename_stage.io.ren_stalls


  /**
   * TODO This is a bit nasty, but it's currently necessary to
   * split the INT/FP rename pipelines into separate instantiations.
   * Won't have to do this anymore with a properly decoupled FP pipeline.
   */
  for (w <- 0 until coreWidth) {
    val i_uop   = rename_stage.io.ren2_uops(w)
    val f_uop   = if (usingFPU) fp_rename_stage.io.ren2_uops(w) else NullMicroOp
    val p_uop   = if (enableSFBOpt) pred_rename_stage.io.ren2_uops(w) else NullMicroOp
    val f_stall = if (usingFPU) fp_rename_stage.io.ren_stalls(w) else false.B
    val p_stall = if (enableSFBOpt) pred_rename_stage.io.ren_stalls(w) else false.B

    // lrs1 can "pass through" to prs1. Used solely to index the csr file.
    dis_uops(w).prs1 := Mux(dis_uops(w).lrs1_rtype === RT_FLT, f_uop.prs1,
                        Mux(dis_uops(w).lrs1_rtype === RT_FIX, i_uop.prs1, dis_uops(w).lrs1))
    dis_uops(w).prs2 := Mux(dis_uops(w).lrs2_rtype === RT_FLT, f_uop.prs2, i_uop.prs2)
    dis_uops(w).prs3 := f_uop.prs3
    dis_uops(w).ppred := p_uop.ppred
    dis_uops(w).pdst := Mux(dis_uops(w).dst_rtype  === RT_FLT, f_uop.pdst,
                        Mux(dis_uops(w).dst_rtype  === RT_FIX, i_uop.pdst,
                                                               p_uop.pdst))
    dis_uops(w).stale_pdst := Mux(dis_uops(w).dst_rtype === RT_FLT, f_uop.stale_pdst, i_uop.stale_pdst)

    dis_uops(w).prs1_busy := i_uop.prs1_busy && (dis_uops(w).lrs1_rtype === RT_FIX) ||
                             f_uop.prs1_busy && (dis_uops(w).lrs1_rtype === RT_FLT)
    dis_uops(w).prs2_busy := i_uop.prs2_busy && (dis_uops(w).lrs2_rtype === RT_FIX) ||
                             f_uop.prs2_busy && (dis_uops(w).lrs2_rtype === RT_FLT)
    dis_uops(w).prs3_busy := f_uop.prs3_busy && dis_uops(w).frs3_en
    dis_uops(w).ppred_busy := p_uop.ppred_busy && dis_uops(w).is_sfb_shadow

    ren_stalls(w) := rename_stage.io.ren_stalls(w) || f_stall || p_stall
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Dispatch Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  //-------------------------------------------------------------
  // Rename2/Dispatch pipeline logic

  val dis_prior_slot_valid = dis_valids.scanLeft(false.B) ((s,v) => s || v)
  val dis_prior_slot_unique = (dis_uops zip dis_valids).scanLeft(false.B) {case (s,(u,v)) => s || v && u.is_unique}
  val wait_for_empty_pipeline = (0 until coreWidth).map(w => (dis_uops(w).is_unique || custom_csrs.disableOOO) &&
                                  (!rob.io.empty_dis || !io.lsu.fencei_rdy || dis_prior_slot_valid(w))) // TimingRobEmpty
  val rocc_shim_busy = if (usingRoCC) !exe_units.rocc_unit.io.rocc.rxq_empty else false.B
  val wait_for_rocc = (0 until coreWidth).map(w =>
                        (dis_uops(w).is_fence || dis_uops(w).is_fencei) && (io.rocc.busy || rocc_shim_busy))
  val rxq_full = if (usingRoCC) exe_units.rocc_unit.io.rocc.rxq_full else false.B
  val block_rocc = (dis_uops zip dis_valids).map{case (u,v) => v && u.uopc === uopROCC}.scanLeft(rxq_full)(_||_)
  val dis_rocc_alloc_stall = (dis_uops.map(_.uopc === uopROCC) zip block_rocc) map {case (p,r) =>
                               if (usingRoCC) p && r else false.B}

  // RetHold (ooo): a return (jalr, rd = x0, rs1 = x1 / x5) that is the youngest valid rename-2 uop while decode is empty
  // may be checked by the jump unit before its (correctly predicted) target packet is in the FTQ (!next_val ->
  // mispredict, functional-unit.scala). Hold it until a later packet reaches decode (its FTQ entry then exists), at most
  // retHoldCycles cycles. Every input is a flop (rename-2 uop fields and valids, the fetch-buffer output valid, the
  // counter); the counter's clear reads the late dis_fire only into the counter register.
  val ret_hold = if (retHoldCycles == 0) Seq.fill(coreWidth)(false.B) else {
    val ret_cand = (0 until coreWidth).map { w =>
      val younger_valid = if (w == coreWidth - 1) false.B else dis_valids.drop(w + 1).reduce(_||_)
      dis_valids(w) && dis_uops(w).is_jalr && !dis_uops(w).ldst_val &&
        (dis_uops(w).lrs1 === 1.U || dis_uops(w).lrs1 === 5.U) && !dis_uops(w).exception && !younger_valid
    }
    val ret_hold_cnt = RegInit(0.U(3.W))
    val hold = (0 until coreWidth).map(w => ret_cand(w) && !dec_valids.reduce(_||_) && ret_hold_cnt < retHoldCycles.U)
    val ret_kill = io.ifu.redirect_flush || brupdate.b1.mispredict_mask =/= 0.U || brupdate.b2.mispredict
    when (ret_kill || !ret_cand.reduce(_||_) || (ret_cand zip dis_fire).map { case (c, f) => c && f }.reduce(_||_)) {
      ret_hold_cnt := 0.U
    } .elsewhen (hold.reduce(_||_)) {
      ret_hold_cnt := ret_hold_cnt + 1.U
    }
    hold
  }

  val dis_hazards = (0 until coreWidth).map(w =>
                      dis_valids(w) &&
                      (  !rob.io.ready
                      || ren_stalls(w)
                      || io.lsu.ldq_full(w) && dis_uops(w).uses_ldq
                      || io.lsu.stq_full(w) && dis_uops(w).uses_stq
                      || !dispatcher.io.ren_uops(w).ready
                      || wait_for_empty_pipeline(w)
                      || wait_for_rocc(w)
                      || ret_hold(w) // RetHold
                      || dis_prior_slot_unique(w)
                      || dis_rocc_alloc_stall(w)
                      || brupdate.b1.mispredict_mask =/= 0.U
                      || brupdate.b2.mispredict
                      || (if (enableDisLateKill) redirect_flush_early else io.ifu.redirect_flush)))




  io.lsu.fence_dmem := (dis_valids zip wait_for_empty_pipeline).map {case (v,w) => v && w} .reduce(_||_)

  val dis_stalls = dis_hazards.scanLeft(false.B) ((s,h) => s || h).takeRight(coreWidth)
  // TimingDispatchKill: xr_fire stalls every lane at once (a hazard of the first valid lane, then the prefix), so the fire
  // is the early-hazard fire with xr_fire masked off at the end: the same dis_fire for every consumer
  val dis_fire_early = dis_valids zip dis_stalls map {case (v,s) => v && !s}
  dis_fire := dis_fire_early.map(_ && !dis_late_kill)
  // ... and the last lane's stall is the early one or xr_fire with any valid lane (the parent's dis_stalls.last)
  val dis_stalls_last = dis_stalls.last || (dis_late_kill && dis_valids.reduce(_||_))
  dis_ready := !dis_stalls_last

  if (usingPMU) {
    val registry = p(PMUScopeKey).get
    // BasicDispatcher requires capacity in every issue queue, independently of
    // stale iq_type bits in an invalid input. Free-list valid is likewise raw capacity.
    val int_capacity = BoringUtils.bore(rename_stage.freelist.io.alloc_pregs.head.valid)
    val fp_capacity = if (usingFPU)
      BoringUtils.bore(fp_rename_stage.freelist.io.alloc_pregs.head.valid) else true.B
    val rob_full = BoringUtils.bore(rob.full)
    val rob_draining = BoringUtils.bore(rob.rob_state) === rob.s_wait_till_empty
    val empty_capacity = rob.io.ready && int_capacity && fp_capacity &&
      dispatcher.io.ren_uops.head.ready && !io.lsu.ldq_full(0) && !io.lsu.stq_full(0) &&
      !dec_brmask_logic.io.debug_branch_mask.andR && !dec_xcpt_stall
    val redirect = io.ifu.redirect_flush || brupdate.b1.mispredict_mask.orR ||
      brupdate.b2.mispredict || rob.io.commit.rollback
    val control_stall = csr.io.csr_stall
    val events = PMUEventLogic.dispatch(
      dis_valids.toSeq, dis_fire.toSeq,
      Seq.fill(coreWidth)(rob_full), ren_stalls.toSeq,
      dispatcher.io.ren_uops.map(u => !u.ready).toSeq,
      (0 until coreWidth).map(w => io.lsu.ldq_full(w) && dis_uops(w).uses_ldq),
      (0 until coreWidth).map(w => io.lsu.stq_full(w) && dis_uops(w).uses_stq),
      (0 until coreWidth).map(w => rob_draining || wait_for_empty_pipeline(w) || wait_for_rocc(w) || dis_prior_slot_unique(w)),
      dis_rocc_alloc_stall, redirect, control_stall, empty_capacity)

    registry.register("branch.mispredict_redirects", pmu_branch_redirect.get, unit = "redirects",
      description = "Selected branch recovery redirects, excluding higher-priority ROB flushes")
    registry.register("pipeline.dispatched_uops", events.dispatched, unit = "uops",
      description = "Uops accepted at dispatch, including speculative and predicated work")
    val cycleEvents = Seq(
      ("pipeline.frontend_starved_cycles", events.frontend_starved,
        "Empty dispatch with ROB, INT/FP register, all issue-queue, LDQ/STQ and branch-tag capacity; excludes recovery, CSR and decode-exception blocking"),
      ("pipeline.backend_blocked_cycles", events.backend_blocked,
        "First waiting dispatch lane blocked by ROB, rename, dispatcher, LDQ/STQ or RoCC allocation; excludes recovery and CSR stalls"),
      ("pipeline.redirect_blocked_cycles", events.redirect_blocked,
        "Explicit redirect or rollback control active, excluding CSR stalls; does not include subsequent refill delay"),
      ("pipeline.rob_blocked_cycles", events.rob_blocked,
        "First waiting dispatch lane blocked by a full ROB; excludes recovery and CSR stalls"),
      ("pipeline.rename_blocked_cycles", events.rename_blocked,
        "First waiting dispatch lane has an INT/FP/predicate rename stall; excludes recovery and CSR stalls"),
      ("pipeline.issue_queue_blocked_cycles", events.issue_queue_blocked,
        "First waiting lane blocked by dispatcher readiness; BasicDispatcher requires all queues ready, even queues unused by that uop"),
      ("lsu.ldq_blocked_cycles", events.ldq_blocked,
        "First waiting dispatch lane uses LDQ and cannot allocate; excludes recovery and CSR stalls"),
      ("lsu.stq_blocked_cycles", events.stq_blocked,
        "First waiting dispatch lane uses STQ and cannot allocate; excludes recovery and CSR stalls"),
      ("pipeline.serialization_blocked_cycles", events.serialization_blocked,
        "First waiting lane blocked by ROB draining, unique instruction, drain/order or RoCC fence conditions; excludes recovery and CSR stalls"))
    cycleEvents.foreach { case (name, condition, description) =>
      registry.register(name, condition, unit = "cycles", description = description)
    }
  }

  //-------------------------------------------------------------
  // LDQ/STQ Allocation Logic

  for (w <- 0 until coreWidth) {
    // Dispatching instructions request load/store queue entries when they can proceed.
    dis_uops(w).ldq_idx := io.lsu.dis_ldq_idx(w)
    dis_uops(w).stq_idx := io.lsu.dis_stq_idx(w)
  }

  //-------------------------------------------------------------
  // Rob Allocation Logic

  rob.io.enq_valids := dis_fire
  rob.io.enq_uops   := dis_uops
  // DispatchPack (RowPack): decode fired part of the fetch-buffer head row, but the row was not dequeued (its last
  // lane did not fire). The rest of the row arrives later, as the next decode group, in the remaining lanes (decode
  // never leaves an FB row before its last lane fires). Keep the ROB tail row open when this group dispatches, so the
  // rest of the row fills the same ROB row; the ROB's existing partial-row machinery (rob_tail_lsb, r_partial_row,
  // the b2 tail reset, rollback) handles it as it handles a dispatch partial stall. The bit follows the rename-2
  // registers (same kill and enable as RenameStage's r_valid).
  // Merge: SeamlessFetch's FB realign does leave an incomplete FB row early, but only by draining it, which raises
  // fetchpacket.ready (dec_drain) in the cycle its last valid lanes fire, so dec_row_open is low and the ROB row closes
  // as the next packet starts at decode lane 0. FastFlushRestore's tail snap follows a flush, which clears the bit.
  val dec_row_open  = dec_fire.reduce(_||_) && !(io.ifu.fetchpacket.valid && io.ifu.fetchpacket.ready)
  val ren2_row_open = RegInit(false.B)
  when (io.ifu.redirect_flush) {
    ren2_row_open := false.B
  } .elsewhen (dis_ready) {
    ren2_row_open := dec_row_open
  }
  rob.io.enq_partial_stall := dis_stalls_last || (enableRowPack.B && ren2_row_open) // TODO come up with better ROB compacting scheme.
  rob.io.debug_tsc := debug_tsc_reg
  rob.io.csr_stall := csr.io.csr_stall

  // Minor hack: ecall and breaks need to increment the FTQ deq ptr earlier than commit, since
  // they write their PC into the CSR the cycle before they commit.
  // Since these are also unique, increment the FTQ ptr when they are dispatched
  when (RegNext(dis_fire.reduce(_||_) && dis_uops(PriorityEncoder(dis_fire)).is_sys_pc2epc)) {
    io.ifu.commit.valid := true.B
    io.ifu.commit.bits  := RegNext(dis_uops(PriorityEncoder(dis_valids)).ftq_idx)
  }

  for (w <- 0 until coreWidth) {
    // note: this assumes uops haven't been shifted - there's a 1:1 match between PC's LSBs and "w" here
    // (thus the LSB of the rob_idx gives part of the PC)
    if (coreWidth == 1) {
      dis_uops(w).rob_idx := rob.io.rob_tail_idx
    } else {
      dis_uops(w).rob_idx := Cat(rob.io.rob_tail_idx >> log2Ceil(coreWidth).U,
                               w.U(log2Ceil(coreWidth).W))
    }
  }

  //-------------------------------------------------------------
  // RoCC allocation logic
  if (usingRoCC) {
    for (w <- 0 until coreWidth) {
      // We guarantee only decoding 1 RoCC instruction per cycle
      dis_uops(w).rxq_idx := exe_units.rocc_unit.io.rocc.rxq_idx(w)
    }
  }

  //-------------------------------------------------------------
  // Dispatch to issue queues

  // Get uops from rename2
  for (w <- 0 until coreWidth) {
    dispatcher.io.ren_uops(w).valid := dis_fire(w)
    dispatcher.io.ren_uops(w).bits  := dis_uops(w)
  }
  dispatcher.io.ren_candidate_valids := dis_valids // DispatchPack (RankAdmit): pre-hazard rename-2 valids

  var iu_idx = 0
  // Send dispatched uops to correct issue queues
  // Backpressure through dispatcher if necessary
  for (i <- 0 until issueParams.size) {
    if (issueParams(i).iqType == IQT_FP.litValue) {
       fp_pipeline.io.dis_uops <> dispatcher.io.dis_uops(i)
    } else {
       issue_units(iu_idx).io.dis_uops <> dispatcher.io.dis_uops(i)
       // TimingDispatchKill: the dispatcher's valid (dispatch.scala: lane w -> port w when the uop uses this queue)
       // before the E-cycle redirect kill, and that kill
       if (enableDisLateKill || enableDisCand) {
         require (issueParams(i).dispatchWidth == coreWidth,
           "[core] TimingDispatchKill needs a lane-w -> port-w dispatcher (BasicDispatcher / RankAdmitDispatcher)")
         for (w <- 0 until coreWidth) {
           // TimingDispatchCand: the pre-hazard candidate (rename-2 valid); dis_fire_late gates the IQ's ends
           issue_units(iu_idx).io.dis_early_valids(w) := (if (enableDisCand) dis_valids(w) else dis_fire_early(w)) &&
             ((dis_uops(w).iq_type & issueParams(i).iqType.U) =/= 0.U)
         }
       } else {
         issue_units(iu_idx).io.dis_early_valids := DontCare
       }
       issue_units(iu_idx).io.dis_late_kill := dis_late_kill
       issue_units(iu_idx).io.dis_fire_late := dis_fire
       iu_idx += 1
    }
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Issue Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  require (issue_units.map(_.issueWidth).sum == exe_units.length)

  var iss_wu_idx = 1
  var ren_wu_idx = 1
  // The 0th wakeup port goes to the ll_wbarb
  int_iss_wakeups(0).valid := ll_wbarb.io.out.fire && ll_wbarb.io.out.bits.uop.dst_rtype === RT_FIX
  int_iss_wakeups(0).bits  := ll_wbarb.io.out.bits

  int_ren_wakeups(0).valid := ll_wbarb.io.out.fire && ll_wbarb.io.out.bits.uop.dst_rtype === RT_FIX
  int_ren_wakeups(0).bits  := ll_wbarb.io.out.bits

  for (i <- 1 until memWidth) {
    int_iss_wakeups(i).valid := mem_resps(i).valid && mem_resps(i).bits.uop.dst_rtype === RT_FIX
    int_iss_wakeups(i).bits  := mem_resps(i).bits

    int_ren_wakeups(i).valid := mem_resps(i).valid && mem_resps(i).bits.uop.dst_rtype === RT_FIX
    int_ren_wakeups(i).bits  := mem_resps(i).bits
    iss_wu_idx += 1
    ren_wu_idx += 1
  }

  // TimingFastWake: the int IQ port of each int exe unit (the issue-port loop below assigns them in this order)
  val intIqPortOf: Map[Int, Int] = {
    var c = 0
    val m = scala.collection.mutable.Map[Int, Int]()
    for (w <- 0 until exe_units.length) {
      if (exe_units(w).readsIrf && !(exe_units(w).hasMem || exe_units(w).hasStd)) { m(w) = c; c += 1 }
    }
    m.toMap
  }

  // FastIssue: the fast wakeups actually broadcast by each issue port (exe unit i is issue port i) this cycle
  // (SpecHitWake: those that reach the rename busy table)
  val fast_wake_valids = WireInit(VecInit(Seq.fill(exe_units.length)(false.B)))
  // SpecHitWake: per issue-wakeup port, the mem pipes its (fast) wakeup speculated on; 0 on every other port
  val int_iss_wakeup_spec_src = WireInit(VecInit(Seq.fill(numIntIssueWakeupPorts)(0.U(memWidth.W))))

  // loop through each issue-port (exe_units are statically connected to an issue-port)
  for (i <- 0 until exe_units.length) {
    if (exe_units(i).writesIrf) {
      val fast_wakeup = Wire(Valid(new ExeUnitResp(xLen)))
      val slow_wakeup = Wire(Valid(new ExeUnitResp(xLen)))
      fast_wakeup := DontCare
      slow_wakeup := DontCare

      val resp = exe_units(i).io.iresp
      assert(!(resp.valid && resp.bits.uop.rf_wen && resp.bits.uop.dst_rtype =/= RT_FIX))

      // Fast Wakeup (uses just-issued uops that have known latencies)
      fast_wakeup.bits.uop := iss_uops(i)
      val fast_wakeup_ref   = iss_valids(i) &&
                              iss_uops(i).bypassable &&
                              iss_uops(i).dst_rtype === RT_FIX &&
                              iss_uops(i).ldst_val &&
                              !(io.lsu.ld_miss && (iss_uops(i).iw_p1_poisoned || iss_uops(i).iw_p2_poisoned))
      fast_wakeup.valid    := fast_wakeup_ref
      // TimingFastWake (timing): a bypassable unit's fast-wakeup valid from the int IQ, formed beside its grants (the
      // issued uop's own fields from flops) instead of decoded from the one-hot-muxed iss_uops after the select; the
      // valid then reaches every IQ slot's wakeup compare (and the mem IQ's p*_now poison) ahead of the uop mux. Equal.
      if (enableTimingFastWake && exe_units(i).bypassable) {
        require(exe_units(i).readsIrf && !exe_units(i).hasMem && !exe_units(i).hasStd,
          "TimingFastWake: a bypassable unit must be an int IQ port")
        fast_wakeup.valid := int_iss_unit.io.iss_fast_wake(intIqPortOf(i))
        assert(fast_wakeup.valid === fast_wakeup_ref, "[core] TimingFastWake: the IQ's fast wakeup differs")
      }

      // Slow Wakeup (uses write-port to register file)
      slow_wakeup.bits.uop := resp.bits.uop
      slow_wakeup.valid    := resp.valid &&
                                resp.bits.uop.rf_wen &&
                                !resp.bits.uop.bypassable &&
                                resp.bits.uop.dst_rtype === RT_FIX

      // FastMulDiv-R4: on the multiplier's unit the slow-wakeup port carries only MUL writebacks (its
      // other uops are bypassable ALU ops), so it carries the MUL's exact early wakeup instead: a
      // dependent issues 3 cycles after the MUL (imulLatency 2) and reads the product through the
      // regfile write->read bypass. Same port count; only units whose sole slow writer is the MUL.
      val mulOnlySlowWriter = exe_units(i).hasMul && exe_units(i).hasAlu && !exe_units(i).hasDiv &&
        !exe_units(i).hasJmpUnit && !exe_units(i).hasCSR && !exe_units(i).hasIfpu && !exe_units(i).hasRocc
      if (enableFastMul && exe_units(i).hasMul && !mulOnlySlowWriter) {
        println(s"[FastMulDiv] exe unit ${i} shares its multiplier with another slow writer; MUL keeps the writeback wakeup")
      }
      if (enableFastMul && mulOnlySlowWriter && !enableMulUse2) {
        slow_wakeup.bits.uop := exe_units(i).io.mul_wakeup.bits
        slow_wakeup.valid    := exe_units(i).io.mul_wakeup.valid
      }
      // MulDivChain (mulUse2): the MUL announces its pdst from register read (exe unit i is register-read port r),
      // a cycle before E: a dependent issues 2 cycles after the MUL and reads the product from the unit's E+1 bypass
      // (io.mul_bypass), later ones from the regfile as before. rrd_valids are exactly the uops that enter execute
      // (flush, branch kill and SpecHitWake cancel removed), so no dependent wakes on a MUL that does not execute.
      if (enableFastMul && mulOnlySlowWriter && enableMulUse2) {
        val r = (0 until i).count(j => exe_units(j).readsIrf)
        require(exe_units(i).readsIrf)
        val ru = iregister_read.io.rrd_uops(r)
        slow_wakeup.bits     := DontCare
        slow_wakeup.bits.uop := ru
        slow_wakeup.valid    := iregister_read.io.rrd_valids(r) && ru.fu_code_is(FU_MUL) && ru.ldst_val &&
                                ru.dst_rtype === RT_FIX
      }
      if (enableFastMul && mulOnlySlowWriter) {
        assert(!(resp.valid && resp.bits.uop.rf_wen && !resp.bits.uop.bypassable && resp.bits.uop.dst_rtype === RT_FIX &&
                 !resp.bits.uop.fu_code_is(FU_MUL)), "FastMul: a non-MUL slow writeback on the multiplier unit")
      }

      // SpecHitWake: a speculatively issued uop's fast wakeup reaches the IQs ("now"-poisoned through spec_src) but not
      // the rename busy table; its register-read survival clears that (the spec_confirm rename ports below)
      val fast_wakeup_ren = Wire(Valid(new ExeUnitResp(xLen)))
      fast_wakeup_ren       := fast_wakeup
      fast_wakeup_ren.valid := fast_wakeup.valid && (if (enableSpecHitWake) iss_uops(i).iw_spec_src === 0.U else true.B)

      if (exe_units(i).bypassable) {
        int_iss_wakeups(iss_wu_idx) := fast_wakeup
        if (enableSpecHitWake) int_iss_wakeup_spec_src(iss_wu_idx) := iss_uops(i).iw_spec_src
        iss_wu_idx += 1
        fast_wake_valids(i) := fast_wakeup_ren.valid // FastIssue
      }
      if (!exe_units(i).alwaysBypassable) {
        int_iss_wakeups(iss_wu_idx) := slow_wakeup
        iss_wu_idx += 1
      }

      if (exe_units(i).bypassable) {
        int_ren_wakeups(ren_wu_idx) := fast_wakeup_ren
        ren_wu_idx += 1
      }
      if (!exe_units(i).alwaysBypassable) {
        int_ren_wakeups(ren_wu_idx) := slow_wakeup
        ren_wu_idx += 1
      }
    }
  }
  require (iss_wu_idx == numIntIssueWakeupPorts)
  require (iss_wu_idx == ren_wu_idx) // the issue wakeups' rename copies; SpecHitWake's confirm ports follow

  // SpecHitWake: a speculative bypassable uop that survived register read (its loads hit) clears its pdst in the rename
  // busy table one cycle after its fast wakeup (exe unit i is register-read port i), and the same pdsts reach both IQs
  // for their dispatching uops. The register-read kill already covers flushes and branch kills.
  val shw_confirms = (0 until exe_units.length).filter(i => exe_units(i).bypassable)
                       .map(i => iregister_read.io.spec_confirm(i))
  require (!enableSpecHitWake || shw_confirms.length == numSpecConfirmPorts)
  if (enableSpecHitWake) {
    for (c <- shw_confirms) {
      int_ren_wakeups(ren_wu_idx).valid               := c.valid
      int_ren_wakeups(ren_wu_idx).bits                := DontCare
      int_ren_wakeups(ren_wu_idx).bits.uop            := NullMicroOp
      int_ren_wakeups(ren_wu_idx).bits.uop.pdst       := c.bits
      int_ren_wakeups(ren_wu_idx).bits.uop.dst_rtype  := RT_FIX
      ren_wu_idx += 1
    }
  }
  require (ren_wu_idx == numIntRenameWakeupPorts)
  for (iu <- issue_units) {
    for ((port, k) <- iu.io.spec_confirm.zipWithIndex) {
      if (enableSpecHitWake) {
        port.valid := shw_confirms(k).valid
        port.bits  := shw_confirms(k).bits
      } else {
        port.valid := false.B
        port.bits  := 0.U
      }
    }
  }

  // FastIssue (busy-table rule): a bypassable uop issued in its dispatch cycle broadcasts its fast wakeup in the same
  // cycle rename re-busies its pdst; busy_table_next = (busy & ~wb) | rebusy would leave it busy forever, so that
  // slot's re-busy is dropped (next state only). Exe unit i is issue port i (as in the fast-wakeup code above), and
  // rename-2 slot w is dispatch slot w (BasicDispatcher and RankAdmitDispatcher are 1:1). DC uops are never poisoned,
  // so fast_wake_valids is exactly the busy table's same-cycle wakeup of that pdst.
  require (exe_units.length == exe_units.numIrfReaders)
  rename_stage.io.dis_fast_issued := VecInit((0 until coreWidth).map(w =>
    (0 until exe_units.length).map(i => fast_wake_valids(i) && iss_dis_oh(i)(w)).foldLeft(false.B)(_||_)))

  // jmp unit performs fast wakeup of the predicate bits
  require (jmp_unit.bypassable)
  // SfbPort3: the setters issue on sfb_unit's port
  pred_wakeup.valid := (iss_valids(sfb_unit_idx) &&
                        iss_uops(sfb_unit_idx).is_sfb_br &&
                        !(io.lsu.ld_miss && (iss_uops(sfb_unit_idx).iw_p1_poisoned || iss_uops(sfb_unit_idx).iw_p2_poisoned))
  )
  pred_wakeup.bits.uop := iss_uops(sfb_unit_idx)
  pred_wakeup.bits.fflags := DontCare
  pred_wakeup.bits.data := DontCare
  pred_wakeup.bits.predicated := DontCare

  // Reuse the special load ports for confirmed, unpoisoned tags or legacy hit speculation.
  // Normal writeback/rename wakeups above remain active for consumers arriving after this pulse.
  issue_units map { iu =>
    if (enableConfirmedLoadWake) {
      iu.io.spec_ld_wakeup := io.lsu.confirmed_ld_wakeup
    } else {
      iu.io.spec_ld_wakeup := io.lsu.spec_ld_wakeup
    }
  }
  // SpecHitWake: the LSU's s1 load announces and registered per-pipe cancel (both 0 with the feature off)
  issue_units map { iu =>
    iu.io.spec_hit_wakeup := io.lsu.spec_hit_wakeup
    iu.io.spec_hit_miss   := io.lsu.spec_hit_miss
  }
  iregister_read.io.spec_hit_miss := io.lsu.spec_hit_miss
  // FastIssue: the LSU's registered store-drain hint steers the mem IQ's loads to the highest free port
  mem_iss_unit.io.load_port_hint := io.lsu.stq_drain_hint
  int_iss_unit.io.load_port_hint := false.B
  // SafeLoadPick: the LDQ entries' no_jump bits (LSU registers) for the mem IQ's second AGU pick
  mem_iss_unit.io.ldq_no_jump := io.lsu.ldq_no_jump
  int_iss_unit.io.ldq_no_jump := 0.U


  // Connect the predicate wakeup port
  issue_units map { iu =>
    iu.io.pred_wakeup_port.valid := false.B
    iu.io.pred_wakeup_port.bits := DontCare
  }
  if (enableSFBOpt) {
    int_iss_unit.io.pred_wakeup_port.valid := pred_wakeup.valid
    int_iss_unit.io.pred_wakeup_port.bits := pred_wakeup.bits.uop.pdst
  }


  // ----------------------------------------------------------------
  // Connect the wakeup ports to the busy tables in the rename stages

  for ((renport, intport) <- rename_stage.io.wakeups zip int_ren_wakeups) {
    renport <> intport
  }
  if (usingFPU) {
    for ((renport, fpport) <- fp_rename_stage.io.wakeups zip fp_pipeline.io.wakeups) {
       renport <> fpport
    }
  }
  if (enableSFBOpt) {
    pred_rename_stage.io.wakeups(0) := pred_wakeup
  } else {
    pred_rename_stage.io.wakeups := DontCare
  }

  // If we issue loads back-to-back endlessly (probably because we are executing some tight loop)
  // the store buffer will never drain, breaking the memory-model forward-progress guarantee
  // If we see a large number of loads saturate the LSU, pause for a cycle to let a store drain
  val loads_saturating = (mem_iss_unit.io.iss_valids(0) && mem_iss_unit.io.iss_uops(0).uses_ldq)
  val saturating_loads_counter = RegInit(0.U(5.W))
  when (loads_saturating) { saturating_loads_counter := saturating_loads_counter + 1.U }
  .otherwise { saturating_loads_counter := 0.U }
  val pause_mem = RegNext(loads_saturating) && saturating_loads_counter === ~(0.U(5.W))

  var iss_idx = 0
  var int_iss_cnt = 0
  var mem_iss_cnt = 0
  for (w <- 0 until exe_units.length) {
    var fu_types = exe_units(w).io.fu_types
    val exe_unit = exe_units(w)
    if (exe_unit.readsIrf) {
      if (exe_unit.supportedFuncUnits.muld) {
        // Supress just-issued divides from issuing back-to-back, since it's an iterative divider.
        // But it takes a cycle to get to the Exe stage, so it can't tell us it is busy yet.
        val idiv_issued = iss_valids(iss_idx) && iss_uops(iss_idx).fu_code_is(FU_DIV)
        fu_types = fu_types & RegNext(~Mux(idiv_issued, FU_DIV, 0.U))
      }

      if (exe_unit.hasMem || exe_unit.hasStd) { // StoreDataPort-Split: the store-data unit is a mem-IQ port too
        iss_valids(iss_idx) := mem_iss_unit.io.iss_valids(mem_iss_cnt)
        iss_uops(iss_idx)   := mem_iss_unit.io.iss_uops(mem_iss_cnt)
        iss_dis_oh(iss_idx) := mem_iss_unit.io.iss_dis_oh(mem_iss_cnt) // FastIssue
        if (exe_unit.hasStd) {
          // StoreDataPort-Split: a store-data port follows the memWidth AGU ports (IssueUnitCollapsing relies on
          // it). Its fu_types is not gated by pause_mem, which frees the D-cache for a store drain: store data uses no
          // D-cache pipe. The data register moves to operand 1 (prs1 / lrs1_rtype), the unit's single IRF read port,
          // so register read and its rs1 bypass muxes deliver it as rs1_data.
          require (mem_iss_cnt >= memWidth, "[core] the store-data ports must follow the AGU ports of the mem IQ")
          mem_iss_unit.io.fu_types(mem_iss_cnt) := fu_types
          iss_uops(iss_idx).prs1       := mem_iss_unit.io.iss_uops(mem_iss_cnt).prs2
          iss_uops(iss_idx).lrs1_rtype := RT_FIX
          iss_uops(iss_idx).lrs2_rtype := RT_X
        } else {
          // RefireSlot: the AGU port of LSU pipe memWidth-1 issues nothing in a refire_hold cycle (a registered LSU
          // request, as pause_mem), so that pipe has no incoming op for the LSU's re-fire two cycles later
          val rs_block = if (enableRefireSlot && mem_iss_cnt == memWidth - 1) io.lsu.refire_hold else false.B
          mem_iss_unit.io.fu_types(mem_iss_cnt) := Mux(pause_mem || rs_block, 0.U, fu_types)
        }
        mem_iss_cnt += 1
      } else {
        iss_valids(iss_idx) := int_iss_unit.io.iss_valids(int_iss_cnt)
        iss_uops(iss_idx)   := int_iss_unit.io.iss_uops(int_iss_cnt)
        iss_dis_oh(iss_idx) := int_iss_unit.io.iss_dis_oh(int_iss_cnt) // FastIssue
        int_iss_unit.io.fu_types(int_iss_cnt) := fu_types
        int_iss_cnt += 1
      }
      iss_idx += 1
    }
  }
  require(iss_idx == exe_units.numIrfReaders)

  issue_units.map(_.io.tsc_reg := debug_tsc_reg)
  issue_units.map(_.io.brupdate := brupdate)
  issue_units.map(_.io.flush_pipeline := RegNext(rob.io.flush.valid))

  // Load-hit Misspeculations
  require (mem_iss_unit.issueWidth <= 2 + numStdPorts) // StoreDataPort-Split: loads never issue on a store-data port
  issue_units.map(_.io.ld_miss := io.lsu.ld_miss)

  mem_units.map(u => u.io.com_exception := RegNext(rob.io.flush.valid))

  // Wakeup (Issue & Writeback)
  for {
    iu <- issue_units
    ((issport, wakeup), k) <- (iu.io.wakeup_ports zip int_iss_wakeups).zipWithIndex
  }{
    issport.valid := wakeup.valid
    issport.bits.pdst := wakeup.bits.uop.pdst
    issport.bits.poisoned := wakeup.bits.uop.iw_p1_poisoned || wakeup.bits.uop.iw_p2_poisoned
    issport.bits.spec_src := int_iss_wakeup_spec_src(k) // SpecHitWake: non-zero only on fast-wakeup ports

    require (iu.io.wakeup_ports.length == int_iss_wakeups.length)
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Register Read Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // Register Read <- Issue (rrd <- iss)
  iregister_read.io.rf_read_ports <> iregfile.io.read_ports
  iregister_read.io.prf_read_ports := DontCare
  if (enableSFBOpt) {
    iregister_read.io.prf_read_ports <> pregfile.io.read_ports
  }

  for (w <- 0 until exe_units.numIrfReaders) {
    iregister_read.io.iss_valids(w) :=
      iss_valids(w) && !(io.lsu.ld_miss && (iss_uops(w).iw_p1_poisoned || iss_uops(w).iw_p2_poisoned))
  }
  iregister_read.io.iss_uops := iss_uops
  iregister_read.io.iss_uops map { u => u.iw_p1_poisoned := false.B; u.iw_p2_poisoned := false.B }
  // SpecHitWake: register read keeps iw_spec_src (its kill and confirm); only these uops may issue speculatively
  for (w <- 0 until exe_units.numIrfReaders) {
    assert(!(iss_valids(w) && iss_uops(w).iw_spec_src =/= 0.U &&
             (iss_uops(w).uses_stq || iss_uops(w).is_amo || iss_uops(w).is_sfb_br || iss_uops(w).is_sfb_shadow ||
              iss_uops(w).is_fence || iss_uops(w).is_fencei || iss_uops(w).is_unique ||
              iss_uops(w).dst_rtype === RT_FLT || iss_uops(w).fu_code_is(FU_CSR))),
      "SpecHitWake: stores, AMOs, SFB uops, fences, unique uops, CSR ops and FP destinations never issue speculatively")
  }

  iregister_read.io.brupdate := brupdate
  iregister_read.io.kill   := RegNext(rob.io.flush.valid)
  iregister_read.io.b1_next_mispredict := b1_next_mispredict // TimingB1Kill

  iregister_read.io.bypass := bypasses
  iregister_read.io.pred_bypass := pred_bypasses

  //-------------------------------------------------------------
  // Privileged Co-processor 0 Register File
  // Note: Normally this would be bad in that I'm writing state before
  // committing, so to get this to work I stall the entire pipeline for
  // CSR instructions so I never speculate these instructions.

  val csr_exe_unit = exe_units.csr_unit

  // for critical path reasons, we aren't zero'ing this out if resp is not valid
  val csr_rw_cmd = csr_exe_unit.io.iresp.bits.uop.ctrl.csr_cmd
  val wb_wdata = csr_exe_unit.io.iresp.bits.data

  csr.io.rw.addr        := csr_exe_unit.io.iresp.bits.uop.csr_addr
  csr.io.rw.cmd         := freechips.rocketchip.rocket.CSR.maskCmd(csr_exe_unit.io.iresp.valid, csr_rw_cmd)
  csr.io.rw.wdata       := wb_wdata

  rob.io.csr_replay.valid := csr_exe_unit.io.iresp.valid && csr.io.rw_stall
  rob.io.csr_replay.bits.uop := csr_exe_unit.io.iresp.bits.uop
  rob.io.csr_replay.bits.cause := MINI_EXCEPTION_CSR_REPLAY
  rob.io.csr_replay.bits.badvaddr := DontCare

  // Extra I/O
  // Delay retire/exception 1 cycle
  csr.io.retire    := RegNext(PopCount(rob.io.commit.arch_valids.asUInt))
  csr.io.exception := RegNext(rob.io.com_xcpt.valid)
  // csr.io.pc used for setting EPC during exception or CSR.io.trace.

  csr.io.pc        := (boom.v5.util.AlignPCToBoundary(io.ifu.get_pc(0).com_pc, icBlockBytes)
                     + RegNext(rob.io.com_xcpt.bits.pc_lob)
                     - Mux(RegNext(rob.io.com_xcpt.bits.edge_inst), 2.U, 0.U))
  // Cause not valid for for CALL or BREAKPOINTs (CSRFile will override it).
  csr.io.cause     := RegNext(rob.io.com_xcpt.bits.cause)
  csr.io.ungated_clock := clock

  val tval_valid = csr.io.exception &&
    csr.io.cause.isOneOf(
      //Causes.illegal_instruction.U, we currently only write 0x0 for illegal instructions
      Causes.breakpoint.U,
      Causes.misaligned_load.U,
      Causes.misaligned_store.U,
      Causes.load_access.U,
      Causes.store_access.U,
      Causes.fetch_access.U,
      Causes.load_page_fault.U,
      Causes.store_page_fault.U,
      Causes.fetch_page_fault.U)

  csr.io.tval := Mux(tval_valid,
    RegNext(encodeVirtualAddress(rob.io.com_xcpt.bits.badvaddr, rob.io.com_xcpt.bits.badvaddr)), 0.U)

  // TODO move this function to some central location (since this is used elsewhere).
  def encodeVirtualAddress(a0: UInt, ea: UInt) =
    if (vaddrBitsExtended == vaddrBits) {
      ea
    } else {
      // Efficient means to compress 64-bit VA into vaddrBits+1 bits.
      // (VA is bad if VA(vaddrBits) != VA(vaddrBits-1)).
      val a = a0.asSInt >> vaddrBits
      val msb = Mux(a === 0.S || a === -1.S, ea(vaddrBits), !ea(vaddrBits-1))
      Cat(msb, ea(vaddrBits-1,0))
    }

  // reading requires serializing the entire pipeline
  csr.io.fcsr_flags.valid := rob.io.commit.fflags.valid
  csr.io.fcsr_flags.bits  := rob.io.commit.fflags.bits
  csr.io.set_fs_dirty.get := rob.io.commit.fflags.valid

  exe_units.withFilter(_.hasFcsr).map(_.io.fcsr_rm := csr.io.fcsr_rm)
  io.fcsr_rm := csr.io.fcsr_rm

  if (usingFPU) {
    fp_pipeline.io.fcsr_rm := csr.io.fcsr_rm
  }

  csr.io.hartid := io.hartid
  csr.io.interrupts := io.interrupts

  // we do not support the H-extension
  csr.io.htval := DontCare
  csr.io.gva := DontCare

// TODO can we add this back in, but handle reset properly and save us
//      the mux above on csr.io.rw.cmd?
//   assert (!(csr_rw_cmd =/= rocket.CSR.N && !exe_units(0).io.resp(0).valid),
//   "CSRFile is being written to spuriously.")

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Execute Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  iss_idx = 0
  var bypass_idx = 0
  for (w <- 0 until exe_units.length) {
    val exe_unit = exe_units(w)
    if (exe_unit.readsIrf) {
      exe_unit.io.req <> iregister_read.io.exe_reqs(iss_idx)

      if (exe_unit.bypassable) {
        for (i <- 0 until exe_unit.numBypassStages) {
          bypasses(bypass_idx) := exe_unit.io.bypass(i)
          bypass_idx += 1
        }
      }
      iss_idx += 1
    }
  }
  // MulDivChain (mulUse2): each multiplier's E+1 product is the last bypass case (the register file's read is the
  // default below it), so the ALUs' same-cycle E bypasses keep their mux depth; its data is a register output
  if (enableMulUse2) {
    for (w <- 0 until exe_units.length) {
      if (exe_units(w).hasMul) {
        require(exe_units(w).readsIrf, "MulDivChain: the multiplier's unit reads the IRF")
        bypasses(bypass_idx) := exe_units(w).io.mul_bypass
        bypass_idx += 1
      }
    }
  }
  require (bypass_idx == exe_units.numTotalBypassPorts)
  for (i <- 0 until sfb_unit.numBypassStages) {
    pred_bypasses(i) := sfb_unit.io.bypass(i) // SfbPort3
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Load/Store Unit ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // enqueue basic load/store info in Decode
  for (w <- 0 until coreWidth) {
    io.lsu.dis_uops(w).valid := dis_fire(w)
    io.lsu.dis_uops(w).bits  := dis_uops(w)
    io.lsu.dis_uops_valid_early(w) := dis_valids(w)
  }

  // tell LSU about committing loads and stores to clear entries
  io.lsu.commit                  := rob.io.commit

  // tell LSU that it should fire a load that waits for the rob to clear
  io.lsu.commit_load_at_rob_head := rob.io.com_load_is_at_rob_head

  //com_xcpt.valid comes too early, will fight against a branch that resolves same cycle as an exception
  io.lsu.exception := RegNext(rob.io.flush.valid)

  // Handle Branch Mispeculations
  io.lsu.brupdate := brupdate
  io.lsu.rob_head_idx := rob.io.rob_head_idx
  io.lsu.rob_pnr_idx  := rob.io.rob_pnr_idx

  io.lsu.tsc_reg := debug_tsc_reg


  if (usingFPU) {
    io.lsu.fp_stdata <> fp_pipeline.io.to_sdq
  }

  // StoreDataPort-Split: integer store data from the store-data units, in their execute cycle (the LSU writes the STQ
  // and returns the ROB busy clear on io.lsu.clr_bsy(memWidth + 1 + k))
  for (k <- 0 until numStdPorts) {
    io.lsu.int_stdata(k) := exe_units.std_units(k).io.std_out
  }
  // TimingStdWake (timing): the store-data valid from flops. The unit's own kill, IsKilledByBranch(brupdate, req uop),
  // reads the registered b1 mispredict mask (2 ns clock-to-Q at its fanout) against the uop's br_mask; register read
  // already holds that kill as exe_b1kill (TimingB1Kill: rrd's br_mask against next cycle's b1 mispredicts, a register;
  // a branch resolves in one b1 only, so the bits register read clears are never mispredicted next cycle). Same valid.
  // The LSU's own IsKilledByBranch(brupdate, sd.bits.uop) on the updated mask is dead logic (GetNewUopAndBrMask
  // cleared every resolved bit, the mispredicted ones included); see the lsu.scala TimingStdWake terms.
  if (enableTimingStdWake) {
    require(enableB1KillReg, "TimingStdWake reads register read's exe_b1kill (WithBoomTimingB1Kill)")
    var rrd_idx = 0
    var k = 0
    for (w <- 0 until exe_units.length) {
      if (exe_units(w).readsIrf) {
        if (exe_units(w).hasStd) {
          val rq = iregister_read.io.exe_reqs(rrd_idx)
          io.lsu.int_stdata(k).valid := rq.valid && !iregister_read.io.exe_b1kill(rrd_idx) && !RegNext(rob.io.flush.valid)
          assert(io.lsu.int_stdata(k).valid === exe_units.std_units(k).io.std_out.valid,
            "[core] TimingStdWake: the store-data valid differs from the store-data unit's")
          k += 1
        }
        rrd_idx += 1
      }
    }
    require(k == numStdPorts)
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Writeback Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  var w_cnt = 1
  iregfile.io.write_ports(0) := WritePort(ll_wbarb.io.out, ipregSz, xLen, RT_FIX)
  ll_wbarb.io.in(0) <> mem_resps(0)
  assert (ll_wbarb.io.in(0).ready) // never backpressure the memory unit.
  for (i <- 1 until memWidth) {
    iregfile.io.write_ports(w_cnt) := WritePort(mem_resps(i), ipregSz, xLen, RT_FIX)
    w_cnt += 1
  }

  for (i <- 0 until exe_units.length) {
    if (exe_units(i).writesIrf) {
      val wbresp = exe_units(i).io.iresp
      val wbpdst = wbresp.bits.uop.pdst
      val wbdata = wbresp.bits.data

      def wbIsValid(rtype: UInt) =
        wbresp.valid && wbresp.bits.uop.rf_wen && wbresp.bits.uop.dst_rtype === rtype
      val wbReadsCSR = wbresp.bits.uop.ctrl.csr_cmd =/= freechips.rocketchip.rocket.CSR.N

      iregfile.io.write_ports(w_cnt).valid     := wbIsValid(RT_FIX)
      iregfile.io.write_ports(w_cnt).bits.addr := wbpdst
      wbresp.ready := true.B
      if (exe_units(i).hasCSR) {
        iregfile.io.write_ports(w_cnt).bits.data := Mux(wbReadsCSR, csr.io.rw.rdata, wbdata)
      } else {
        iregfile.io.write_ports(w_cnt).bits.data := wbdata
      }

      assert (!wbIsValid(RT_FLT), "[fppipeline] An FP writeback is being attempted to the Int Regfile.")

      assert (!(wbresp.valid &&
        !wbresp.bits.uop.rf_wen &&
        wbresp.bits.uop.dst_rtype === RT_FIX),
        "[fppipeline] An Int writeback is being attempted with rf_wen disabled.")

      assert (!(wbresp.valid &&
        wbresp.bits.uop.rf_wen &&
        wbresp.bits.uop.dst_rtype =/= RT_FIX),
        "[fppipeline] writeback being attempted to Int RF with dst != Int type exe_units("+i+").iresp")
      w_cnt += 1
    }
  }
  require(w_cnt == iregfile.io.write_ports.length)

  if (enableSFBOpt) {
    // SfbPort3: the predicate-RF write port takes the setter's result from sfb_unit
    pregfile.io.write_ports(0).valid     := sfb_unit.io.iresp.valid && sfb_unit.io.iresp.bits.uop.is_sfb_br
    pregfile.io.write_ports(0).bits.addr := sfb_unit.io.iresp.bits.uop.pdst
    pregfile.io.write_ports(0).bits.data := sfb_unit.io.iresp.bits.data
  }

  if (usingFPU) {
    // Connect IFPU
    fp_pipeline.io.from_int  <> exe_units.ifpu_unit.io.ll_fresp
    // Connect FPIU
    ll_wbarb.io.in(1)        <> fp_pipeline.io.to_int
    // Connect FLDs
    fp_pipeline.io.ll_wports <> exe_units.memory_units.map(_.io.ll_fresp).toSeq
  }
  if (usingRoCC) {
    require(usingFPU)
    ll_wbarb.io.in(2)       <> exe_units.rocc_unit.io.ll_iresp
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Commit Stage ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // Writeback
  // ---------
  // First connect the ll_wport
  val ll_uop = ll_wbarb.io.out.bits.uop
  rob.io.wb_resps(0).valid  := ll_wbarb.io.out.valid && !(ll_uop.uses_stq && !ll_uop.is_amo)
  rob.io.wb_resps(0).bits   <> ll_wbarb.io.out.bits
  rob.io.debug_wb_valids(0) := ll_wbarb.io.out.valid && ll_uop.dst_rtype =/= RT_X
  rob.io.debug_wb_wdata(0)  := ll_wbarb.io.out.bits.data
  var cnt = 1
  for (i <- 1 until memWidth) {
    val mem_uop = mem_resps(i).bits.uop
    rob.io.wb_resps(cnt).valid := mem_resps(i).valid && !(mem_uop.uses_stq && !mem_uop.is_amo)
    rob.io.wb_resps(cnt).bits  := mem_resps(i).bits
    rob.io.debug_wb_valids(cnt) := mem_resps(i).valid && mem_uop.dst_rtype =/= RT_X
    rob.io.debug_wb_wdata(cnt)  := mem_resps(i).bits.data
    cnt += 1
  }
  var f_cnt = 0 // rob fflags port index
  for (eu <- exe_units) {
    if (eu.writesIrf)
    {
      val resp   = eu.io.iresp
      val wb_uop = resp.bits.uop
      val data   = resp.bits.data

      rob.io.wb_resps(cnt).valid := resp.valid && !(wb_uop.uses_stq && !wb_uop.is_amo)
      rob.io.wb_resps(cnt).bits  <> resp.bits
      rob.io.debug_wb_valids(cnt) := resp.valid && wb_uop.rf_wen && wb_uop.dst_rtype === RT_FIX
      if (eu.hasFFlags) {
        rob.io.fflags(f_cnt) <> resp.bits.fflags
        f_cnt += 1
      }
      if (eu.hasCSR) {
        rob.io.debug_wb_wdata(cnt) := Mux(wb_uop.ctrl.csr_cmd =/= freechips.rocketchip.rocket.CSR.N,
          csr.io.rw.rdata,
          data)
      } else {
        rob.io.debug_wb_wdata(cnt) := data
      }
      cnt += 1
    }
  }

  require(cnt == numIrfWritePorts)
  if (usingFPU) {
    for ((wdata, wakeup) <- fp_pipeline.io.debug_wb_wdata zip fp_pipeline.io.wakeups) {
      rob.io.wb_resps(cnt) <> wakeup
      rob.io.fflags(f_cnt) <> wakeup.bits.fflags
      rob.io.debug_wb_valids(cnt) := wakeup.valid
      rob.io.debug_wb_wdata(cnt) := wdata
      cnt += 1
      f_cnt += 1

      assert (!(wakeup.valid && wakeup.bits.uop.dst_rtype =/= RT_FLT),
        "[core] FP wakeup does not write back to a FP register.")

      assert (!(wakeup.valid && !wakeup.bits.uop.fp_val),
        "[core] FP wakeup does not involve an FP instruction.")
    }
  }

  require (cnt == rob.numWakeupPorts)
  require (f_cnt == rob.numFpuPorts)

  // branch resolution
  rob.io.brupdate <> brupdate

  exe_units.map(u => u.io.status := csr.io.status)
  if (usingFPU)
    fp_pipeline.io.status := csr.io.status

  // Connect breakpoint info to memaddrcalcunit
  for (i <- 0 until memWidth) {
    mem_units(i).io.status   := csr.io.status
    mem_units(i).io.bp       := csr.io.bp
    mem_units(i).io.mcontext := csr.io.mcontext
    mem_units(i).io.scontext := csr.io.scontext
  }

  // LSU <> ROB
  rob.io.lsu_clr_bsy    := io.lsu.clr_bsy
  rob.io.lsu_clr_unsafe := io.lsu.clr_unsafe
  rob.io.lxcpt          <> io.lsu.lxcpt

  assert (!(csr.io.singleStep), "[core] single-step is unsupported.")


  //-------------------------------------------------------------
  // **** Flush Pipeline ****
  //-------------------------------------------------------------
  // flush on exceptions, miniexeptions, and after some special instructions

  if (usingFPU) {
    fp_pipeline.io.flush_pipeline := RegNext(rob.io.flush.valid)
  }

  for (w <- 0 until exe_units.length) {
    exe_units(w).io.req.bits.kill := RegNext(rob.io.flush.valid)
  }

  assert (!(rob.io.com_xcpt.valid && !rob.io.flush.valid),
    "[core] exception occurred, but pipeline flush signal not set!")

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Outputs to the External World ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // detect pipeline freezes and throw error
  val idle_cycles = freechips.rocketchip.util.WideCounter(32)
  when (rob.io.commit.valids.asUInt.orR ||
        csr.io.csr_stall ||
        io.rocc.busy ||
        reset.asBool) {
    idle_cycles := 0.U
  }
  assert (!(idle_cycles.value(13)), "Pipeline has hung.")

  if (usingFPU) {
    fp_pipeline.io.debug_tsc_reg := debug_tsc_reg
    // trace_en is wired later in the PIPELINE_TRACE block (after periodic logic computes it)
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // **** Handle Cycle-by-Cycle Printouts ****
  //-------------------------------------------------------------
  //-------------------------------------------------------------


  if (COMMIT_LOG_PRINTF) {
    var new_commit_cnt = 0.U

    for (w <- 0 until coreWidth) {
      val priv = RegNext(csr.io.status.prv) // erets change the privilege. Get the old one

      // To allow for diffs against spike :/
      def printf_inst(uop: MicroOp) = {
        when (uop.is_rvc) {
          printf("(0x%x)", uop.debug_inst(15,0))
          if (COMMIT_LOG_HUMAN_READABLE) {
            printf(" DASM(%x)", uop.debug_inst(15,0))
          }
        } .otherwise {
          printf("(0x%x)", uop.debug_inst)
          if (COMMIT_LOG_HUMAN_READABLE) {
            printf(" DASM(%x)", uop.debug_inst)
          }
        }
      }

      when (rob.io.commit.arch_valids(w)) {
        if (COMMIT_LOG_HUMAN_READABLE) {
          printf("C%d: ", debug_tsc_reg)
        }
        printf("%d 0x%x ",
          priv,
          Sext(rob.io.commit.uops(w).debug_pc(vaddrBits-1,0), xLen))
        printf_inst(rob.io.commit.uops(w))
        when (rob.io.commit.uops(w).dst_rtype === RT_FIX && rob.io.commit.uops(w).ldst =/= 0.U) {
          printf(" x%d 0x%x\n",
            rob.io.commit.uops(w).ldst,
            rob.io.commit.debug_wdata(w))
        } .elsewhen (rob.io.commit.uops(w).dst_rtype === RT_FLT) {
          printf(" f%d 0x%x\n",
            rob.io.commit.uops(w).ldst,
            rob.io.commit.debug_wdata(w))
        } .otherwise {
          printf("\n")
        }
      }
    }
  } else if (BRANCH_PRINTF) {
    val debug_ghist = RegInit(0.U(globalHistoryLength.W))
    when (rob.io.flush.valid && FlushTypes.useCsrEvec(rob.io.flush.bits.flush_typ)) {
      debug_ghist := 0.U
    }

    var new_ghist = debug_ghist

    for (w <- 0 until coreWidth) {
      when (rob.io.commit.arch_valids(w) &&
        (rob.io.commit.uops(w).is_br || rob.io.commit.uops(w).is_jal || rob.io.commit.uops(w).is_jalr)) {
        // for (i <- 0 until globalHistoryLength) {
        //   printf("%x", new_ghist(globalHistoryLength-i-1))
        // }
        // printf("\n")
        printf("%x %x %x %x %x %x\n",
          rob.io.commit.uops(w).debug_fsrc, rob.io.commit.uops(w).taken,
          rob.io.commit.uops(w).is_br, rob.io.commit.uops(w).is_jal,
          rob.io.commit.uops(w).is_jalr, Sext(rob.io.commit.uops(w).debug_pc(vaddrBits-1,0), xLen))

      }
      new_ghist = Mux(rob.io.commit.arch_valids(w) && rob.io.commit.uops(w).is_br,
        Mux(rob.io.commit.uops(w).taken, new_ghist << 1 | 1.U(1.W), new_ghist << 1),
        new_ghist)
    }
    debug_ghist := new_ghist
  }

  //-------------------------------------------------------------
  // **** Full Pipeline Trace ****
  //-------------------------------------------------------------
  // One line per stage per instruction, prefixed with "PT" and a sequence
  // number.  Post-process with `grep ^PT | sort -k2,2n -s` to group by
  // instruction.  Gated by enablePipelineTrace; zero overhead when off.

  if (PIPELINE_TRACE) {
    val tsc = debug_tsc_reg
    val ctrl = io.pipeline_trace_ctrl.get
    val started = debug_irt_reg >= ctrl.start_instret

    // Periodic mode: count retired instructions, trace for intervalLength
    // at the start of each intervalPeriod, with the first period beginning at start_instret.
    val retire_counter = RegInit(0.U(64.W))
    val num_retiring = PopCount(rob.io.commit.arch_valids.asUInt)
    retire_counter := Mux(!started || (retire_counter +& num_retiring >= ctrl.interval_period && ctrl.interval_period =/= 0.U),
                          0.U,
                          retire_counter + num_retiring)
    val periodic_active = !ctrl.periodic_en || (retire_counter < ctrl.interval_length)

    val trace_en = ctrl.trace_enable && started && periodic_active

    // Wire trace_en to FP pipeline (it has its own FP-stage trace printfs)
    if (usingFPU) {
      fp_pipeline.io.trace_en.get := trace_en
    }

    // FETCH — instructions entering decode from fetch buffer
    for (w <- 0 until coreWidth) {
      when (trace_en && io.ifu.fetchpacket.fire && io.ifu.fetchpacket.bits.uops(w).valid) {
        val u = io.ifu.fetchpacket.bits.uops(w).bits
        SynthesizePrintf(printf("PT %d %d fet 0x%x 0x%x ftq=%d\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst, u.ftq_idx))
      }
    }

    // DECODE — instruction fires past decode
    for (w <- 0 until coreWidth) {
      when (trace_en && dec_fire(w)) {
        val u = dec_uops(w)
        SynthesizePrintf(printf("PT %d %d dec 0x%x DASM(0x%x)\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst))
      }
    }

    // DISPATCH — leaves rename/dispatch, enters ROB + issue queue
    for (w <- 0 until coreWidth) {
      when (trace_en && dis_fire(w)) {
        val u = dis_uops(w)
        SynthesizePrintf(printf("PT %d %d dis 0x%x 0x%x rob=%d iq=%d ldq=%d stq=%d pdst=%d prs1=%d prs2=%d stale=%d\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst,
          u.rob_idx, u.iq_type, u.ldq_idx, u.stq_idx,
          u.pdst, u.prs1, u.prs2, u.stale_pdst))
      }
    }

    // ISSUE — selected from issue queue
    for (w <- 0 until exe_units.numIrfReaders) {
      when (trace_en && iss_valids(w)) {
        val u = iss_uops(w)
        SynthesizePrintf(printf("PT %d %d iss 0x%x 0x%x fu=%d\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst, u.fu_code))
      }
    }

    // REGISTER READ — operands read, going to execute
    for (w <- 0 until exe_units.numIrfReaders) {
      when (trace_en && iregister_read.io.exe_reqs(w).valid) {
        val u = iregister_read.io.exe_reqs(w).bits.uop
        SynthesizePrintf(printf("PT %d %d rrd 0x%x 0x%x\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst))
      }
    }

    // EXECUTE / WRITEBACK — functional unit produces a result
    for (i <- 0 until exe_units.length) {
      if (exe_units(i).writesIrf) {
        when (trace_en && exe_units(i).io.iresp.valid) {
          val u = exe_units(i).io.iresp.bits.uop
          SynthesizePrintf(printf("PT %d %d exe 0x%x 0x%x pdst=%d data=0x%x\n",
            u.debug_seqno, tsc, u.debug_pc, u.debug_inst,
            u.pdst, exe_units(i).io.iresp.bits.data))
        }
      }
    }

    // MEMORY — load data returns from the memory system
    for (i <- 0 until memWidth) {
      when (trace_en && mem_resps(i).valid) {
        val u = mem_resps(i).bits.uop
        SynthesizePrintf(printf("PT %d %d mem 0x%x 0x%x pdst=%d data=0x%x\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst,
          u.pdst, mem_resps(i).bits.data))
      }
    }

    // COMMIT — ROB retires instruction
    for (w <- 0 until coreWidth) {
      when (trace_en && rob.io.commit.arch_valids(w)) {
        val u = rob.io.commit.uops(w)
        SynthesizePrintf(printf("PT %d %d com 0x%x DASM(0x%x) rd=%d data=0x%x\n",
          u.debug_seqno, tsc, u.debug_pc, u.debug_inst,
          u.ldst, rob.io.commit.debug_wdata(w)))
      }
    }

    // MISPREDICT — branch resolution detects wrong path
    when (trace_en && brupdate.b2.mispredict) {
      val u = brupdate.b2.uop
      SynthesizePrintf(printf("PT %d %d mis 0x%x 0x%x tgt=0x%x\n",
        u.debug_seqno, tsc, u.debug_pc, u.debug_inst,
        brupdate.b2.jalr_target))
    }

    // FLUSH — full pipeline flush (exception, etc.)
    when (trace_en && RegNext(rob.io.flush.valid)) {
      SynthesizePrintf(printf("PT 0 %d flush\n", tsc))
    }
  }

  // TODO: Does anyone want this debugging functionality?
  val coreMonitorBundle = Wire(new CoreMonitorBundle(xLen, fLen))
  coreMonitorBundle := DontCare
  coreMonitorBundle.clock  := clock
  coreMonitorBundle.reset  := reset


  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Page Table Walker

  io.ptw.ptbr       := csr.io.ptbr
  io.ptw.status     := csr.io.status
  io.ptw.pmp        := csr.io.pmp
  io.ptw.sfence     := io.ifu.sfence

  //-------------------------------------------------------------
  //-------------------------------------------------------------

  io.rocc := DontCare
  io.rocc.exception := csr.io.exception && csr.io.status.xs.orR
  io.rocc.csrs <> csr.io.roccCSRs
  if (usingRoCC) {
    exe_units.rocc_unit.io.rocc.rocc         <> io.rocc
    exe_units.rocc_unit.io.rocc.dis_uops     := dis_uops
    exe_units.rocc_unit.io.rocc.rob_head_idx := rob.io.rob_head_idx
    exe_units.rocc_unit.io.rocc.rob_pnr_idx  := rob.io.rob_pnr_idx
    exe_units.rocc_unit.io.com_exception     := rob.io.flush.valid
    exe_units.rocc_unit.io.status            := csr.io.status

    for (w <- 0 until coreWidth) {
      exe_units.rocc_unit.io.rocc.dis_rocc_vals(w) := (
        dis_fire(w) &&
        dis_uops(w).uopc === uopROCC &&
        !dis_uops(w).exception
      )
    }
  }

  io.trace := DontCare
  io.trace.time := csr.io.time
  io.trace.insns map (t => t.valid := false.B)
  io.trace.custom.get.asInstanceOf[BoomTraceBundle].rob_empty := rob.io.empty

  if (trace) {
    for (w <- 0 until coreWidth) {
      // Delay the trace so we have a cycle to pull PCs out of the FTQ
      io.trace.insns(w).valid      := RegNext(rob.io.commit.arch_valids(w))

      // Recalculate the PC
      io.ifu.debug_ftq_idx(w) := rob.io.commit.uops(w).ftq_idx
      val iaddr = (AlignPCToBoundary(io.ifu.debug_fetch_pc(w), icBlockBytes)
                   + RegNext(rob.io.commit.uops(w).pc_lob)
                   - Mux(RegNext(rob.io.commit.uops(w).edge_inst), 2.U, 0.U))(vaddrBits-1,0)
      io.trace.insns(w).iaddr      := Sext(iaddr, xLen)

      def getInst(uop: MicroOp, inst: UInt): UInt = {
        Mux(uop.is_rvc, Cat(0.U(16.W), inst(15,0)), inst)
      }

      def getWdata(uop: MicroOp, wdata: UInt): UInt = {
        Mux((uop.dst_rtype === RT_FIX && uop.ldst =/= 0.U) || (uop.dst_rtype === RT_FLT), wdata, 0.U(xLen.W))
      }

      // use debug_insts instead of uop.debug_inst to use the rob's debug_inst_mem
      // note: rob.debug_insts comes 1 cycle later
      io.trace.insns(w).insn       := getInst(RegNext(rob.io.commit.uops(w)), rob.io.commit.debug_insts(w))
      io.trace.insns(w).wdata.map { _ := RegNext(getWdata(rob.io.commit.uops(w), rob.io.commit.debug_wdata(w))) }

      // Comment out this assert because it blows up FPGA synth-asserts
      // This tests correctedness of the debug_inst mem
      // when (RegNext(rob.io.commit.valids(w))) {
      //   assert(rob.io.commit.debug_insts(w) === RegNext(rob.io.commit.uops(w).debug_inst))
      // }
      // This tests correctedness of recovering pcs through ftq debug ports
      // when (RegNext(rob.io.commit.valids(w))) {
      //   assert(Sext(io.trace.insns(w).iaddr, xLen) ===
      //     RegNext(Sext(rob.io.commit.uops(w).debug_pc(vaddrBits-1,0), xLen)))
      // }

      // These csr signals do not exactly match up with the ROB commit signals.
      io.trace.insns(w).priv       := RegNext(Cat(RegNext(csr.io.status.debug), csr.io.status.prv))
      // Can determine if it is an interrupt or not based on the MSB of the cause
      io.trace.insns(w).exception  := RegNext(rob.io.com_xcpt.valid && !rob.io.com_xcpt.bits.cause(xLen - 1)) && (w == 0).B
      io.trace.insns(w).interrupt  := RegNext(rob.io.com_xcpt.valid && rob.io.com_xcpt.bits.cause(xLen - 1)) && (w == 0).B
      io.trace.insns(w).cause      := RegNext(rob.io.com_xcpt.bits.cause)
      io.trace.insns(w).tval       := RegNext(csr.io.tval)
    }
    dontTouch(io.trace)
  } else {
    io.ifu.debug_ftq_idx := DontCare
  }
}
