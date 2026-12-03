//******************************************************************************
// Copyright (c) 2015 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// RISCV Processor Issue Logic
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.util.{Str}

import boom.v5.common._
import boom.v5.exu.FUConstants._
import boom.v5.util.{BoolToChar}

/**
 * Class used for configurations
 *
 * @param issueWidth amount of things that can be issued
 * @param numEntries size of issue queue
 * @param iqType type of issue queue
 */
case class IssueParams(
  dispatchWidth: Int = 1,
  issueWidth: Int = 1,
  numEntries: Int = 8,
  iqType: BigInt
)

/**
 * Constants for knowing about the status of a MicroOp
 */
trait IssueUnitConstants
{
  // invalid  : slot holds no valid uop.
  // s_valid_1: slot holds a valid uop.
  // s_valid_2: slot holds a store-like uop that may be broken into two micro-ops.
  val s_invalid :: s_valid_1 :: s_valid_2 :: Nil = Enum(3)
}

/**
 * What physical register is broadcasting its wakeup?
 * Is the physical register poisoned (aka, was it woken up by a speculative issue)?
 *
 * @param pregSz size of physical destination register
 */
class IqWakeup(val pregSz: Int, val specSrcSz: Int = 1) extends Bundle
{
  val pdst = UInt(width=pregSz.W)
  val poisoned = Bool()
  // SpecHitWake: the mem pipes a speculatively issued producer speculated on (its fast wakeup is "now"-poisoned by
  // them); 0 for every other wakeup
  val spec_src = UInt(specSrcSz.W)
}

/**
 * IO bundle to interact with the issue unit
 *
 * @param issueWidth amount of operations that can be issued at once
 * @param numWakeupPorts number of wakeup ports for issue unit
 */
class IssueUnitIO(
  val issueWidth: Int,
  val numWakeupPorts: Int,
  val dispatchWidth: Int,
  val numSpecConfirm: Int = 0)
  (implicit p: Parameters) extends BoomBundle
{
  val dis_uops         = Vec(dispatchWidth, Flipped(Decoupled(new MicroOp)))

  val iss_valids       = Output(Vec(issueWidth, Bool()))
  val iss_uops         = Output(Vec(issueWidth, new MicroOp()))
  val wakeup_ports     = Flipped(Vec(numWakeupPorts, Valid(new IqWakeup(maxPregSz, memWidth))))

  // SpecHitWake: the LSU's s1 load announces and registered per-pipe cancel (to every slot), and the pdsts of the
  // speculative bypassable uops that survived register read this cycle (spec_confirm, matched against the dispatching
  // uops, which read the rename busy table before the confirm reaches it). The FP IQ ties them off.
  val spec_hit_wakeup  = Flipped(Vec(memWidth, Valid(UInt(width=maxPregSz.W))))
  val spec_hit_miss    = Input(UInt(memWidth.W))
  val spec_confirm     = Flipped(Vec(numSpecConfirm max 1, Valid(UInt(width=maxPregSz.W))))
  val pred_wakeup_port = Flipped(Valid(UInt(log2Ceil(ftqSz).W)))

  val spec_ld_wakeup   = Flipped(Vec(memWidth, Valid(UInt(width=maxPregSz.W))))

  // FastIssue: dispatch-cycle issue (DC) grants and their dispatch slots, and the drain-aware load port order
  val dis_issued        = Output(Vec(dispatchWidth, Bool()))     // dispatch slot w issued in its dispatch cycle
  // TimingFastWake: per port, the fast-wakeup valid of the uop it issues (iss_valids && bypassable && dst_rtype ===
  // RT_FIX && ldst_val && !(ld_miss && poisoned)), formed beside the grants (IssueUnitCollapsing); false elsewhere
  val iss_fast_wake     = Output(Vec(issueWidth, Bool()))
  val iss_dis_oh        = Output(Vec(issueWidth, UInt(dispatchWidth.W))) // one-hot dispatch slot a port issues (0: queued uop)
  val load_port_hint    = Input(Bool())                          // offer loads the ports from the highest down
  val ldq_no_jump       = Input(UInt(numLdqEntries.W))           // SafeLoadPick: the LSU's per-LDQ-entry no_jump bits
  // TimingDispatchKill: dis_uops(w).valid without the E-cycle redirect term (dis_early_valids(w) && !dis_late_kill ==
  // dis_uops(w).valid), for the DC candidates only; the late term then kills their grants at the end
  val dis_early_valids  = Input(Vec(dispatchWidth, Bool()))
  val dis_late_kill     = Input(Bool())
  // TimingDispatchCand: each dispatch lane's dis_fire; dis_early_valids(w) then carries the lane's pre-hazard candidate
  // valid (dis_early_valids(w) && dis_fire_late(w) == dis_uops(w).valid), for the whole dispatch logic of the int / mem IQs
  val dis_fire_late     = Input(Vec(dispatchWidth, Bool()))

  // tell the issue unit what each execution pipeline has in terms of functional units
  val fu_types         = Input(Vec(issueWidth, Bits(width=FUC_SZ.W)))

  val brupdate         = Input(new BrUpdateInfo())
  val flush_pipeline   = Input(Bool())
  val ld_miss          = Input(Bool())

  val event_empty      = Output(Bool()) // used by HPM events; is the issue unit empty?

  val tsc_reg          = Input(UInt(width=xLen.W))

  // Data dependency perf counters
  val perf_dep = Output(new Bundle {
    val not_ready_slots        = UInt(16.W) // PopCount(valid && !request)
    val dep_stall              = Bool()     // has valid entries but none requesting
    val iq_dispatched_ready    = UInt(16.W) // ops dispatched with all operands ready
    val iq_dispatched_not_ready = UInt(16.W) // ops dispatched with >= 1 operand not ready
    val issued_with_poison     = UInt(16.W) // grants where uop has poisoned operand
    val squash_grants          = UInt(16.W) // grants squashed by ld_miss + poison
  })
}

/**
 * Abstract top level issue unit
 *
 * @param numIssueSlots depth of issue queue
 * @param issueWidth amoutn of operations that can be issued at once
 * @param numWakeupPorts number of wakeup ports for issue unit
 * @param iqType type of issue queue (mem, int, fp)
 */
abstract class IssueUnit(
  val numIssueSlots: Int,
  val issueWidth: Int,
  val numWakeupPorts: Int,
  val iqType: BigInt,
  val dispatchWidth: Int,
  val numSpecConfirm: Int = 0)
  (implicit p: Parameters)
  extends BoomModule
  with IssueUnitConstants
{
  val io = IO(new IssueUnitIO(issueWidth, numWakeupPorts, dispatchWidth, numSpecConfirm))

  // SpecHitWake: speculative load-hit issue in the int / mem IQs
  val shwIQ = enableSpecHitWake && (iqType == IQT_MEM.litValue || iqType == IQT_INT.litValue)

  //-------------------------------------------------------------
  // Set up the dispatch uops
  // special case "storing" 2 uops within one issue slot.

  val dis_uops = Array.fill(dispatchWidth) {Wire(new MicroOp())}
  for (w <- 0 until dispatchWidth) {
    dis_uops(w) := io.dis_uops(w).bits
    dis_uops(w).iw_p1_poisoned := false.B
    dis_uops(w).iw_p2_poisoned := false.B
    dis_uops(w).iw_p1_nxt      := 0.U // SpecHitWake
    dis_uops(w).iw_p2_nxt      := 0.U
    dis_uops(w).iw_p1_now      := 0.U
    dis_uops(w).iw_p2_now      := 0.U
    dis_uops(w).iw_spec_src    := 0.U
    dis_uops(w).iw_state := s_valid_1

    if (iqType == IQT_MEM.litValue || iqType == IQT_INT.litValue) {
      // For StoreAddrGen for Int, or AMOAddrGen, we go to addr gen state
      when ((io.dis_uops(w).bits.uopc === uopSTA && io.dis_uops(w).bits.lrs2_rtype === RT_FIX) ||
             io.dis_uops(w).bits.uopc === uopAMO_AG) {
        dis_uops(w).iw_state := s_valid_2
        // For store addr gen for FP, rs2 is the FP register, and we don't wait for that here
      } .elsewhen (io.dis_uops(w).bits.uopc === uopSTA && io.dis_uops(w).bits.lrs2_rtype =/= RT_FIX) {
        dis_uops(w).lrs2_rtype := RT_X
        dis_uops(w).prs2_busy  := false.B
      }
      dis_uops(w).prs3_busy := false.B
    } else if (iqType == IQT_FP.litValue) {
      // FP "StoreAddrGen" is really storeDataGen, and rs1 is the integer address register
      when (io.dis_uops(w).bits.uopc === uopSTA) {
        dis_uops(w).lrs1_rtype := RT_X
        dis_uops(w).prs1_busy  := false.B
      }
    }

    if (iqType != IQT_INT.litValue) {
      assert(!(io.dis_uops(w).bits.ppred_busy && io.dis_uops(w).valid))
      dis_uops(w).ppred_busy := false.B
    }
  }

  // SpecHitWake: the copy the queue path writes into the slots. An integer source whose producer's register-read
  // survival (spec_confirm) lands this cycle is ready: these uops read the rename busy table before that confirm, and
  // missed the producer's (speculative, busy-table-free) fast wakeup last cycle. FastIssue's dispatch-cycle candidates
  // keep dis_uops (the registered busy table alone), so dispatch-cycle issue never depends on a speculative producer.
  val dis_uops_slot = Array.fill(dispatchWidth) {Wire(new MicroOp())}
  for (w <- 0 until dispatchWidth) {
    dis_uops_slot(w) := dis_uops(w)
    if (shwIQ && numSpecConfirm > 0) {
      val cf1 = io.spec_confirm.map(c => c.valid && c.bits === dis_uops(w).prs1).reduce(_||_)
      val cf2 = io.spec_confirm.map(c => c.valid && c.bits === dis_uops(w).prs2).reduce(_||_)
      when (cf1 && dis_uops(w).lrs1_rtype === RT_FIX) { dis_uops_slot(w).prs1_busy := false.B }
      when (cf2 && dis_uops(w).lrs2_rtype === RT_FIX) { dis_uops_slot(w).prs2_busy := false.B }
    }
  }

  //-------------------------------------------------------------
  // Issue Table

  // TimingSlotP3: the int / mem IQs clear prs3_busy at dispatch (above), so their slots carry no p3 state
  val slotNoP3 = enableTimingSlotP3 && (iqType == IQT_MEM.litValue || iqType == IQT_INT.litValue)
  val slots = for (i <- 0 until numIssueSlots) yield {
    val slot = Module(new IssueSlot(numWakeupPorts, shwIQ, slotNoP3)); slot }
  val issue_slots = VecInit(slots.map(_.io))

  for (i <- 0 until numIssueSlots) {
    issue_slots(i).wakeup_ports     := io.wakeup_ports
    issue_slots(i).pred_wakeup_port := io.pred_wakeup_port
    issue_slots(i).spec_ld_wakeup   := io.spec_ld_wakeup
    issue_slots(i).spec_hit_wakeup  := io.spec_hit_wakeup // SpecHitWake
    issue_slots(i).spec_hit_miss    := io.spec_hit_miss
    issue_slots(i).ldspec_miss      := io.ld_miss
    issue_slots(i).brupdate         := io.brupdate
    issue_slots(i).kill             := io.flush_pipeline
  }

  io.event_empty := !(issue_slots.map(s => s.valid).reduce(_|_))

  // FastIssue: no dispatch-cycle issue unless the subclass grants it (IssueUnitCollapsing, int / mem IQs)
  io.dis_issued.foreach(_ := false.B)
  io.iss_dis_oh.foreach(_ := 0.U)
  io.iss_fast_wake.foreach(_ := false.B) // TimingFastWake (IssueUnitCollapsing)

  val count = PopCount(slots.map(_.io.valid))
  dontTouch(count)

  //-------------------------------------------------------------

  assert (PopCount(issue_slots.map(s => s.grant)) <= issueWidth.U, "[issue] window giving out too many grants.")


  //-------------------------------------------------------------


  //-------------------------------------------------------------
  // Data dependency perf counters
  // NOTE: These are scheduler-readiness diagnostics. A slot's `request` signal
  // depends on p1/p2/p3/ppred and !kill (see issue-slot.scala), so
  // `valid && !request` includes predicate-not-ready cases, not only
  // register data dependencies. This is intentional — the counters
  // capture total IQ readiness stalls from all operand/predicate sources.

  // Slots that are valid but not ready to issue (blocked on operands or predicates)
  val perf_valid_not_ready = VecInit((0 until numIssueSlots).map(i =>
    issue_slots(i).valid && !issue_slots(i).request))
  io.perf_dep.not_ready_slots := PopCount(perf_valid_not_ready)

  // Dep stall: at least one valid entry exists, but none are requesting
  val has_valid = issue_slots.map(_.valid).reduce(_||_)
  val has_request = issue_slots.map(_.request).reduce(_||_)
  io.perf_dep.dep_stall := has_valid && !has_request

  // Operand readiness at dispatch: count ops dispatched with all/some operands ready
  val disp_ready = (0 until dispatchWidth).map { w =>
    io.dis_uops(w).fire && !dis_uops(w).prs1_busy && !dis_uops(w).prs2_busy && !dis_uops(w).prs3_busy
  }
  val disp_not_ready = (0 until dispatchWidth).map { w =>
    io.dis_uops(w).fire && (dis_uops(w).prs1_busy || dis_uops(w).prs2_busy || dis_uops(w).prs3_busy)
  }
  io.perf_dep.iq_dispatched_ready := PopCount(disp_ready)
  io.perf_dep.iq_dispatched_not_ready := PopCount(disp_not_ready)

  // Issued with poison: slots granted where the uop has a poisoned operand
  val perf_issued_poison = VecInit((0 until numIssueSlots).map(i =>
    issue_slots(i).grant && (issue_slots(i).uop.iw_p1_poisoned || issue_slots(i).uop.iw_p2_poisoned)))
  io.perf_dep.issued_with_poison := PopCount(perf_issued_poison)

  // Squashed grants: grants that will be squashed because ld_miss arrived and operand was poisoned
  val perf_squash = VecInit((0 until numIssueSlots).map(i =>
    issue_slots(i).grant && io.ld_miss &&
    (issue_slots(i).uop.iw_p1_poisoned || issue_slots(i).uop.iw_p2_poisoned)))
  io.perf_dep.squash_grants := PopCount(perf_squash)

  //-------------------------------------------------------------

  def getType: String =
    if (iqType == IQT_INT.litValue) "int"
    else if (iqType == IQT_MEM.litValue) "mem"
    else if (iqType == IQT_FP.litValue) " fp"
    else "unknown"
}
