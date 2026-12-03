//******************************************************************************
// Copyright (c) 2015 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// RISCV Processor Issue Slot Logic
//--------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// Note: stores (and AMOs) are "broken down" into 2 uops, but stored within a single issue-slot.
// TODO XXX make a separate issueSlot for MemoryIssueSlots, and only they break apart stores.
// TODO Disable ldspec for FP queue.

package boom.v5.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v5.common._
import boom.v5.util._
import FUConstants._

/**
 * IO bundle to interact with Issue slot
 *
 * @param numWakeupPorts number of wakeup ports for the slot
 */
class IssueSlotIO(val numWakeupPorts: Int)(implicit p: Parameters) extends BoomBundle
{
  val valid         = Output(Bool())
  val will_be_valid = Output(Bool()) // TODO code review, do we need this signal so explicitely?
  // TimingIqCredit: the will_be_valid terms the issue unit counts on its own (will_be_valid == valid && !confirm &&
  // !(grant && vacate_ok)): a grant vacates the slot iff vacate_ok; confirm vacates a held speculative grant
  val vacate_ok     = Output(Bool())
  val confirm       = Output(Bool())
  val request       = Output(Bool())
  val request_hp    = Output(Bool())
  val grant         = Input(Bool())

  val brupdate        = Input(new BrUpdateInfo())
  val kill          = Input(Bool()) // pipeline flush
  val clear         = Input(Bool()) // entry being moved elsewhere (not mutually exclusive with grant)
  val ldspec_miss   = Input(Bool()) // Previous cycle's speculative load wakeup was mispredicted.

  val wakeup_ports  = Flipped(Vec(numWakeupPorts, Valid(new IqWakeup(maxPregSz, memWidth))))
  val pred_wakeup_port = Flipped(Valid(UInt(log2Ceil(ftqSz).W)))
  val spec_ld_wakeup = Flipped(Vec(memWidth, Valid(UInt(width=maxPregSz.W))))
  // SpecHitWake: the LSU's s1 load announces and the registered per-pipe cancel (int / mem IQs; the FP IQ ties them off)
  val spec_hit_wakeup = Flipped(Vec(memWidth, Valid(UInt(width=maxPregSz.W))))
  val spec_hit_miss   = Input(UInt(memWidth.W))
  val in_uop        = Flipped(Valid(new MicroOp())) // if valid, this WILL overwrite an entry!
  val out_uop   = Output(new MicroOp()) // the updated slot uop; will be shifted upwards in a collasping queue.
  val uop           = Output(new MicroOp()) // the current Slot's uop. Sent down the pipeline when issued.

  val debug = {
    val result = new Bundle {
      val p1 = Bool()
      val p2 = Bool()
      val p3 = Bool()
      val ppred = Bool()
      val state = UInt(width=2.W)
    }
    Output(result)
  }
}

/**
 * Single issue slot. Holds a uop within the issue queue
 *
 * @param numWakeupPorts number of wakeup ports
 */
class IssueSlot(val numWakeupPorts: Int, val shw: Boolean = false, val noP3: Boolean = false)(implicit p: Parameters)
  extends BoomModule
  with IssueUnitConstants
{
  val io = IO(new IssueSlotIO(numWakeupPorts))

  // slot invalid?
  // slot is valid, holding 1 uop
  // slot is valid, holds 2 uops (like a store)
  def is_invalid = state === s_invalid
  def is_valid = state =/= s_invalid

  val next_state      = Wire(UInt()) // the next state of this slot (which might then get moved to a new slot)
  val next_uopc       = Wire(UInt()) // the next uopc of this slot (which might then get moved to a new slot)
  val next_lrs1_rtype = Wire(UInt()) // the next reg type of this slot (which might then get moved to a new slot)
  val next_lrs2_rtype = Wire(UInt()) // the next reg type of this slot (which might then get moved to a new slot)

  val state = RegInit(s_invalid)
  val p1    = RegInit(false.B)
  val p2    = RegInit(false.B)
  val p3    = RegInit(false.B)
  val ppred = RegInit(false.B)
  // TimingSlotP3 (noP3, int / mem IQs): these IQs clear every dispatching uop's prs3_busy (issue-unit.scala), and a
  // collapsing move carries !p3 of a valid slot, so p3 is always set in a valid slot: the request and the collapse copy
  // use a constant instead, and the p3 register with its late next_uop.prs3 wakeup compares becomes dead logic
  val p3_rdy = if (noP3) true.B else p3

  // Poison if woken up by speculative load.
  // Poison lasts 1 cycle (as ldMiss will come on the next cycle).
  // SO if poisoned is true, set it to false!
  val p1_poisoned = RegInit(false.B)
  val p2_poisoned = RegInit(false.B)
  p1_poisoned := false.B
  p2_poisoned := false.B
  val next_p1_poisoned = Mux(io.in_uop.valid, io.in_uop.bits.iw_p1_poisoned, p1_poisoned)
  val next_p2_poisoned = Mux(io.in_uop.valid, io.in_uop.bits.iw_p2_poisoned, p2_poisoned)

  val slot_uop = RegInit(NullMicroOp)
  val next_uop = Mux(io.in_uop.valid, io.in_uop.bits, slot_uop)

  // SpecHitWake (shw): per-operand poison masks, one bit per mem pipe. p*_nxt: woken by pipe w's s1 announce last
  // cycle (the announced load answers at s2 this cycle; the uop may issue speculatively now). p*_now: that load's, or
  // the speculative ALU producer's, hit / miss is known this cycle (io.spec_hit_miss). They shift nxt -> now -> clear
  // every cycle and travel with the uop on a collapse (out_uop carries the current values; the receiving slot applies
  // this cycle's shift, wakeups and cancel itself). A speculative grant moves the slot to s_hold (the spare state
  // encoding, so the request needs no extra term) until its pipes' spec_hit_miss is known (spec_iss_src). Only
  // speculation-safe uops take an announce (the filter is at the announce compare below), so stores and the request
  // logic need no "speculative" operand split.
  val s_hold       = 3.U(2.W)
  val p1_nxt       = RegInit(0.U(memWidth.W))
  val p2_nxt       = RegInit(0.U(memWidth.W))
  val p1_now       = RegInit(0.U(memWidth.W))
  val p2_now       = RegInit(0.U(memWidth.W))
  val spec_iss_src = RegInit(0.U(memWidth.W))
  val next_p1_nxt  = Mux(io.in_uop.valid, io.in_uop.bits.iw_p1_nxt, p1_nxt)
  val next_p2_nxt  = Mux(io.in_uop.valid, io.in_uop.bits.iw_p2_nxt, p2_nxt)
  val next_p1_now  = Mux(io.in_uop.valid, io.in_uop.bits.iw_p1_now, p1_now)
  val next_p2_now  = Mux(io.in_uop.valid, io.in_uop.bits.iw_p2_now, p2_now)

  // now_miss: a poisoned operand's load missed (no request this cycle; the operand clears below). spec_issue: an
  // operand is ready only through a "next" poison, so a grant now is speculative (s_valid_1 only). All from flops.
  val now_miss     = if (shw) ((p1_now | p2_now) & io.spec_hit_miss).orR else false.B
  val spec_issue   = if (shw) ((p1 && p1_nxt.orR) || (p2 && p2_nxt.orR)) && state === s_valid_1 else false.B
  val spec_iss_src_next = Mux(p1, p1_nxt, 0.U) | Mux(p2, p2_nxt, 0.U)
  // s_hold: last cycle's speculative grant; it survived (its loads hit) unless one of its pipes missed now
  val held_miss    = if (shw) (spec_iss_src & io.spec_hit_miss).orR else false.B
  val spec_confirm = if (shw) state === s_hold && !held_miss else false.B
  if (shw) {
    p1_now       := next_p1_nxt
    p2_now       := next_p2_nxt
    p1_nxt       := 0.U
    p2_nxt       := 0.U
    spec_iss_src := Mux(io.in_uop.valid, io.in_uop.bits.iw_spec_src, spec_iss_src_next)
  }

  //-----------------------------------------------------------------------------
  // next slot state computation
  // compute the next state for THIS entry slot (in a collasping queue, the
  // current uop may get moved elsewhere, and a new uop can enter

  when (io.kill) {
    state := s_invalid
  } .elsewhen (io.in_uop.valid) {
    state := io.in_uop.bits.iw_state
  } .elsewhen (io.clear) {
    state := s_invalid
  } .otherwise {
    state := next_state
  }

  //-----------------------------------------------------------------------------
  // "update" state
  // compute the next state for the micro-op in this slot. This micro-op may
  // be moved elsewhere, so the "next_state" travels with it.

  // defaults
  next_state := state
  next_uopc := slot_uop.uopc
  next_lrs1_rtype := slot_uop.lrs1_rtype
  next_lrs2_rtype := slot_uop.lrs2_rtype

  when (io.kill) {
    next_state := s_invalid
  } .elsewhen (if (shw) state === s_hold else false.B) {
    // SpecHitWake: last cycle's speculative grant survived (the uop left for register read then: vacate), or one of
    // its pipes missed (the uop was killed in register read; the operand clears below and it waits in s_valid_1)
    next_state := Mux(held_miss, s_valid_1, s_invalid)
  } .elsewhen ((io.grant && (state === s_valid_1)) ||
    (io.grant && (state === s_valid_2) && p1 && p2 && ppred)) {
    // try to issue this uop.
    // (SpecHitWake: a speculative grant keeps the slot for one cycle, in s_hold)
    when (!(io.ldspec_miss && (p1_poisoned || p2_poisoned))) {
      next_state := (if (shw) Mux(spec_issue, s_hold, s_invalid) else s_invalid)
    }
  } .elsewhen (io.grant && (state === s_valid_2)) {
    when (!(io.ldspec_miss && (p1_poisoned || p2_poisoned))) {
      next_state := s_valid_1
      when (p1) {
        slot_uop.uopc := uopSTD
        next_uopc := uopSTD
        slot_uop.lrs1_rtype := RT_X
        next_lrs1_rtype := RT_X
      } .otherwise {
        slot_uop.lrs2_rtype := RT_X
        next_lrs2_rtype := RT_X
      }
    }
  }

  when (io.in_uop.valid) {
    slot_uop := io.in_uop.bits
    assert (is_invalid || io.clear || io.kill, "trying to overwrite a valid issue slot.")
  }

  // Wakeup Compare Logic

  // these signals are the "next_p*" for the current slot's micro-op.
  // they are important for shifting the current slot_uop up to an other entry.
  val next_p1 = WireInit(p1)
  val next_p2 = WireInit(p2)
  val next_p3 = WireInit(p3)
  val next_ppred = WireInit(ppred)

  when (io.in_uop.valid) {
    p1 := !(io.in_uop.bits.prs1_busy)
    p2 := !(io.in_uop.bits.prs2_busy)
    p3 := !(io.in_uop.bits.prs3_busy)
    ppred := !(io.in_uop.bits.ppred_busy)
  }

  when (io.ldspec_miss && next_p1_poisoned) {
    assert(next_uop.prs1 =/= 0.U, "Poison bit can't be set for prs1=x0!")
    p1 := false.B
  }
  when (io.ldspec_miss && next_p2_poisoned) {
    assert(next_uop.prs2 =/= 0.U, "Poison bit can't be set for prs2=x0!")
    p2 := false.B
  }

  // SpecHitWake cancel: an operand whose "now" poison names a pipe in spec_hit_miss is not ready after all. Before the
  // wakeup loop (as the stock ldspec_miss clear above), so a same-cycle real wakeup of the register wins.
  if (shw) {
    when ((next_p1_now & io.spec_hit_miss).orR) { p1 := false.B }
    when ((next_p2_now & io.spec_hit_miss).orR) { p2 := false.B }
  }

  for (i <- 0 until numWakeupPorts) {
    when (io.wakeup_ports(i).valid &&
         (io.wakeup_ports(i).bits.pdst === next_uop.prs1)) {
      p1 := true.B
    }
    when (io.wakeup_ports(i).valid &&
         (io.wakeup_ports(i).bits.pdst === next_uop.prs2)) {
      p2 := true.B
    }
    when (io.wakeup_ports(i).valid &&
         (io.wakeup_ports(i).bits.pdst === next_uop.prs3)) {
      p3 := true.B
    }
  }
  when (io.pred_wakeup_port.valid && io.pred_wakeup_port.bits === next_uop.ppred) {
    ppred := true.B
  }
  // TimingSlotP3: the predicate wakeup compared for the incoming uop and for the slot's own uop, in_uop.valid (late:
  // grant -> will_be_valid -> collapse) selecting at the end instead of steering next_uop.ppred into the compare. Same
  // function as the last-connect order above (in_uop init, then the wakeup sets), which this assignment overrides.
  if (noP3) {
    val pw = io.pred_wakeup_port
    ppred := Mux(io.in_uop.valid, !io.in_uop.bits.ppred_busy || (pw.valid && pw.bits === io.in_uop.bits.ppred),
                                  ppred || (pw.valid && pw.bits === slot_uop.ppred))
  }
  // SpecHitWake: the fast wakeup of a speculatively issued ALU uop is "now"-poisoned by the pipes it speculated on: the
  // operand is ready, but this uop requests only if they hit (never speculatively itself: one level). An OR over the
  // ports (one producer per register), not a per-port priority chain.
  if (shw) {
    val wk_src1 = io.wakeup_ports.map(wp => Mux(wp.valid && wp.bits.pdst === next_uop.prs1, wp.bits.spec_src, 0.U)).reduce(_|_)
    val wk_src2 = io.wakeup_ports.map(wp => Mux(wp.valid && wp.bits.pdst === next_uop.prs2, wp.bits.spec_src, 0.U)).reduce(_|_)
    p1_now := next_p1_nxt | Mux(next_uop.lrs1_rtype === RT_FIX, wk_src1, 0.U)
    p2_now := next_p2_nxt | Mux(next_uop.lrs2_rtype === RT_FIX, wk_src2, 0.U)
  }

  for (w <- 0 until memWidth) {
    assert (!(io.spec_ld_wakeup(w).valid && io.spec_ld_wakeup(w).bits === 0.U),
      "Loads to x0 must not use confirmed or speculative load wakeup")
  }

  // Special load ports: confirmed responses are ordinary unpoisoned wakeups.
  // The FP IQ ties these ports off in both modes.
  for (w <- 0 until memWidth) {
    when (io.spec_ld_wakeup(w).valid &&
      io.spec_ld_wakeup(w).bits === next_uop.prs1 &&
      next_uop.lrs1_rtype === RT_FIX) {
      p1 := true.B
      if (!enableConfirmedLoadWake) {
        p1_poisoned := true.B
        assert (!next_p1_poisoned)
      }
    }
    when (io.spec_ld_wakeup(w).valid &&
      io.spec_ld_wakeup(w).bits === next_uop.prs2 &&
      next_uop.lrs2_rtype === RT_FIX) {
      p2 := true.B
      if (!enableConfirmedLoadWake) {
        p2_poisoned := true.B
        assert (!next_p2_poisoned)
      }
    }
  }

  // SpecHitWake (F2): pipe w's s1 announce makes an integer operand of a speculation-safe uop ready with a "next" poison
  // for pipe w. Unsafe uops (stores and store halves, AMOs, SFB branches / shadows, CSR ops, fences, unique uops, FP
  // destinations) ignore the announce and wake on the confirmed or writeback wakeup, so they never hold poison.
  if (shw) {
    val shw_safe = !next_uop.uses_stq && !next_uop.is_amo && !next_uop.is_sfb_br && !next_uop.is_sfb_shadow &&
                   !next_uop.is_fence && !next_uop.is_fencei && !next_uop.is_unique &&
                   !next_uop.fu_code_is(FU_CSR) && next_uop.dst_rtype =/= RT_FLT
    val nxt1 = VecInit((0 until memWidth).map(w => io.spec_hit_wakeup(w).valid &&
                 io.spec_hit_wakeup(w).bits === next_uop.prs1 && next_uop.lrs1_rtype === RT_FIX)).asUInt
    val nxt2 = VecInit((0 until memWidth).map(w => io.spec_hit_wakeup(w).valid &&
                 io.spec_hit_wakeup(w).bits === next_uop.prs2 && next_uop.lrs2_rtype === RT_FIX)).asUInt
    when (shw_safe && nxt1 =/= 0.U) { p1 := true.B; p1_nxt := nxt1 }
    when (shw_safe && nxt2 =/= 0.U) { p2 := true.B; p2_nxt := nxt2 }
    for (w <- 0 until memWidth) {
      assert (!(io.spec_hit_wakeup(w).valid && io.spec_hit_wakeup(w).bits === 0.U),
        "SpecHitWake: loads to x0 are never announced")
    }
  }

  // SpecHitWake (timing): the shw slots' operand-ready next state in mux-late form. Each value is formed for the slot's
  // own uop and for the incoming one (in_uop.bits comes from the collapse mux, selected by the registered vacancies)
  // and in_uop.valid (late: grant -> will_be_valid -> collapse) selects at the end, instead of steering next_uop in
  // front of every wakeup compare. Same function as the last-connect order above (in_uop init; ldspec and SpecHitWake
  // cancels clear; wakeups, confirmed load wakeups and announces set), which these assignments override.
  if (shw) {
    val in = io.in_uop.bits
    def safe(u: MicroOp): Bool = !u.uses_stq && !u.is_amo && !u.is_sfb_br && !u.is_sfb_shadow && !u.is_fence &&
      !u.is_fencei && !u.is_unique && !u.fu_code_is(FU_CSR) && u.dst_rtype =/= RT_FLT
    def wk(prs: UInt): Bool = io.wakeup_ports.map(wp => wp.valid && wp.bits.pdst === prs).reduce(_||_)
    def cfw(prs: UInt, rt: UInt): Bool =
      io.spec_ld_wakeup.map(sw => sw.valid && sw.bits === prs).reduce(_||_) && rt === RT_FIX
    def ann(u: MicroOp, prs: UInt, rt: UInt): UInt =
      Mux(safe(u) && rt === RT_FIX, VecInit(io.spec_hit_wakeup.map(sw => sw.valid && sw.bits === prs)).asUInt, 0.U)
    def wsrc(prs: UInt, rt: UInt): UInt = Mux(rt === RT_FIX,
      io.wakeup_ports.map(wp => Mux(wp.valid && wp.bits.pdst === prs, wp.bits.spec_src, 0.U)).reduce(_|_), 0.U)
    def rdy(base: Bool, pois: Bool, now: UInt, u: MicroOp, prs: UInt, rt: UInt): Bool =
      (base && !(io.ldspec_miss && pois) && !(now & io.spec_hit_miss).orR) || wk(prs) || cfw(prs, rt) ||
      ann(u, prs, rt).orR

    p1 := Mux(io.in_uop.valid,
      rdy(!in.prs1_busy, in.iw_p1_poisoned, in.iw_p1_now, in, in.prs1, in.lrs1_rtype),
      rdy(p1, p1_poisoned, p1_now, slot_uop, slot_uop.prs1, slot_uop.lrs1_rtype))
    p2 := Mux(io.in_uop.valid,
      rdy(!in.prs2_busy, in.iw_p2_poisoned, in.iw_p2_now, in, in.prs2, in.lrs2_rtype),
      rdy(p2, p2_poisoned, p2_now, slot_uop, slot_uop.prs2, slot_uop.lrs2_rtype))
    p1_nxt := Mux(io.in_uop.valid, ann(in, in.prs1, in.lrs1_rtype),
                                   ann(slot_uop, slot_uop.prs1, slot_uop.lrs1_rtype))
    p2_nxt := Mux(io.in_uop.valid, ann(in, in.prs2, in.lrs2_rtype),
                                   ann(slot_uop, slot_uop.prs2, slot_uop.lrs2_rtype))
    p1_now := Mux(io.in_uop.valid, in.iw_p1_nxt | wsrc(in.prs1, in.lrs1_rtype),
                                   p1_nxt | wsrc(slot_uop.prs1, slot_uop.lrs1_rtype))
    p2_now := Mux(io.in_uop.valid, in.iw_p2_nxt | wsrc(in.prs2, in.lrs2_rtype),
                                   p2_nxt | wsrc(slot_uop.prs2, slot_uop.lrs2_rtype))
  }


  // Handle branch misspeculations
  val next_br_mask = GetNewBrMask(io.brupdate, slot_uop)

  // was this micro-op killed by a branch? if yes, we can't let it be valid if
  // we compact it into an other entry
  when (IsKilledByBranch(io.brupdate, slot_uop)) {
    next_state := s_invalid
  }

  when (!io.in_uop.valid) {
    slot_uop.br_mask := next_br_mask
  }

  //-------------------------------------------------------------
  // Request Logic
  io.request := is_valid && p1 && p2 && p3_rdy && ppred && !io.kill
  val high_priority = slot_uop.is_br || slot_uop.is_jal || slot_uop.is_jalr
  io.request_hp := io.request && high_priority

  // SpecHitWake (F3): no request while a poisoned operand's load missed (now_miss, on flops); a held speculative grant
  // (s_hold) never requests
  when (state === s_valid_1) {
    io.request := p1 && p2 && p3_rdy && ppred && !io.kill && !now_miss
  } .elsewhen (state === s_valid_2) {
    io.request := (p1 || p2) && ppred && !io.kill && !now_miss
  } .otherwise {
    io.request := false.B
  }

  //assign outputs
  io.valid := is_valid
  io.uop := slot_uop
  io.uop.iw_p1_poisoned := p1_poisoned
  io.uop.iw_p2_poisoned := p2_poisoned
  // SpecHitWake: an issued uop names the pipes it speculated on (register read kills it if one of them misses; its fast
  // wakeup is "now"-poisoned by them). A speculative JALR wakes its link register at writeback (no fast wakeup).
  io.uop.iw_spec_src := (if (shw) Mux(spec_issue, spec_iss_src_next, 0.U) else 0.U)
  if (shw) {
    io.uop.bypassable := slot_uop.bypassable && !(spec_issue && slot_uop.is_jalr)
  }

  // micro-op will vacate due to grant.
  // (SpecHitWake: not on a speculative grant, which holds the slot; the slot vacates on spec_confirm instead. The
  // !spec_issue term is from flops, so the late grant still meets one AND)
  val may_vacate = io.grant && ((state === s_valid_1) || (state === s_valid_2) && p1 && p2 && ppred)
  val squash_grant = io.ldspec_miss && (p1_poisoned || p2_poisoned)
  // (the flop terms first, so the late grant meets one NAND / AND as in the parent)
  val vacate_ok = ((state === s_valid_1) || (state === s_valid_2) && p1 && p2 && ppred) && !squash_grant && !spec_issue
  io.will_be_valid := (is_valid && !spec_confirm) && !(io.grant && vacate_ok)
  io.vacate_ok     := vacate_ok                  // TimingIqCredit
  io.confirm       := is_valid && spec_confirm   // TimingIqCredit

  io.out_uop            := slot_uop
  io.out_uop.iw_state   := next_state
  io.out_uop.uopc       := next_uopc
  io.out_uop.lrs1_rtype := next_lrs1_rtype
  io.out_uop.lrs2_rtype := next_lrs2_rtype
  io.out_uop.br_mask    := next_br_mask
  io.out_uop.prs1_busy  := !p1
  io.out_uop.prs2_busy  := !p2
  io.out_uop.prs3_busy  := !p3_rdy
  io.out_uop.ppred_busy := !ppred
  io.out_uop.iw_p1_poisoned := p1_poisoned
  io.out_uop.iw_p2_poisoned := p2_poisoned
  // SpecHitWake: the current poison masks (the receiving slot applies this cycle's updates) and the pipes of the held
  // speculative grant (iw_state carries s_hold)
  io.out_uop.iw_p1_nxt   := (if (shw) p1_nxt else 0.U)
  io.out_uop.iw_p2_nxt   := (if (shw) p2_nxt else 0.U)
  io.out_uop.iw_p1_now   := (if (shw) p1_now else 0.U)
  io.out_uop.iw_p2_now   := (if (shw) p2_now else 0.U)
  io.out_uop.iw_spec_src := (if (shw) Mux(state === s_hold, spec_iss_src, spec_iss_src_next) else 0.U)

  when (state === s_valid_2) {
    when (p1 && p2 && ppred) {
      ; // send out the entire instruction as one uop
    } .elsewhen (p1 && ppred) {
      io.uop.uopc := slot_uop.uopc
      io.uop.lrs2_rtype := RT_X
    } .elsewhen (p2 && ppred) {
      io.uop.uopc := uopSTD
      io.uop.lrs1_rtype := RT_X
    }
  }

  // StoreDataPort-Split: the data half of a split integer store requests the store-data port (FU_STD) instead of an
  // AGU port (FU_MEM): after its STA issued (s_valid_1, uopc set to uopSTD by the grant above), or while its data is
  // ready before its address (s_valid_2, p2 && !p1: the uopSTD issue just above). Only io.uop's requested FU changes;
  // the state machine, slot_uop and io.out_uop (the collapse copy: it keeps the decoded FU_MEM, and the slot it moves
  // to re-derives the phase) are untouched. Never matched: loads and LR (s_valid_1, uopLD), SFENCE (s_valid_1,
  // uopSFENCE), mem-IQ FP-store STAs (s_valid_1, uopSTA, lrs2_rtype RT_X from dispatch), AMOs and SC (is_amo: both
  // halves stay on the AGU ports), STAD (p1 && p2), an address-first STA (p1 && !p2), and the STA left after a
  // data-first STD (s_valid_1, uopSTA, lrs2_rtype RT_X). The int IQ holds no stores; the FP IQ only FP-store STAs
  // (s_valid_1, lrs2_rtype RT_FLT).
  if (enableStoreDataPort) {
    val std_phase = !slot_uop.is_amo && slot_uop.lrs2_rtype === RT_FIX &&
                    ((state === s_valid_1 && slot_uop.uopc === uopSTD) ||   // data half after the STA issued
                     (state === s_valid_2 && !p1 && p2))                    // data ready before the address
    when (std_phase) { io.uop.fu_code := FU_STD }
  }

  // debug outputs
  io.debug.p1 := p1
  io.debug.p2 := p2
  io.debug.p3 := p3_rdy
  io.debug.ppred := ppred
  io.debug.state := state
}
