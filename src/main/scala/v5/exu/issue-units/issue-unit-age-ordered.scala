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
import chisel3.util.{log2Ceil, PopCount, PriorityEncoderOH, Mux1H, UIntToOH}

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.util.Str

import FUConstants._
import boom.v5.common._

/**
 * Specific type of issue unit
 *
 * @param params issue queue params
 * @param numWakeupPorts number of wakeup ports for the issue queue
 */
class IssueUnitCollapsing(
  params: IssueParams,
  numWakeupPorts: Int,
  numSpecConfirm: Int = 0) // SpecHitWake: register-read confirm ports (bypassable int units)
  (implicit p: Parameters)
  extends IssueUnit(params.numEntries, params.issueWidth, numWakeupPorts, params.iqType, params.dispatchWidth,
    numSpecConfirm)
{
  //-------------------------------------------------------------
  // Figure out how much to shift entries by

  val maxShift = dispatchWidth
  // TimingDispatchCand (int / mem IQs): the dispatch positions take the pre-hazard candidate valids (dis_early_valids);
  // a lane's dis_fire (dis_fire_late) gates only its slot write and its dispatch-cycle grant. The lanes that do not fire
  // are a suffix (prefix-OR stalls), so they never move an older lane's insert position.
  val disCandOn = enableDisCand && (iqType == IQT_INT.litValue || iqType == IQT_MEM.litValue)
  val dis_pos_valid = (0 until dispatchWidth).map(d => if (disCandOn) io.dis_early_valids(d) else io.dis_uops(d).valid)
  if (disCandOn) {
    for (d <- 0 until dispatchWidth) {
      assert(io.dis_uops(d).valid === (io.dis_early_valids(d) && io.dis_fire_late(d)),
        "[issue] TimingDispatchCand: dis_early_valids / dis_fire_late disagree with dis_uops.valid")
      // the firing candidates are a prefix of the candidates: no lane fires behind an older candidate that does not
      assert(!(io.dis_early_valids(d) && io.dis_fire_late(d) &&
               (0 until d).map(k => io.dis_early_valids(k) && !io.dis_fire_late(k)).foldLeft(false.B)(_||_)),
        "[issue] TimingDispatchCand: a lane fired behind a stalled older candidate")
    }
  }
  val vacants = issue_slots.map(s => !(s.valid)) ++ dis_pos_valid.map(!_)
  val shamts_oh = Array.fill(numIssueSlots+dispatchWidth) {Wire(UInt(width=maxShift.W))}
  // Parallel-prefix (Hillis-Steele) saturating vacancy count.
  // Replaces the original O(numIssueSlots)-deep serial SaturatingCounterOH
  // chain with an O(log) depth tree. Functionally identical: shamts_oh(i)
  // encodes min(#vacants in [0, i-1], maxShift) one-hot as
  // (count==0 -> 0, count c in [1,maxShift] -> (1 << (c-1))).
  shamts_oh(0) := 0.U
  locally {
    val n  = numIssueSlots + dispatchWidth
    val cw = log2Ceil(maxShift + 1)
    def satAdd(a: UInt, b: UInt): UInt = {
      val s = a +& b
      (Mux(s > maxShift.U, maxShift.U, s))(cw - 1, 0)
    }
    var lvl: IndexedSeq[UInt] = (0 until n).map(i => Mux(vacants(i), 1.U(cw.W), 0.U(cw.W)))
    var stride = 1
    while (stride < n) {
      val s = stride
      lvl = (0 until n).map(i => if (i >= s) satAdd(lvl(i), lvl(i - s)) else lvl(i))
      stride *= 2
    }
    for (i <- 1 until n) {
      val cnt = lvl(i - 1)  // exclusive prefix count of vacants in [0, i-1]
      shamts_oh(i) := Mux(cnt === 0.U, 0.U(maxShift.W), ((1.U << (cnt - 1.U)))(maxShift - 1, 0))
    }
  }

  //-------------------------------------------------------------

  // FastIssue: dispatch positions whose uop issued in its dispatch cycle (DC pass below). Such a uop is never
  // written into the queue: its position is not valid next cycle, and the collapse closes the hole (vacants,
  // shamts_oh, num_available and the dispatch credit are unchanged; the hole only adds credit).
  val dis_granted = WireInit(VecInit(Seq.fill(dispatchWidth)(false.B)))

  // which entries' uops will still be next cycle? (not being issued and vacated)
  val will_be_valid = (0 until numIssueSlots).map(i => issue_slots(i).will_be_valid) ++
                      (0 until dispatchWidth).map(i => dis_pos_valid(i) &&
                                                        !dis_uops(i).exception &&
                                                        !dis_uops(i).is_fence &&
                                                        !dis_uops(i).is_fencei &&
                                                        !dis_granted(i))

  // SpecHitWake: dispatching uops enter the slots as dis_uops_slot (spec_confirm applied); the DC pass keeps dis_uops
  val uops = issue_slots.map(s=>s.out_uop) ++ dis_uops_slot.map(s=>s)
  for (i <- 0 until numIssueSlots) {
    issue_slots(i).in_uop.valid := false.B
    issue_slots(i).in_uop.bits  := uops(i+1)
    for (j <- 1 to maxShift by 1) {
      when (shamts_oh(i+j) === (1 << (j-1)).U) {
        // TimingDispatchCand: a dispatch lane enters only if it fires (the late term, at the end)
        issue_slots(i).in_uop.valid := (if (disCandOn && i + j >= numIssueSlots)
                                          will_be_valid(i+j) && io.dis_fire_late(i + j - numIssueSlots)
                                        else will_be_valid(i+j))
        issue_slots(i).in_uop.bits  := uops(i+j)
      }
    }
    issue_slots(i).clear        := shamts_oh(i) =/= 0.U
  }

  //-------------------------------------------------------------
  // Dispatch/Entry Logic
  // did we find a spot to slide the new dispatched uops into?

  val will_be_available = (0 until numIssueSlots).map(i =>
                            (!issue_slots(i).will_be_valid || issue_slots(i).clear) && !(issue_slots(i).in_uop.valid))
  // Saturating popcount capped at dispatchWidth. The dispatch-ready signals
  // only ever test num_available against 0..dispatchWidth-1, so counting higher
  // is unnecessary; capping keeps every adder narrow and avoids the long carry
  // chain a full-width PopCount produced on this registered path.
  val num_available = {
    val cap = dispatchWidth
    val cw  = log2Ceil(cap + 1)
    def satAddA(a: UInt, b: UInt): UInt = {
      val s = a +& b
      (Mux(s > cap.U, cap.U, s))(cw - 1, 0)
    }
    def reduceSat(xs: IndexedSeq[UInt]): UInt =
      if (xs.length == 1) xs.head
      else { val (lo, hi) = xs.splitAt(xs.length / 2); satAddA(reduceSat(lo), reduceSat(hi)) }
    reduceSat(will_be_available.map(b => Mux(b, 1.U(cw.W), 0.U(cw.W))).toIndexedSeq)
  }
  for (w <- 0 until dispatchWidth) {
    io.dis_uops(w).ready := RegNext(num_available > w.U)
  }

  //-------------------------------------------------------------
  // Issue Select Logic

  // set default
  for (w <- 0 until issueWidth) {
    io.iss_valids(w) := false.B
    io.iss_uops(w)   := NullMicroOp
    // unsure if this is overkill
    io.iss_uops(w).prs1 := 0.U
    io.iss_uops(w).prs2 := 0.U
    io.iss_uops(w).prs3 := 0.U
    io.iss_uops(w).lrs1_rtype := RT_X
    io.iss_uops(w).lrs2_rtype := RT_X
  }

  val requests = issue_slots.map(s => s.request)
  val port_issued = Array.fill(issueWidth){Bool()}
  // TimingIssueMux1H: each port's grants and their uops (at most one grant per port), muxed one-hot at the end
  val m1h_sel = Array.fill(issueWidth)(scala.collection.mutable.ArrayBuffer[Bool]())
  val m1h_uop = Array.fill(issueWidth)(scala.collection.mutable.ArrayBuffer[MicroOp]())
  // TimingIqCredit: per port, "its grant vacates a slot" terms (sel && vacate_ok; at most one grant per port)
  val vac_terms = Array.fill(issueWidth)(scala.collection.mutable.ArrayBuffer[Bool]())
  // TimingFastWake: per port, "its grant issues a fast-waking uop" terms (the issued uop's own grant, with the DC kill,
  // AND its fast-wakeup fields from the slot / dispatch flops), ORed into io.iss_fast_wake beside the grants instead of
  // the core decoding them from the one-hot-muxed iss_uops after the select
  val fw_terms = Array.fill(issueWidth)(scala.collection.mutable.ArrayBuffer[Bool]())
  val fastWakeOn = enableTimingFastWake && iqType == IQT_INT.litValue // the bypassable units are int IQ ports
  def fastWakes(u: MicroOp): Bool = u.bypassable && u.dst_rtype === RT_FIX && u.ldst_val &&
                                    !(io.ld_miss && (u.iw_p1_poisoned || u.iw_p2_poisoned))
  for (w <- 0 until issueWidth) {
    port_issued(w) = false.B
  }

  // StoreDataPort-Split: in the mem IQ the last numStdPorts ports are store-data ports (io.fu_types FU_STD, the data
  // half of a split integer store; issue-slot.scala). FU_STD requests stay out of the serial slot/port chain, which
  // covers only the numChainPorts = memWidth AGU ports (the parent's chain length); each store-data port is granted by
  // its own oldest-first pick after the slot scan. Int / FP IQ, or numStdPorts = 0: numChainPorts = issueWidth and the
  // select logic is the parent's.
  val numStdIss     = if (iqType == IQT_MEM.litValue) numStdPorts else 0
  val numChainPorts = issueWidth - numStdIss
  require (iqType != IQT_MEM.litValue || issueWidth == memWidth + numStdPorts,
    "[issue] the mem IQ has memWidth AGU ports followed by numStdPorts store-data ports")
  def isStdReq(fu_code: UInt): Bool = (fu_code & FU_STD) =/= 0.U

  // FastIssue (steer): in the mem IQ, while io.load_port_hint is set (committed stores back up behind pipe 0, the
  // only store-commit pipe), a load (uses_ldq && !uses_stq) is offered the ports from the highest down; every other
  // uop, and every uop without the hint, from the lowest up. Grants stay oldest-first.
  // StoreDataPort-Split: over the AGU ports only (numChainPorts)
  val steerOn = enableStoreDrainSteer && iqType == IQT_MEM.litValue && numChainPorts > 1

  // One candidate's port chain: exactly the stock per-slot loop below, over the ports in `order`, starting from the
  // current port_issued. sel(w): the candidate takes port w; taken(w): port_issued(w) after this candidate.
  def portChain(req: Bool, fu_code: UInt, order: Seq[Int]): (Seq[Bool], Seq[Bool]) = {
    val sel   = Array.fill(issueWidth)(false.B)
    val taken = Array.tabulate(issueWidth)(w => port_issued(w))
    var uop_issued = false.B
    for (w <- order) {
      val can_allocate = (fu_code & io.fu_types(w)) =/= 0.U
      sel(w)     = req && !uop_issued && can_allocate && !port_issued(w)
      taken(w)   = (req && !uop_issued && can_allocate) | port_issued(w)
      uop_issued = (req && can_allocate && !port_issued(w)) | uop_issued
    }
    (sel.toSeq, taken.toSeq)
  }
  // StoreDataPort-Split: the chain ports are 0 until numChainPorts (a store-data port's sel / taken: false / unchanged)
  def pickPorts(req: Bool, fu_code: UInt, high_first: Bool): (Seq[Bool], Seq[Bool]) = {
    val (sel_lo, taken_lo) = portChain(req, fu_code, 0 until numChainPorts)
    if (!steerOn) (sel_lo, taken_lo) else {
      val (sel_hi, taken_hi) = portChain(req, fu_code, (0 until numChainPorts).reverse)
      ((sel_lo zip sel_hi).map { case (l, h) => Mux(high_first, h, l) },
       (taken_lo zip taken_hi).map { case (l, h) => Mux(high_first, h, l) })
    }
  }

  // FastIssue: the dispatch-cycle (DC) candidates' requests (the DC pass below; also TimingPrefixSelect's last
  // positions: they are the youngest candidates, taking the chain ports left by the slot scan in dispatch-slot order)
  val dcOn = (iqType == IQT_INT.litValue && dispatchIssueIntIQ) || (iqType == IQT_MEM.litValue && dispatchIssueMemIQ)
  val dc_req = (0 until dispatchWidth).map { d =>
    val u = dis_uops(d)
    val dis_v = if (enableDisLateKill || disCandOn) io.dis_early_valids(d) else io.dis_uops(d).valid
    if (!dcOn) false.B
    else dis_v && !io.flush_pipeline &&
         !u.exception && !u.is_fence && !u.is_fencei && !u.is_amo && !u.is_unique &&
         !u.is_sfb_shadow && !u.is_sfb_br && !u.is_jalr &&
         !u.prs1_busy && !u.prs2_busy && !u.prs3_busy
  }
  val dc_hf = (0 until dispatchWidth).map(d =>
    steerOn.B && io.load_port_hint && dis_uops(d).uses_ldq && !dis_uops(d).uses_stq)

  // TimingPrefixSelect (timing): the same oldest-first port assignment as the serial per-candidate chain (pickPorts),
  // over the slots then the DC candidates, in log depth. Fixed port order (int / FP IQs): candidate k takes port w iff
  // it can and took no lower port (g) and no older candidate did (an exclusive prefix OR of g, which depends only on the
  // lower ports' results): one prefix OR per port. Two chain ports with the mem IQ's per-candidate order (steer): each
  // candidate maps the "taken" pair (T0, T1) to (T0 | a0 | a1 T1, T1 | b0 | b1 T0), a form closed under composition, so
  // the pair before every candidate is a parallel prefix of those maps. The chain stays as an assert-only reference.
  val prefixOn = enablePrefixSelect && (!steerOn || numChainPorts == 2)
  def excPrefixOr(g: Seq[Bool]): Seq[Bool] = {
    var p = g.toIndexedSeq
    var st = 1
    while (st < p.length) {
      val q = p
      p = (0 until q.length).map(i => if (i >= st) q(i) || q(i - st) else q(i))
      st *= 2
    }
    false.B +: p.init
  }
  def prefixSelect(req: Seq[Bool], fu: Seq[UInt], hf: Seq[Bool]): Seq[Seq[Bool]] = {
    val n   = req.length
    val e   = (0 until n).map(k => (0 until numChainPorts).map(w => req(k) && (fu(k) & io.fu_types(w)) =/= 0.U))
    val sel = Array.fill(n, issueWidth)(false.B)
    if (!steerOn) {
      var issued: Seq[Bool] = Seq.fill(n)(false.B)
      for (w <- 0 until numChainPorts) {
        val g = (0 until n).map(k => e(k)(w) && !issued(k))
        val t = excPrefixOr(g)
        for (k <- 0 until n) { sel(k)(w) = g(k) && !t(k) }
        issued = (0 until n).map(k => issued(k) || sel(k)(w))
      }
    } else {
      // (a0, a1, b0, b1); comp(f, g) is g after f
      def comp(f: Seq[Bool], g: Seq[Bool]): Seq[Bool] =
        Seq(f(0) || g(0) || (g(1) && f(2)), f(1) || g(1), f(2) || g(2) || (g(3) && f(0)), f(3) || g(3))
      val fs = (0 until n).map { k =>
        val e0 = e(k)(0); val e1 = e(k)(1)
        Seq(Mux(hf(k), e0 && !e1, e0), hf(k) && e0, Mux(hf(k), e1, e1 && !e0), !hf(k) && e1)
      }
      var p = fs.toIndexedSeq
      var st = 1
      while (st < n) {
        val q = p
        p = (0 until n).map(i => if (i >= st) comp(q(i - st), q(i)) else q(i))
        st *= 2
      }
      for (k <- 0 until n) {
        val t0 = if (k == 0) false.B else p(k-1)(0)
        val t1 = if (k == 0) false.B else p(k-1)(2)
        val e0 = e(k)(0); val e1 = e(k)(1)
        sel(k)(0) = Mux(hf(k), e0 && !t0 && !(e1 && !t1), e0 && !t0)
        sel(k)(1) = Mux(hf(k), e1 && !t1, e1 && !t1 && !(e0 && !t0))
      }
    }
    sel.map(_.toSeq).toSeq
  }
  val slot_chain_req = (0 until numIssueSlots).map(i =>
    if (numStdIss > 0) requests(i) && !isStdReq(issue_slots(i).uop.fu_code) else requests(i))
  val slot_hf = (0 until numIssueSlots).map(i =>
    steerOn.B && io.load_port_hint && issue_slots(i).uop.uses_ldq && !issue_slots(i).uop.uses_stq)
  // SafeLoadPick (issue): the mem IQ's two AGU picks (below) replace the prefix / chain select of those ports
  val slpOn   = enableSafeLoadPick && iqType == IQT_MEM.litValue && numChainPorts == 2
  val usePsel = prefixOn && !slpOn
  val psel: Seq[Seq[Bool]] = if (!usePsel) Nil else
    prefixSelect(slot_chain_req ++ (if (dcOn) dc_req else Nil),
                 issue_slots.map(_.uop.fu_code) ++ (if (dcOn) dis_uops.map(_.fu_code).toSeq else Nil),
                 slot_hf ++ (if (dcOn) dc_hf else Nil))

  // SafeLoadPick (mem IQ, two AGU ports). Candidates in age order: the slots (oldest first), then the dispatch-cycle
  // lanes. Pick A: the oldest AGU request of any kind (age order kept on one port, so no store / AMO / fence starves).
  // Pick B, from the others: the oldest free load (a load whose LDQ no_jump bit is clear; a dispatch-cycle load counts
  // as dependent, its LDQ entry is written this cycle), else the oldest request that is not a dependent load with an
  // older store / AMO / fence request (A's included), else none: a dependent load never issues ahead of, or with, an
  // older ready store request. A takes its steer-preferred port (port 1 for a load under load_port_hint, else port 0),
  // B the other; with one AGU port available (io.fu_types: RefireSlot hold) A takes it alone, with none nothing issues
  // (iter_24 LoadChainSelect's mapping). Every pick is a log-depth prefix: first / second set elements from (>= 1,
  // >= 2) prefix pairs, so B does not wait for A's encode (A is the first request; B's free load is the first or the
  // second free load as A is one; B's fallback is the second element of a set whose first is A).
  val slp_g: Seq[UInt] = if (!slpOn) Nil else {
    val nLanes = if (dcOn) dispatchWidth else 0
    val nC     = numIssueSlots + nLanes
    def fuMem(u: MicroOp): Bool = (u.fu_code & FU_MEM) =/= 0.U
    val cand_uops: Seq[MicroOp] = (0 until numIssueSlots).map(i => issue_slots(i).uop) ++
                                  (0 until nLanes).map(d => dis_uops(d))
    val req   = (0 until numIssueSlots).map(i => slot_chain_req(i) && fuMem(issue_slots(i).uop)) ++
                (0 until nLanes).map(d => dc_req(d) && fuMem(dis_uops(d)))
    val ld    = cand_uops.map(u => u.uses_ldq && !u.uses_stq && !u.is_amo)
    // perf_opt 0 (timing): the LDQ no_jump bits registered here, so the LSU -> IQ wire (1.75 ns in DigitalTop) leaves the
    // select cone; an entry dispatched last cycle is not in that copy yet and counts as dependent for that cycle (as a
    // dispatch-cycle load does). Each slot reads the copy with its own ldq_idx flops.
    val nj_q    = RegNext(io.ldq_no_jump)
    val fresh_q = RegNext((0 until dispatchWidth).map(d =>
                    Mux(io.dis_uops(d).valid && io.dis_uops(d).bits.uses_ldq,
                        UIntToOH(io.dis_uops(d).bits.ldq_idx, numLdqEntries), 0.U(numLdqEntries.W))).reduce(_ | _))
    val nj_v    = nj_q | fresh_q
    val nj    = (0 until numIssueSlots).map(i => nj_v(issue_slots(i).uop.ldq_idx)) ++ Seq.fill(nLanes)(true.B)
    val fl    = (0 until nC).map(k => req(k) && ld(k) && !nj(k))   // free loads
    val nl    = (0 until nC).map(k => req(k) && !ld(k))            // store / AMO / fence requests
    val nd    = (0 until nC).map(k => req(k) && !(ld(k) && nj(k))) // requests that are not dependent loads
    // (first, second) set elements, one-hot, and whether a second exists, from inclusive (>= 1, >= 2) prefix pairs
    def firstSecond(v: Seq[Bool]): (UInt, UInt, Bool) = {
      var p = v.map(b => (b, false.B)).toIndexedSeq
      var st = 1
      while (st < p.length) {
        val q = p
        p = (0 until q.length).map(i => if (i >= st) {
              val (a1, a2) = q(i - st); val (b1, b2) = q(i); (a1 || b1, a2 || b2 || (a1 && b1))
            } else q(i))
        st *= 2
      }
      val first  = VecInit(v.indices.map(i => v(i) && (if (i == 0) true.B else !p(i-1)._1))).asUInt
      val second = VecInit(v.indices.map(i => v(i) && (if (i == 0) false.B else p(i-1)._1 && !p(i-1)._2))).asUInt
      (first, second, p.last._2)
    }
    val reqPre = excPrefixOr(req)
    val pickA  = VecInit((0 until nC).map(k => req(k) && !reqPre(k))).asUInt
    val aFree  = (0 until nC).map(k => fl(k) && !reqPre(k)).reduce(_||_) // A is a free load
    val aNl    = (0 until nC).map(k => nl(k) && !reqPre(k)).reduce(_||_) // A is a store / AMO / fence request
    val (fl1, fl2, fl2v) = firstSecond(fl)
    val (_, req2, req2v) = firstSecond(req)
    val (_, nd2, nd2v)   = firstSecond(nd)
    val bFree  = Mux(aFree, fl2, fl1)                                     // the oldest free load other than A
    val bFreeV = Mux(aFree, fl2v, fl.reduce(_||_))
    // Fallback: the oldest other request that is not a dependent load behind an older store / AMO / fence request.
    // No request lies between A and the second request, so with A a load that is the second request; with A a store /
    // AMO / fence request, every later dependent load is behind it, so it is the second request that is not one (A is
    // the first of those). In parallel prefixes, instead of a prefix OR of the store requests feeding a second one.
    val bFb    = Mux(aNl, nd2, req2)
    val bFbV   = Mux(aNl, nd2v, req2v)
    val pickB  = Mux(bFreeV, bFree, bFb)
    val pickBV = bFreeV || bFbV
    val ldU    = VecInit(ld).asUInt
    val can0   = (io.fu_types(0) & FU_MEM) =/= 0.U
    val can1   = (io.fu_types(1) & FU_MEM) =/= 0.U
    val aHigh  = steerOn.B && io.load_port_hint && (pickA & ldU).orR
    val aPort1 = Mux(can0 && can1, aHigh, !can0)                          // steer preference with both, else the free one
    val aOk    = req.reduce(_||_) && (can0 || can1)
    val bOk    = pickBV && can0 && can1
    val g0 = Mux(aOk && !aPort1, pickA, 0.U(nC.W)) | Mux(bOk &&  aPort1, pickB, 0.U(nC.W))
    val g1 = Mux(aOk &&  aPort1, pickA, 0.U(nC.W)) | Mux(bOk && !aPort1, pickB, 0.U(nC.W))
    // the parent's per-port compatibility is (fu_code & fu_types(w)) =/= 0; an AGU port carries FU_MEM or nothing
    for (k <- 0 until nC; w <- 0 until 2) {
      assert(!req(k) || ((cand_uops(k).fu_code & io.fu_types(w)) =/= 0.U) === (if (w == 0) can0 else can1),
        "[issue] SafeLoadPick: an AGU port's compatibility differs from its FU_MEM availability")
    }
    Seq(g0, g1)
  }

  for (i <- 0 until numIssueSlots) {
    issue_slots(i).grant := false.B
    val slot_uop = issue_slots(i).uop
    // StoreDataPort-Split: a FU_STD request is not a chain candidate (it could not allocate an AGU port anyway)
    val chain_req = if (numStdIss > 0) requests(i) && !isStdReq(slot_uop.fu_code) else requests(i)
    val (sel, taken) = pickPorts(chain_req, slot_uop.fu_code,
                                 steerOn.B && io.load_port_hint && slot_uop.uses_ldq && !slot_uop.uses_stq)

    for (w <- 0 until numChainPorts) {
      // TimingPrefixSelect: the prefix grant (the chain's sel is its assert-only reference); SafeLoadPick: its picks
      val gsel = if (slpOn) slp_g(w)(i) else if (usePsel) psel(i)(w) else sel(w)
      if (usePsel) assert(psel(i)(w) === sel(w), "[issue] TimingPrefixSelect: slot grant differs from the chain")
      when (gsel) {
        issue_slots(i).grant := true.B
        io.iss_valids(w) := true.B
        if (!enableIssueMux1H) io.iss_uops(w) := issue_slots(i).uop
      }
      if (enableIssueMux1H) { m1h_sel(w) += gsel; m1h_uop(w) += issue_slots(i).uop }
      if (enableIqCredit) { vac_terms(w) += gsel && issue_slots(i).vacate_ok }
      if (fastWakeOn) { fw_terms(w) += gsel && fastWakes(issue_slots(i).uop) }
      port_issued(w) = taken(w)
    }
  }

  // StoreDataPort-Split: store-data port grants. Slot 0 is the oldest entry of this collapsing queue, so each
  // store-data port takes the lowest-index slot with a FU_STD request that its io.fu_types accepts and that no earlier
  // store-data port took. The chain above excludes exactly these requests (isStdReq), so a slot gets at most one grant,
  // and the dispatch-cycle pass below never uses these ports.
  if (numStdIss > 0) {
    var std_taken = Seq.fill(numIssueSlots)(false.B)
    for (w <- numChainPorts until issueWidth) {
      val std_reqs = (0 until numIssueSlots).map(i => requests(i) && isStdReq(issue_slots(i).uop.fu_code) &&
                                                      (issue_slots(i).uop.fu_code & io.fu_types(w)) =/= 0.U &&
                                                      !std_taken(i))
      val std_sel  = PriorityEncoderOH(std_reqs)
      for (i <- 0 until numIssueSlots) {
        when (std_sel(i)) {
          issue_slots(i).grant := true.B
          io.iss_valids(w) := true.B
          if (!enableIssueMux1H) io.iss_uops(w) := issue_slots(i).uop
        }
        if (enableIssueMux1H) { m1h_sel(w) += std_sel(i); m1h_uop(w) += issue_slots(i).uop }
        if (enableIqCredit) { vac_terms(w) += std_sel(i) && issue_slots(i).vacate_ok }
        if (fastWakeOn) { fw_terms(w) += std_sel(i) && fastWakes(issue_slots(i).uop) }
      }
      std_taken = (std_taken zip std_sel).map { case (t, s) => t || s }
      port_issued(w) = std_reqs.reduce(_||_)
    }
  }

  // FastIssue (dispatch-cycle issue, int / mem IQs): a uop arriving on a dispatch port whose operands are all ready
  // in the registered rename busy table (prs*_busy clear on the internal dis_uops copy; same-cycle wakeups never
  // count, so there is no wakeup -> select -> wakeup loop) is a select candidate in its dispatch cycle. DC
  // candidates are the youngest uops: they take only the ports still free after the whole slot scan, in dispatch-
  // slot order; can_allocate uses io.fu_types, so the divider-busy masks and pause_mem hold. Excluded (they take
  // the queue path): exceptions, fences, AMOs, unique uops, SFB branches and shadows, and JALRs (the jump unit
  // checks a JALR against its FTQ entry's successor, which may not exist yet right after fetch). An int store
  // (s_valid_2) qualifies only with address and data ready and then issues as one STA+STD uop. A DC uop is never
  // poisoned or speculative (iw_* bits clear). Its fast wakeup must not be undone by rename's re-busy of its pdst
  // in the same cycle: iss_dis_oh tells the core which dispatch slot each port issued (rename_stage.dis_fast_issued).
  // StoreDataPort-Split: DC never issues FU_STD (a DC store is an STAD, decoded FU_MEM; decode sets no FU_STD) and uses
  // only the AGU ports (pickPorts over numChainPorts), so a store-data port's iss_dis_oh stays 0.
  if (dcOn) {
    // TimingDispatchKill: the candidates select on the dispatch fire without the core's E-cycle redirect (xr_fire, late
    // through redirect_flush -> dis_stalls), which kills every lane at once, so it kills the grants after the chain
    // instead: a DC candidate takes only ports left by the slot scan, and the chain ends here.
    val dis_kill = if (enableDisLateKill) io.dis_late_kill else false.B
    // TimingDispatchCand: each lane's own kill (!dis_fire, which includes the E-cycle redirect) at the end
    val dis_kill_d = (0 until dispatchWidth).map(d => if (disCandOn) !io.dis_fire_late(d) else dis_kill)
    if (enableDisLateKill && !disCandOn) {
      for (d <- 0 until dispatchWidth) {
        assert(io.dis_uops(d).valid === (io.dis_early_valids(d) && !io.dis_late_kill),
          "[issue] TimingDispatchKill: dis_early_valids / dis_late_kill disagree with dis_uops.valid")
      }
    }
    for (d <- 0 until dispatchWidth) {
      val u = dis_uops(d)
      val dis_req = dc_req(d)
      val (sel, taken) = pickPorts(dis_req, u.fu_code, dc_hf(d))
      for (w <- 0 until numChainPorts) {
        // TimingPrefixSelect: the DC candidates are the prefix select's last positions (SafeLoadPick: its picks')
        val gsel = if (slpOn) slp_g(w)(numIssueSlots + d) else if (usePsel) psel(numIssueSlots + d)(w) else sel(w)
        if (usePsel) assert(gsel === sel(w), "[issue] TimingPrefixSelect: DC grant differs from the chain")
        // TimingDispatchKill: dis_granted stays unkilled: will_be_valid (above) also needs io.dis_uops(d).valid, which
        // the kill clears, so the slot-scan -> DC -> collapse path keeps the parent's gates; only the outputs take it
        when (gsel) {
          dis_granted(d)   := true.B
        }
        when (gsel && !dis_kill_d(d)) {
          io.iss_valids(w) := true.B
          if (!enableIssueMux1H) io.iss_uops(w) := u
          io.iss_dis_oh(w) := (1 << d).U(dispatchWidth.W)
        }
        if (enableIssueMux1H) { m1h_sel(w) += gsel; m1h_uop(w) += u } // the data needs no kill
        if (fastWakeOn) { fw_terms(w) += gsel && !dis_kill_d(d) && fastWakes(u) } // iss_valids' kill
        port_issued(w) = taken(w)
      }
    }
    io.dis_issued := VecInit((0 until dispatchWidth).map(d => dis_granted(d) && !dis_kill_d(d)))
  }

  // TimingIqCredit (timing): the dispatch credit (num_available > w, registered) by conservation instead of a saturating
  // popcount of every slot's late will_be_available: the collapse neither creates nor drops an entry, so next cycle's
  // free slots = free now + held grants confirming + slot grants that vacate - dispatching uops that enter. The first
  // two counts come from flops (and the registered spec_hit_miss); only the per-port vacate ORs (after the select) and
  // the four dispatch lanes are late. Equal to the parent's count (a lane that finds no slot is counted as entering,
  // which only lowers the credit; dispatch never sends one). 
  if (enableIqCredit) {
    val cap = 2 * dispatchWidth
    val cw  = log2Ceil(3 * cap + 1)
    def satAddC(a: UInt, b: UInt): UInt = { val s = a +& b; (Mux(s > cap.U, cap.U, s))(log2Ceil(cap + 1) - 1, 0) }
    def satCnt(bs: Seq[Bool]): UInt = {
      def red(xs: IndexedSeq[UInt]): UInt =
        if (xs.length == 1) xs.head else { val (lo, hi) = xs.splitAt(xs.length / 2); satAddC(red(lo), red(hi)) }
      red(bs.map(b => Mux(b, 1.U(log2Ceil(cap + 1).W), 0.U(log2Ceil(cap + 1).W))).toIndexedSeq)
    }
    val free_now = satCnt(issue_slots.map(s => !s.valid))                    // flops
    val n_conf   = satCnt(issue_slots.map(_.confirm))                        // flops + spec_hit_miss
    val n_vac    = PopCount((0 until issueWidth).map(w =>
                     if (vac_terms(w).nonEmpty) vac_terms(w).reduce(_||_) else false.B))
    val n_enter  = PopCount((0 until dispatchWidth).map(d =>
                     if (disCandOn) will_be_valid(numIssueSlots + d) && io.dis_fire_late(d)
                     else will_be_valid(numIssueSlots + d)))
    val avail_plus = (free_now +& n_conf) +& n_vac
    for (w <- 0 until dispatchWidth) {
      io.dis_uops(w).ready := RegNext(avail_plus > (n_enter +& w.U))
      // the parent's credit (num_available, above) as the simulation reference
      assert(io.dis_uops(w).ready === RegNext(num_available > w.U), "[issue] TimingIqCredit: credit differs from the slot count")
    }
  }

  // TimingFastWake: equal to the fast-wakeup valid of the issued uop (asserted here and in core.scala)
  if (fastWakeOn) {
    for (w <- 0 until issueWidth) {
      io.iss_fast_wake(w) := (if (fw_terms(w).nonEmpty) fw_terms(w).reduce(_||_) else false.B)
      assert(io.iss_fast_wake(w) === (io.iss_valids(w) && fastWakes(io.iss_uops(w))),
        "[issue] TimingFastWake: the grant-side fast wakeup differs from the issued uop's")
    }
  }

  // TimingIssueMux1H: the issued uop of each port (no grant: the defaults' register types; every other field is 0, as
  // NullMicroOp's are or don't-care)
  if (enableIssueMux1H) {
    for (w <- 0 until issueWidth) {
      if (m1h_sel(w).nonEmpty) {
        io.iss_uops(w) := Mux1H(m1h_sel(w).toSeq, m1h_uop(w).toSeq)
        when (!m1h_sel(w).reduce(_||_)) {
          io.iss_uops(w).lrs1_rtype := RT_X
          io.iss_uops(w).lrs2_rtype := RT_X
          io.iss_uops(w).dst_rtype  := RT_X
        }
      }
    }
  }
}
