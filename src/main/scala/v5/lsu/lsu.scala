//******************************************************************************
// Copyright (c) 2012 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// RISCV Out-of-Order Load/Store Unit
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// Load/Store Unit is made up of the Load Queue, the Store Queue (LDQ and STQ).
//
// Stores are sent to memory at (well, after) commit, loads are executed
// optimstically ASAP.  If a misspeculation was discovered, the pipeline is
// cleared. Loads put to sleep are retried.  If a LoadAddr and StoreAddr match,
// the Load can receive its data by forwarding data out of the Store Queue.
//
// Currently, loads are sent to memory immediately, and in parallel do an
// associative search of the STQ, on entering the LSU. If a hit on the STQ
// search, the memory request is killed on the next cycle, and if the STQ entry
// is valid, the store data is forwarded to the load (delayed to match the
// load-use delay to delay with the write-port structural hazard). If the store
// data is not present, or it's only a partial match (SB->LH), the load is put
// to sleep in the LDQ.
//
// Memory ordering violations are detected by stores at their addr-gen time by
// associatively searching the LDQ for newer loads that have been issued to
// memory.
//
// The store queue contains both speculated and committed stores.
//
// Only one port to memory... loads and stores have to fight for it, West Side
// Story style.
//
// TODO:
//    - Add predicting structure for ordering failures
//    - currently won't STD forward if DMEM is busy
//    - ability to turn off things if VM is disabled
//    - reconsider port count of the wakeup, retry stuff

package boom.v5.lsu

import chisel3._
import pmu.PMUScopeKey
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util.Str

import boom.v5.common._
import boom.v5.exu.{BrUpdateInfo, Exception, FuncUnitResp, CommitSignals, ExeUnitResp}
import boom.v5.util.{BoolToChar, AgePriorityEncoder, IsKilledByBranch, GetNewBrMask, WrapInc, WrapAdd, IsOlder, UpdateBrMask}

class LSUExeIO(implicit p: Parameters) extends BoomBundle()(p)
{
  // The "resp" of the maddrcalc is really a "req" to the LSU
  val req       = Flipped(new ValidIO(new FuncUnitResp(xLen)))
  // Send load data to regfiles
  val iresp    = new DecoupledIO(new boom.v5.exu.ExeUnitResp(xLen))
  val fresp    = new DecoupledIO(new boom.v5.exu.ExeUnitResp(xLen+1)) // TODO: Should this be fLen?
}

class BoomDCacheReq(implicit p: Parameters) extends BoomBundle()(p)
  with HasBoomUOP
{
  val addr  = UInt(coreMaxAddrBits.W)
  val data  = Bits(coreDataBits.W)
  val is_hella = Bool() // Is this the hellacache req? If so this is not tracked in LDQ or STQ
}

class BoomDCacheResp(implicit p: Parameters) extends BoomBundle()(p)
  with HasBoomUOP
{
  val data = Bits(coreDataBits.W)
  val is_hella = Bool()
}

class LSUDMemIO(implicit p: Parameters, edge: TLEdgeOut) extends BoomBundle()(p)
{
  // In LSU's dmem stage, send the request
  val req         = new DecoupledIO(Vec(memWidth, Valid(new BoomDCacheReq)))
  // In LSU's LCAM search stage, kill if order fail (or forwarding possible)
  val s1_kill     = Output(Vec(memWidth, Bool()))
  // Get a request any cycle
  val resp        = Flipped(Vec(memWidth, new ValidIO(new BoomDCacheResp)))
  // TimingRawWake: each response lane's valid before the D-cache's branch-kill / exception filter (resp(w).valid is it
  // after the filter); the LSU's early load-response wakeup is formed from it
  val resp_wake   = Input(Vec(memWidth, Bool()))
  // In our response stage, if we get a nack, we need to reexecute
  val nack        = Flipped(Vec(memWidth, new ValidIO(new BoomDCacheReq)))

  val brupdate       = Output(new BrUpdateInfo)
  val exception    = Output(Bool())
  val rob_pnr_idx  = Output(UInt(robAddrSz.W))
  val rob_head_idx = Output(UInt(robAddrSz.W))

  val release = Flipped(new DecoupledIO(new TLBundleC(edge.bundle)))

  // Clears prefetching MSHRs
  val force_order  = Output(Bool())
  val ordered     = Input(Bool())

  val perf = Input(new Bundle {
    val acquire = Bool()
    val release = Bool()
    val acquireLoad  = Bool() // demand Acquire for read permission (NtoB)
    val acquireStore = Bool() // demand Acquire for write permission (NtoT/BtoT)
    val accesses     = UInt(4.W) // LSU requests resolved this cycle (hit or accepted miss; not nacked)
  })

  val refill_in_flight = Input(Bool())
}

class LSUCoreIO(implicit p: Parameters) extends BoomBundle()(p)
{
  val exe = Vec(memWidth, new LSUExeIO)

  val dis_uops    = Flipped(Vec(coreWidth, Valid(new MicroOp)))
  val dis_uops_valid_early = Input(Vec(coreWidth, Bool()))
  val dis_ldq_idx = Output(Vec(coreWidth, UInt(ldqAddrSz.W)))
  val dis_stq_idx = Output(Vec(coreWidth, UInt(stqAddrSz.W)))

  val ldq_full    = Output(Vec(coreWidth, Bool()))
  val stq_full    = Output(Vec(coreWidth, Bool()))

  val fp_stdata   = Flipped(Decoupled(new ExeUnitResp(fLen)))
  // StoreDataPort-Split: integer store data (uopSTD) from the store-data units, in their execute cycle
  val int_stdata  = Input(Vec(numStdPorts, Valid(new ExeUnitResp(xLen))))

  val commit      = Input(new CommitSignals)
  val commit_load_at_rob_head = Input(Bool())

  // Stores clear busy bit when stdata is received
  // memWidth for int, 1 for fp (to avoid back-pressure fpstdat), numStdPorts for the store-data ports (StoreDataPort-Split)
  val clr_bsy         = Output(Vec(memWidth + 1 + numStdPorts, Valid(UInt(robAddrSz.W))))

  // Speculatively safe load (barring memory ordering failure)
  val clr_unsafe      = Output(Vec(memWidth, Valid(UInt(robAddrSz.W))))

  // Tell the DCache to clear prefetches/speculating misses
  val fence_dmem   = Input(Bool())

  // Speculatively tell the IQs that we'll get load data back next cycle
  val spec_ld_wakeup = Output(Vec(memWidth, Valid(UInt(maxPregSz.W))))
  // Final successful integer load tags, one cycle before the registered data response.
  val confirmed_ld_wakeup = Output(Vec(memWidth, Valid(UInt(maxPregSz.W))))
  // Tell the IQs that the load we speculated last cycle was misspeculated
  val ld_miss      = Output(Bool())

  // FastIssue: the store-drain hint for the mem IQ's load port order
  val stq_drain_hint    = Output(Bool())
  // SafeLoadPick: each LDQ entry's no_jump bit (registers), for the mem IQ's second AGU pick
  val ldq_no_jump       = Output(UInt(numLdqEntries.W))
  // RefireSlot: one-cycle request that the mem IQ not issue on the AGU port of LSU pipe memWidth-1
  val refire_hold       = Output(Bool())

  // SpecHitWake: s1 announce of each pipe's first-try integer load predicted to hit (its pdst), and, registered at
  // writeback (load issue + 5), the pipes whose announced load gave no s2 response (one bit per mem pipe)
  val spec_hit_wakeup = Output(Vec(memWidth, Valid(UInt(maxPregSz.W))))
  val spec_hit_miss   = Output(UInt(memWidth.W))

  val brupdate       = Input(new BrUpdateInfo)
  val rob_pnr_idx  = Input(UInt(robAddrSz.W))
  val rob_head_idx = Input(UInt(robAddrSz.W))
  val exception    = Input(Bool())

  val fencei_rdy  = Output(Bool())

  val lxcpt       = Output(Valid(new Exception))

  val tsc_reg     = Input(UInt())

  val perf        = Output(new Bundle {
    val acquire = Bool()
    val release = Bool()
    val acquireLoad  = Bool()
    val acquireStore = Bool()
    val dcacheAccesses = UInt(4.W)
    val tlbMiss = Bool()
    val stldForwardStall = UInt(xLen.W)
    val stldForwardSuccess = UInt(xLen.W)
    val stldForwardWakeupRetry = UInt(xLen.W)
    val stldBlockLoadWakeup = UInt(xLen.W)
    val loadOrderingFailure = UInt(xLen.W)
    val loadNackRetry = UInt(xLen.W)
  })

  val refill_in_flight = Output(Bool())
}

class LSUIO(implicit p: Parameters, edge: TLEdgeOut) extends BoomBundle()(p)
{
  val ptw   = new rocket.TLBPTWIO
  // TimingFwdRetryReg: the PTW's response to this requestor in the next cycle (valid, VPN), a cycle ahead
  val ptw_resp_next = Input(Valid(UInt(vpnBits.W)))
  val core  = new LSUCoreIO
  val dmem  = new LSUDMemIO

  val hellacache = Flipped(new freechips.rocketchip.rocket.HellaCacheIO)
}

class LDQEntry(implicit p: Parameters) extends BoomBundle()(p)
    with HasBoomUOP
{
  val addr                = Valid(UInt(coreMaxAddrBits.W))
  val addr_is_virtual     = Bool() // Virtual address, we got a TLB miss
  val addr_is_uncacheable = Bool() // Uncacheable, wait until head of ROB to execute

  val executed            = Bool() // load sent to memory, reset by NACKs
  val succeeded           = Bool()
  val order_fail          = Bool()
  val observed            = Bool()

  val st_dep_mask         = UInt(numStqEntries.W) // list of stores older than us
  val youngest_stq_idx    = UInt(stqAddrSz.W) // index of the oldest store younger than us

  val forward_std_val     = Bool()
  val forward_stq_idx     = UInt(stqAddrSz.W) // Which store did we get the store-load forward from?

  // OrderGuard2: the load sleeps (no LDQ wakeup, no dcache access) while the older store wait_st_idx is still in its
  // st_dep_mask without a translated address (an untranslated-store guard hit, or a store-set prediction)
  val wait_st_valid       = Bool()
  val wait_st_idx         = UInt(stqAddrSz.W)

  // ReplayWake: fwd_wait: at its last s1 search the load's youngest matching older store (fwd_wait_idx) had no data;
  // it sleeps (no LDQ wakeup) until that store's data is written, then re-fires first. Clears at enqueue.
  val fwd_wait            = Bool()
  val fwd_wait_idx        = UInt(stqAddrSz.W)

  // DTLBMissQueue: the address is virtual and its translation is pending in DTLB PTQ entry tlb_wait_idx (tlb_wait), or
  // the PTQ was full at the miss (tlb_wait_full, waits for any completion); no retry until then. Clear at enqueue.
  val tlb_wait            = Bool()
  val tlb_wait_idx        = UInt(dtlbPtqIdxBits.W)
  val tlb_wait_full       = Bool()

  // SpecHitWake (hit filter): the load PC's counter index, computed at enqueue
  val shw_idx             = UInt(shwIdxBits.W)

  // RefireSlot: this load has had its one pipe-1 hold, or was nacked by the D-cache (no hold). Clears at enqueue.
  val hold_used           = Bool()
  val no_jump             = Bool() // SafeLoadPick: predicted to depend on an older store (mem IQ pick B keeps it behind them)

  val debug_wb_data       = UInt(xLen.W)
}

class STQEntry(implicit p: Parameters) extends BoomBundle()(p)
   with HasBoomUOP
{
  val addr                = Valid(UInt(coreMaxAddrBits.W))
  val addr_is_virtual     = Bool() // Virtual address, we got a TLB miss
  val data                = Valid(UInt(xLen.W))

  val committed           = Bool() // committed by ROB
  val succeeded           = Bool() // D$ has ack'd this, we don't need to maintain this anymore

  // OrderGuard2 (fast STA retry): this untranslated store's last STA retry missed the DTLB; it waits for an idle
  // walker (miss_rdy) like every store did before, until the next DTLB refill clears the bit
  val tlb_retry_wait      = Bool()

  // DTLBMissQueue: as in LDQEntry (unused with the PTQ off)
  val tlb_wait            = Bool()
  val tlb_wait_idx        = UInt(dtlbPtqIdxBits.W)
  val tlb_wait_full       = Bool()

  // LSQRelief (B, store-pair commit): the translated address is uncacheable (recorded at STA translation); pair_tail:
  // this store went to the D-cache in its older neighbour's request, whose response sets succeeded here too
  val addr_is_uncacheable = Bool()
  val pair_tail           = Bool()

  val debug_wb_data       = UInt(xLen.W)
}

class LSU(implicit p: Parameters, edge: TLEdgeOut) extends BoomModule()(p)
  with rocket.HasL1HellaCacheParameters
{
  val io = IO(new LSUIO)
  io.hellacache := DontCare


  val ldq = Reg(Vec(numLdqEntries, Valid(new LDQEntry)))
  val stq = Reg(Vec(numStqEntries, Valid(new STQEntry)))



  val ldq_head         = Reg(UInt(ldqAddrSz.W))
  val ldq_tail         = Reg(UInt(ldqAddrSz.W))
  val stq_head         = Reg(UInt(stqAddrSz.W)) // point to next store to clear from STQ (i.e., send to memory)
  val stq_tail         = Reg(UInt(stqAddrSz.W))
  val stq_commit_head  = Reg(UInt(stqAddrSz.W)) // point to next store to commit
  val stq_execute_head = Reg(UInt(stqAddrSz.W)) // point to next store to execute


  // If we got a mispredict, the tail will be misaligned for 1 extra cycle
  assert (io.core.brupdate.b2.mispredict ||
          stq(stq_execute_head).valid ||
          stq_head === stq_execute_head ||
          stq_tail === stq_execute_head,
            "stq_execute_head got off track.")

  val h_ready :: h_s1 :: h_s2 :: h_s2_nack :: h_wait :: h_replay :: h_dead :: Nil = Enum(7)
  // s1 : do TLB, if success and not killed, fire request go to h_s2
  //      store s1_data to register
  //      if tlb miss, go to s2_nack
  //      if don't get TLB, go to s2_nack
  //      store tlb xcpt
  // s2 : If kill, go to dead
  //      If tlb xcpt, send tlb xcpt, go to dead
  // s2_nack : send nack, go to dead
  // wait : wait for response, if nack, go to replay
  // replay : refire request, use already translated address
  // dead : wait for response, ignore it
  val hella_state           = RegInit(h_ready)
  val hella_req             = Reg(new rocket.HellaCacheReq)
  val hella_data            = Reg(new rocket.HellaCacheWriteData)
  val hella_paddr           = Reg(UInt(paddrBits.W))
  val hella_xcpt            = Reg(new rocket.HellaCacheExceptions)
  // ParallelWalk: with PTW leaf slots the hella port keeps nHellaCtx contexts (one per walker port), so a PTE read
  // waiting on an L1D miss no longer blocks the next one; hella_state / hella_req / ... above are the single context
  // otherwise. At most one context is in h_s1 and one in h_s2 / h_s2_nack (the arbiter issues one request per cycle):
  // hc_s1 / hc_s2. A context's dmem requests carry its index in uop.ldq_idx (a hella uop is otherwise NullMicroOp; the
  // D-cache returns the uop on hits, MSHR responses and nacks), which routes its response or nack back.
  val multiHella   = ptwLeafSlots > 0
  val nHc          = if (multiHella) nHellaCtx else 1
  val hc_state     = RegInit(VecInit(Seq.fill(nHc)(h_ready)))
  val hc_req       = Reg(Vec(nHc, new rocket.HellaCacheReq))
  val hc_data      = Reg(Vec(nHc, new rocket.HellaCacheWriteData))
  val hc_paddr     = Reg(Vec(nHc, UInt(paddrBits.W)))
  val hc_xcpt      = Reg(Vec(nHc, new rocket.HellaCacheExceptions))
  val hc_s1        = RegInit(0.U(log2Ceil(nHc max 2).W))
  val hc_s2        = RegNext(hc_s1)
  val hc_rp_vec    = VecInit(hc_state.map(_ === h_replay))
  val hc_rp        = PriorityEncoder(hc_rp_vec) // the replaying context (lowest)
  // the request the incoming (s1) and the replay paths fire, in either mode
  val hella_s1_req   = if (multiHella) hc_req(hc_s1) else hella_req
  val hella_rp_req   = if (multiHella) hc_req(hc_rp) else hella_req
  val hella_rp_data  = if (multiHella) hc_data(hc_rp) else hella_data
  val hella_rp_paddr = if (multiHella) hc_paddr(hc_rp) else hella_paddr


  val dtlb = Module(new NBDTLB(
    instruction = false, lgMaxSize = log2Ceil(coreDataBytes), rocket.TLBConfig(
      nSets = dcacheParams.nTLBSets,
      nWays = dcacheParams.nTLBWays,
      nSectors = dcacheParams.nTLBBasePageSectors,
      nSuperpageEntries = dcacheParams.nTLBSuperpages)))

  io.ptw <> dtlb.io.ptw
  dtlb.io.ptw_resp_next := io.ptw_resp_next
  // Elaboration log of this iteration's LSU-side designs (the debugger can check they are active in the sbt log)
  println(s"[LSU] LDQ/STQ ${numLdqEntries}/${numStqEntries}; DTLBMissQueue: " +
    (if (dtlbPtqEntries > 0 && usingVM) s"${dtlbPtqEntries}-entry PTQ, refill bypass ${enableDTLBRefillBypass}" else "off") +
    s"; LSQRelief: store pairs ${enableStorePair}, drain priority " +
    (if (enableDrainPriority) s"at >= ${drainPriorityThreshold} STQ entries" else "off") +
    s"; StoreDataPort-Split: ${numStdPorts} store-data port(s)" +
    s"; RefireSlot ${enableRefireSlot} (depth ${refireSlotDepth})")
  io.core.perf.tlbMiss := io.ptw.req.fire
  if (usingPMU) {
    val registry = p(PMUScopeKey).get
    registry.register("lsu.dtlb_walk_requests", io.ptw.req.fire, unit = "requests",
      description = "Accepted data-side PTW requests, including speculative translations")
  }
  io.core.perf.acquire := io.dmem.perf.acquire
  io.core.perf.release := io.dmem.perf.release
  io.core.perf.acquireLoad  := io.dmem.perf.acquireLoad
  io.core.perf.acquireStore := io.dmem.perf.acquireStore
  io.core.perf.dcacheAccesses := io.dmem.perf.accesses
  io.core.refill_in_flight := io.dmem.refill_in_flight
  val perfStldForwardStall = WireDefault(0.U(xLen.W))
  val perfStldForwardSuccess = WireDefault(0.U(xLen.W))
  val perfStldForwardWakeupRetry = WireDefault(0.U(xLen.W))
  val perfStldBlockLoadWakeup = WireDefault(0.U(xLen.W))
  val perfLoadOrderingFailure = WireDefault(0.U(xLen.W))
  val perfLoadNackRetry = WireDefault(0.U(xLen.W))
  io.core.perf.stldForwardStall := perfStldForwardStall
  io.core.perf.stldForwardSuccess := perfStldForwardSuccess
  io.core.perf.stldForwardWakeupRetry := perfStldForwardWakeupRetry
  io.core.perf.stldBlockLoadWakeup := perfStldBlockLoadWakeup
  io.core.perf.loadOrderingFailure := perfLoadOrderingFailure
  io.core.perf.loadNackRetry := perfLoadNackRetry



  val clear_store     = WireInit(false.B)
  val live_store_mask = RegInit(0.U(numStqEntries.W))
  var next_live_store_mask = Mux(clear_store, live_store_mask & ~(1.U << stq_head),
                                              live_store_mask)


  def widthMap[T <: Data](f: Int => T) = VecInit((0 until memWidth).map(f))


  //-------------------------------------------------------------
  // OrderGuard2: sleeping loads and store sets
  //-------------------------------------------------------------
  // A load sleeps (it is skipped by the LDQ wakeup and sends nothing to the dcache) while its wait_st_idx store is
  // still older than it (st_dep_mask; the bit clears when the store drains) and has no translated address. The
  // wait comes from the untranslated-store guard (the load's STQ search hit an older store whose address is still
  // virtual) or from a store-set prediction at dispatch. The ordering checks and the refetch flush are unchanged
  // (the correctness backstop): loads only wait, never skip a check.
  val stq_unresolved = VecInit((0 until numStqEntries).map(i =>
    !stq(i).bits.addr.valid || stq(i).bits.addr_is_virtual)).asUInt
  def ldWaiting(e: LDQEntry): Bool =
    if (enableUntranslatedStoreGuard || enableStoreSets) e.wait_st_valid && (e.st_dep_mask & stq_unresolved)(e.wait_st_idx)
    else false.B

  // ReplayWake (B, FwdWake): a load whose youngest matching older store had no data at its s1 search sleeps on that
  // store (fwd_wait) while the store is still older than it (st_dep_mask; the bit clears when the store drains) and its
  // data is not valid and not being written this cycle (stq_data_wen). It then re-fires ahead of the oldest-first
  // choice. The store's data producer is older than the store, which is older than the load, so the sleep always
  // ends; a branch that kills the store kills the load too. (Merge: without SpecLoadWakeup there is no STD-issue hint.)
  val stq_data_wen = WireInit(VecInit(Seq.fill(numStqEntries)(false.B))) // set where the STQ data is written
  def fwdWaiting(e: LDQEntry): Bool =
    if (!enableFwdWake) false.B
    else e.fwd_wait && e.st_dep_mask(e.fwd_wait_idx) && !stq(e.fwd_wait_idx).bits.data.valid &&
         !stq_data_wen(e.fwd_wait_idx)
  // TimingWakeSel: this cycle's STQ data writes for the LDQ selections, from the incoming ops' can_fire (an incoming
  // op always fires: the exe_req assert below, so these are stq_data_wen's sources) instead of lsu_sched's will_fire
  // chain, compared with the sleeping load's store index directly (driven below the can_fire definitions)
  val stdw_srcs = WireInit(VecInit(Seq.fill(memWidth + 1 + numStdPorts)(0.U.asTypeOf(Valid(UInt(stqAddrSz.W))))))
  def fwdWaitingSel(e: LDQEntry): Bool =
    if (!enableFwdWake) false.B
    else if (!enableWakeSelEarly) fwdWaiting(e)
    else e.fwd_wait && e.st_dep_mask(e.fwd_wait_idx) && !stq(e.fwd_wait_idx).bits.data.valid &&
         !stdw_srcs.map(d => d.valid && d.bits === e.fwd_wait_idx).reduce(_||_)

  // Store sets (Chrysos & Emer): the SSIT maps a load or store PC to a store-set ID, the LFST maps an ID to the STQ
  // index of the set's last dispatched store. Trained on store->load ordering failures (below).
  // SpecHitWake (hit filter): a load PC's 2-bit counter index
  def shwIdx(pc: UInt): UInt = (pc >> 1)(shwIdxBits-1, 0) ^ (pc >> (1 + shwIdxBits))(shwIdxBits-1, 0)
  val ssitIdxBits = log2Ceil(ssitEntries)
  val ssidBits    = log2Ceil(numStoreSets)
  def ssitIdx(pc: UInt): UInt = (pc >> 1)(ssitIdxBits-1, 0) ^ (pc >> (1 + ssitIdxBits))(ssitIdxBits-1, 0)
  val ssit_valid  = RegInit(0.U(ssitEntries.W))
  val ssit_id     = Reg(Vec(ssitEntries, UInt(ssidBits.W)))
  val lfst        = RegInit(VecInit(Seq.fill(numStoreSets)(0.U.asTypeOf(Valid(UInt(stqAddrSz.W))))))
  // SafeLoadPick (issue): a load PC's 2-bit load-store dependence counter at the SSIT's hash (folded to
  // safeLoadPickEntries). At dispatch a load's no_jump = counter >= 2 or its store-set wait (wait_st_valid's term);
  // trained a cycle after each IQ-fired load's STQ search (+2 on an overlapping older store or a store-set sleep, -1
  // otherwise), set to 3 on a store->load ordering failure, cleared with the SSIT valid bits.
  val ldpIdxBits = log2Ceil(safeLoadPickEntries)
  def ldpIdx(pc: UInt): UInt = {
    val h = ssitIdx(pc)
    (0 until (ssitIdxBits + ldpIdxBits - 1) / ldpIdxBits).map(k =>
      (h >> (k * ldpIdxBits)).pad(ldpIdxBits)(ldpIdxBits - 1, 0)).reduce(_ ^ _)
  }
  val ldp_ctr = if (enableSafeLoadPick) Some(RegInit(VecInit(Seq.fill(safeLoadPickEntries)(0.U(2.W))))) else None


  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Enqueue new entries
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // This is a newer store than existing loads, so clear the bit in all the store dependency masks
  for (i <- 0 until numLdqEntries)
  {
    when (clear_store)
    {
      ldq(i).bits.st_dep_mask := ldq(i).bits.st_dep_mask & ~(1.U << stq_head)
    }
  }

  // Decode stage
  var ld_enq_idx = ldq_tail
  var st_enq_idx = stq_tail
  // Speculative enqueue indices for the queue-full check ONLY, driven by the
  // early (pre-stall) dispatch valids instead of dis_fire. This breaks the
  // coreWidth-long core<->LSU serial chain (dis_fire -> enq_idx -> full ->
  // dis_stall -> dis_fire). Correct because dispatch is all-or-nothing prefix:
  // ldq/stq_full(w) only changes fire(w) when no earlier slot stalled, in which
  // case the early valids equal dis_fire on the firing prefix.
  var ld_full_idx = ldq_tail
  var st_full_idx = stq_tail

  val stq_nonempty = (0 until numStqEntries).map{ i => stq(i).valid }.reduce(_||_) =/= 0.U

  var ldq_full = Bool()
  var stq_full = Bool()

  // OrderGuard2 (store sets): the LFST as seen by each dispatch slot (stores in earlier slots of the group included)
  var lfst_view: Vec[Valid[UInt]] = lfst
  // TimingLsuDisEarly (timing): each slot's queue indices, store mask and LFST view advance on the older slots'
  // pre-stall valids (dis_uops_valid_early), as ld_full_idx does: dispatch fires a prefix, so a firing slot's older
  // valid slots all fire with it and the views are equal, and a slot that does not fire writes nothing. dis_fire (late
  // through the E-cycle redirect, xr_fire) then only enables the slot's own writes. The queue tails, the live store
  // mask and the LFST keep dispatched (dis_fire) chains (*_d).
  var ld_enq_idx_d = ldq_tail
  var st_enq_idx_d = stq_tail
  var next_live_store_mask_d = next_live_store_mask
  var lfst_view_d: Vec[Valid[UInt]] = lfst

  for (w <- 0 until coreWidth)
  {
    ldq_full = WrapInc(ld_full_idx, numLdqEntries) === ldq_head
    io.core.ldq_full(w)    := ldq_full
    io.core.dis_ldq_idx(w) := ld_enq_idx

    stq_full = WrapInc(st_full_idx, numStqEntries) === stq_head
    io.core.stq_full(w)    := stq_full
    io.core.dis_stq_idx(w) := st_enq_idx

    val dis_ld_val = io.core.dis_uops(w).valid && io.core.dis_uops(w).bits.uses_ldq && !io.core.dis_uops(w).bits.exception
    val dis_st_val = io.core.dis_uops(w).valid && io.core.dis_uops(w).bits.uses_stq && !io.core.dis_uops(w).bits.exception
    val dis_ld_val_early = io.core.dis_uops_valid_early(w) && io.core.dis_uops(w).bits.uses_ldq && !io.core.dis_uops(w).bits.exception
    val dis_st_val_early = io.core.dis_uops_valid_early(w) && io.core.dis_uops(w).bits.uses_stq && !io.core.dis_uops(w).bits.exception
    // TimingLsuDisEarly: the valids this slot's successors' views advance on
    val dis_ld_adv = if (enableTimingLsuDisEarly) dis_ld_val_early else dis_ld_val
    val dis_st_adv = if (enableTimingLsuDisEarly) dis_st_val_early else dis_st_val
    // OrderGuard2 (store sets): the dispatching uop's store set and the set's last dispatched store
    val ss_idx  = ssitIdx(io.core.dis_uops(w).bits.debug_pc)
    val ss_hit  = enableStoreSets.B && ssit_valid(ss_idx)
    val ss_id   = ssit_id(ss_idx)
    val ss_lfst = lfst_view(ss_id)
    // TimingSsWaitLfst (timing): the wait without the next_live_store_mask read (stq_head -> drain / shift -> 64:1 select
    // by ss_lfst.bits). A valid LFST entry names a live store: the LFST drops an entry when its store drains, is
    // branch-killed (both with the live mask's own clears) or on any exception (the live mask keeps committed stores
    // then), and an entry from an earlier slot of this group is that slot's tail index, live by construction and never
    // stq_head while clear_store (the head is then valid, and dispatch keeps an entry free). So the live bit is only
    // missing for the store draining this cycle. Same value for every firing load (assert).
    val ss_wait = if (enableTimingSsWaitLfst) ss_hit && ss_lfst.valid && !(clear_store && ss_lfst.bits === stq_head)
                  else ss_hit && ss_lfst.valid && next_live_store_mask(ss_lfst.bits)
    if (enableTimingSsWaitLfst) {
      assert(!(dis_ld_val && ss_hit && ss_lfst.valid) ||
             (next_live_store_mask(ss_lfst.bits) === !(clear_store && ss_lfst.bits === stq_head)),
             "[lsu] TimingSsWaitLfst: a valid LFST entry must name a live store")
    }
    when (dis_ld_val)
    {
      ldq(ld_enq_idx).valid                := true.B
      ldq(ld_enq_idx).bits.uop             := io.core.dis_uops(w).bits
      ldq(ld_enq_idx).bits.youngest_stq_idx  := st_enq_idx
      ldq(ld_enq_idx).bits.st_dep_mask     := next_live_store_mask

      ldq(ld_enq_idx).bits.addr.valid      := false.B
      ldq(ld_enq_idx).bits.shw_idx         := shwIdx(io.core.dis_uops(w).bits.debug_pc) // SpecHitWake
      ldq(ld_enq_idx).bits.executed        := false.B
      ldq(ld_enq_idx).bits.succeeded       := false.B
      ldq(ld_enq_idx).bits.order_fail      := false.B
      ldq(ld_enq_idx).bits.observed        := false.B
      ldq(ld_enq_idx).bits.forward_std_val := false.B
      // OrderGuard2 (store sets): a load of a trained set waits on the set's last store if it is still in flight
      ldq(ld_enq_idx).bits.wait_st_valid   := ss_wait
      // SafeLoadPick: a predicted dependent load, or one waiting on its store-set store
      ldq(ld_enq_idx).bits.no_jump         := (if (enableSafeLoadPick)
                                                 ldp_ctr.get(ldpIdx(io.core.dis_uops(w).bits.debug_pc))(1) || ss_wait
                                               else false.B)
      ldq(ld_enq_idx).bits.wait_st_idx     := ss_lfst.bits
      ldq(ld_enq_idx).bits.fwd_wait        := false.B // ReplayWake
      ldq(ld_enq_idx).bits.tlb_wait        := false.B // DTLBMissQueue
      ldq(ld_enq_idx).bits.tlb_wait_full   := false.B
      ldq(ld_enq_idx).bits.hold_used       := false.B // RefireSlot

      assert (ld_enq_idx === io.core.dis_uops(w).bits.ldq_idx, "[lsu] mismatch enq load tag.")
      assert (!ldq(ld_enq_idx).valid, "[lsu] Enqueuing uop is overwriting ldq entries")
    }
      .elsewhen (dis_st_val)
    {
      stq(st_enq_idx).valid           := true.B
      stq(st_enq_idx).bits.uop        := io.core.dis_uops(w).bits
      stq(st_enq_idx).bits.addr.valid := false.B
      stq(st_enq_idx).bits.data.valid := false.B
      stq(st_enq_idx).bits.committed  := false.B
      stq(st_enq_idx).bits.succeeded  := false.B
      stq(st_enq_idx).bits.tlb_retry_wait := false.B // OrderGuard2
      stq(st_enq_idx).bits.tlb_wait       := false.B // DTLBMissQueue
      stq(st_enq_idx).bits.tlb_wait_full  := false.B
      stq(st_enq_idx).bits.addr_is_uncacheable := false.B // LSQRelief
      stq(st_enq_idx).bits.pair_tail      := false.B

      assert (st_enq_idx === io.core.dis_uops(w).bits.stq_idx, "[lsu] mismatch enq store tag.")
      assert (!stq(st_enq_idx).valid, "[lsu] Enqueuing uop is overwriting stq entries")
    }

    // OrderGuard2 (store sets): a store of a trained set becomes its set's last store (not fences or AMOs)
    val ss_st_write = dis_st_adv && ss_hit && !io.core.dis_uops(w).bits.is_fence && !io.core.dis_uops(w).bits.is_amo
    val ss_new      = Wire(Valid(UInt(stqAddrSz.W)))
    ss_new.valid   := true.B
    ss_new.bits    := st_enq_idx
    lfst_view = VecInit((0 until numStoreSets).map(k => Mux(ss_st_write && ss_id === k.U, ss_new, lfst_view(k))))
    if (enableTimingLsuDisEarly) {
      // TimingLsuDisEarly: the dispatched chains (a firing slot's st_enq_idx / ld_enq_idx are its dispatched ones)
      val ss_st_write_d = dis_st_val && ss_hit && !io.core.dis_uops(w).bits.is_fence && !io.core.dis_uops(w).bits.is_amo
      lfst_view_d = VecInit((0 until numStoreSets).map(k => Mux(ss_st_write_d && ss_id === k.U, ss_new, lfst_view_d(k))))
      ld_enq_idx_d = Mux(dis_ld_val, WrapInc(ld_enq_idx, numLdqEntries), ld_enq_idx_d)
      next_live_store_mask_d = Mux(dis_st_val, next_live_store_mask_d | (1.U << st_enq_idx), next_live_store_mask_d)
      st_enq_idx_d = Mux(dis_st_val, WrapInc(st_enq_idx, numStqEntries), st_enq_idx_d)
    }

    ld_enq_idx = Mux(dis_ld_adv, WrapInc(ld_enq_idx, numLdqEntries),
                                 ld_enq_idx)

    next_live_store_mask = Mux(dis_st_adv, next_live_store_mask | (1.U << st_enq_idx),
                                           next_live_store_mask)
    st_enq_idx = Mux(dis_st_adv, WrapInc(st_enq_idx, numStqEntries),
                                 st_enq_idx)

    assert(!(dis_ld_val && dis_st_val), "A UOP is trying to go into both the LDQ and the STQ")

    ld_full_idx = Mux(dis_ld_val_early, WrapInc(ld_full_idx, numLdqEntries), ld_full_idx)
    st_full_idx = Mux(dis_st_val_early, WrapInc(st_full_idx, numStqEntries), st_full_idx)
  }

  // TimingLsuDisEarly: the tails, the live store mask (below) and the LFST from the dispatched chains
  val st_enq_idx_disp       = if (enableTimingLsuDisEarly) st_enq_idx_d else st_enq_idx
  val next_live_store_disp  = if (enableTimingLsuDisEarly) next_live_store_mask_d else next_live_store_mask
  ldq_tail := (if (enableTimingLsuDisEarly) ld_enq_idx_d else ld_enq_idx)
  stq_tail := st_enq_idx_disp
  val lfst_dispatched = if (enableTimingLsuDisEarly) lfst_view_d else lfst_view // OrderGuard2: registered (with drain /
                                                                                 // branch-kill invalidations) at the end

  io.dmem.force_order   := io.core.fence_dmem
  io.core.fencei_rdy    := !stq_nonempty && io.dmem.ordered


  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Execute stage (access TLB, send requests to Memory)
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // We can only report 1 exception per cycle.
  // Just be sure to report the youngest one
  val mem_xcpt_valid  = Wire(Bool())
  val mem_xcpt_cause  = Wire(UInt())
  val mem_xcpt_uop    = Wire(new MicroOp)
  val mem_xcpt_vaddr  = Wire(UInt())


  //---------------------------------------
  // Can-fire logic and wakeup/retry select
  //
  // First we determine what operations are waiting to execute.
  // These are the "can_fire"/"will_fire" signals

  val will_fire_load_incoming  = Wire(Vec(memWidth, Bool()))
  val will_fire_stad_incoming  = Wire(Vec(memWidth, Bool()))
  val will_fire_sta_incoming   = Wire(Vec(memWidth, Bool()))
  val will_fire_std_incoming   = Wire(Vec(memWidth, Bool()))
  val will_fire_sfence         = Wire(Vec(memWidth, Bool()))
  val will_fire_hella_incoming = Wire(Vec(memWidth, Bool()))
  val will_fire_hella_wakeup   = Wire(Vec(memWidth, Bool()))
  val will_fire_release        = Wire(Vec(memWidth, Bool()))
  val will_fire_load_retry     = Wire(Vec(memWidth, Bool()))
  val will_fire_sta_retry      = Wire(Vec(memWidth, Bool()))
  val will_fire_store_commit   = Wire(Vec(memWidth, Bool()))
  val will_fire_load_wakeup    = Wire(Vec(memWidth, Bool()))

  val exe_req = WireInit(VecInit(io.core.exe.map(_.req)))
  // Sfence goes through all pipes
  for (i <- 0 until memWidth) {
    when (io.core.exe(i).req.bits.sfence.valid) {
      exe_req := VecInit(Seq.fill(memWidth) { io.core.exe(i).req })
    }
  }

  // -------------------------------
  // Assorted signals for scheduling

  // Don't wakeup a load if we just sent it last cycle or two cycles ago
  // The block_load_mask may be wrong, but the executing_load mask must be accurate
  val block_load_mask    = WireInit(VecInit((0 until numLdqEntries).map(x=>false.B)))
  val p1_block_load_mask = RegNext(block_load_mask)
  val p2_block_load_mask = RegNext(p1_block_load_mask)

 // Prioritize emptying the store queue when it is almost full
  val stq_almost_full = RegNext(WrapInc(WrapInc(st_enq_idx_disp, numStqEntries), numStqEntries) === stq_head ||
                                WrapInc(st_enq_idx_disp, numStqEntries) === stq_head) // TimingLsuDisEarly: _disp

  // The store at the commit head needs the DCache to appear ordered
  // Delay firing load wakeups and retries now
  val store_needs_order = WireInit(false.B)

  val ldq_incoming_idx = widthMap(i => exe_req(i).bits.uop.ldq_idx)
  val ldq_incoming_e   = widthMap(i => ldq(ldq_incoming_idx(i)))

  val stq_incoming_idx = widthMap(i => exe_req(i).bits.uop.stq_idx)
  val stq_incoming_e   = widthMap(i => stq(stq_incoming_idx(i)))

  // DTLBMissQueue: with the DTLB's pending-translation queue (PTQ), an LDQ/STQ entry with a virtual address is a retry
  // candidate only once its translation is no longer pending: its PTQ entry completed, or (a miss with the PTQ full)
  // any entry completed, or an sfence dropped the PTQ. This cycle's completion already counts (the selection is
  // registered), so the oldest released entry retries in the cycle after the refill. Walker readiness (miss_rdy) no
  // longer gates retries.
  val dtlbPtqOn = dtlbPtqEntries > 0 && usingVM
  def tlbWaiting(tw: Bool, tw_idx: UInt, tw_full: Bool): Bool =
    if (!dtlbPtqOn) false.B
    else ((tw && !dtlb.io.ptq_done(tw_idx)) || (tw_full && !dtlb.io.ptq_done.orR)) && !dtlb.io.ptq_flush
  def ldTlbWaiting(e: LDQEntry): Bool = tlbWaiting(e.tlb_wait, e.tlb_wait_idx, e.tlb_wait_full)
  def stTlbWaiting(e: STQEntry): Bool = tlbWaiting(e.tlb_wait, e.tlb_wait_idx, e.tlb_wait_full)

  // TimingWakeSel: the LDQ wakeup / retry / refill-bypass selections block this cycle's re-fire candidates from their
  // registered indices (the wakeup entry, the oldest-first and refill-bypass retry entries), not from block_load_mask's
  // will_fire terms (the exe_req -> lsu_sched chain). An incoming load has no valid address yet and a retried one a
  // virtual one, so the only re-fire this excludes that block_load_mask would not is a candidate that loses lsu_sched
  // (it is picked again a cycle later); can_fire_* still checks the p1 / p2 block masks (driven below ldq_wakeup_idx)
  val sel_block = WireInit(VecInit(Seq.fill(numLdqEntries)(false.B)))
  def selBlock(i: Int): Bool = if (enableWakeSelEarly) sel_block(i) else block_load_mask(i)

  // TimingLsuAgeSel (timing): AgePriorityEncoder's function (the lowest candidate at or above head, else the lowest
  // one; n-1 with none) from log-depth prefix ORs and a one-hot encode, instead of its 2n-deep priority-mux chain, for
  // the registered LDQ wakeup / retry / refill-bypass and STA retry selections. Same choices, no IPC cost.
  def agePE(in: Seq[Bool], head: UInt): UInt = if (!enableTimingLsuAgeSel) AgePriorityEncoder(in, head) else {
    val n = in.size
    def firstOH(v: Seq[Bool]): UInt = { // the lowest set bit, one-hot
      var p = v.toIndexedSeq
      var st = 1
      while (st < p.length) {
        val q = p
        p = (0 until q.length).map(i => if (i >= st) q(i) || q(i - st) else q(i))
        st *= 2
      }
      VecInit(v.indices.map(i => if (i == 0) v(0) else v(i) && !p(i - 1))).asUInt
    }
    val hi = in.indices.map(i => in(i) && i.U >= head)
    Mux(in.reduce(_||_), OHToUInt(Mux(hi.reduce(_||_), firstOH(hi), firstOH(in))), (n - 1).U)
  }

  val ldq_retry_cands = (0 until numLdqEntries).map(i => {
    val e = ldq(i).bits
    val block = selBlock(i) || p1_block_load_mask(i)
    e.addr.valid && e.addr_is_virtual && !block && !ldTlbWaiting(e) // DTLBMissQueue
  })
  val ldq_retry_idx_q = RegNext(agePE(ldq_retry_cands, ldq_head)) // TimingLsuAgeSel: agePE
  // TimingWakeSel: the oldest-first retry selection found a candidate (AgePriorityEncoder gives n-1 when it finds none)
  val ldq_retry_sel_q = RegNext(ldq_retry_cands.reduce(_||_), false.B)

  // DTLBMissQueue (refill bypass): the oldest load waiting on the in-flight PTQ entry, selected a cycle ahead, retries
  // in that entry's refill cycle, where its lookup hits the refill bypass. It takes the load-retry slot from the
  // oldest-first choice for that cycle: ldq_retry_idx / ldq_retry_e below are that slot's entry everywhere (block
  // masks, address write, s0/s1 bookkeeping, LCAM index). The completing entry is the in-flight one the selection
  // matched: it cannot change between the selection and its response.
  val ldqFwdRetry  = dtlbPtqOn && enableDTLBRefillBypass
  val ldq_fwd_cand = (0 until numLdqEntries).map(i => {
    val e = ldq(i).bits
    val block = selBlock(i) || p1_block_load_mask(i)
    ldq(i).valid && e.addr.valid && e.addr_is_virtual && e.tlb_wait && !block &&
    dtlb.io.ptq_inflight.valid && e.tlb_wait_idx === dtlb.io.ptq_inflight.bits
  })
  val ldq_fwd_idx    = RegNext(agePE(ldq_fwd_cand, ldq_head)) // TimingLsuAgeSel: agePE
  val ldq_fwd_valid  = RegNext(ldqFwdRetry.B && ldq_fwd_cand.reduce(_||_), false.B)
  val ldq_fwd_e      = ldq(ldq_fwd_idx)
  // TimingFwdRetryReg: the slot goes to the refill-bypass candidate from a register: in the cycle before the refill the
  // DTLB already knows (ptq_inflight_done_next, from the PTW's next-cycle response) that the walk of the entry the
  // candidate waits on completes, and the choice is registered with the candidate's index. The PTW response ->
  // ptq_inflight_done -> retry-slot select -> 64-entry LDQ reads -> DTLB request chain is gone; the load still retries
  // in the refill cycle. Its validity checks are can_fire_load_retry's (valid, virtual address, not blocked, no
  // order_fail, no store_needs_order) on the chosen entry; when one fails the slot idles that cycle instead of
  // falling back to the oldest-first retry (a retry of a load that is no longer waiting is harmless).
  val ldq_fwd_go     = RegNext(ldqFwdRetry.B && ldq_fwd_cand.reduce(_||_) && dtlb.io.ptq_inflight_done_next, false.B)
  if (enableFwdRetryReg) {
    assert(!(ldqFwdRetry.B && ldq_fwd_go) || dtlb.io.ptq_inflight_done,
      "[LSU] TimingFwdRetryReg: the registered refill-bypass retry's walk did not complete")
  }
  val fire_fwd_retry = if (enableFwdRetryReg) ldqFwdRetry.B && ldq_fwd_go else
                       ldqFwdRetry.B && ldq_fwd_valid && dtlb.io.ptq_inflight_done &&
                       ldq_fwd_e.valid && ldq_fwd_e.bits.tlb_wait && ldq_fwd_e.bits.addr.valid &&
                       ldq_fwd_e.bits.addr_is_virtual && !ldq_fwd_e.bits.order_fail &&
                       !p1_block_load_mask(ldq_fwd_idx) && !p2_block_load_mask(ldq_fwd_idx) && !store_needs_order
  val ldq_retry_idx = Mux(fire_fwd_retry, ldq_fwd_idx, ldq_retry_idx_q)
  val ldq_retry_e            = ldq(ldq_retry_idx)

  // OrderGuard2 (fast STA retry): an untranslated store may retry while the walker is busy unless its last retry
  // missed since the last DTLB refill (tlb_retry_wait); then it waits for an idle walker, as every store did before.
  // (DTLBMissQueue replaces both gates with the PTQ wait above; the store retrying this cycle is not re-selected for
  // the next, before its new wait is visible.)
  val dtlb_miss_rdy_q = RegNext(dtlb.io.miss_rdy)
  val sta_retry_firing = will_fire_sta_retry.reduce(_||_)
  val stq_retry_idx = Reg(UInt(stqAddrSz.W))
  // TimingTlbWaitReg: last cycle's lookups whose PTQ wait is written into the LDQ / STQ this cycle (connected below,
  // after exe_tlb_wait); a store with one pending is kept out of this selection while its wait holds (stq_tw_pend)
  val tw_ld_v   = RegInit(VecInit(Seq.fill(memWidth)(false.B)))
  val tw_ld_idx = Reg(Vec(memWidth, UInt(ldqAddrSz.W)))
  val tw_st_v   = RegInit(VecInit(Seq.fill(memWidth)(false.B)))
  val tw_st_idx = Reg(Vec(memWidth, UInt(stqAddrSz.W)))
  val tw_wait   = Reg(Vec(memWidth, Bool()))
  val tw_widx   = Reg(Vec(memWidth, UInt(dtlbPtqIdxBits.W)))
  val tw_full   = Reg(Vec(memWidth, Bool()))
  val tw_hold   = widthMap(w => tlbWaiting(tw_wait(w), tw_widx(w), tw_full(w)))
  def stq_tw_pend(i: Int): Bool =
    if (enableTimingTlbWaitReg) (0 until memWidth).map(w => tw_st_v(w) && tw_hold(w) && tw_st_idx(w) === i.U).reduce(_||_)
    else false.B
  stq_retry_idx := agePE((0 until numStqEntries).map(i => { // TimingLsuAgeSel: agePE
    val e = stq(i).bits
    e.addr.valid && e.addr_is_virtual &&
    (if (dtlbPtqOn) !stTlbWaiting(e) && !(sta_retry_firing && stq_retry_idx === i.U) && !stq_tw_pend(i)
     else if (enableFastStaRetry) !e.tlb_retry_wait || dtlb_miss_rdy_q else true.B)
  }), stq_commit_head)
  val stq_retry_e   = stq(stq_retry_idx)

  val stq_commit_e  = stq(stq_execute_head)

  // LSQRelief (B, store-pair commit): the next STQ entry joins the committing store's D-cache write when both are
  // committed plain stores with translated, cacheable addresses in one aligned 8-byte word, and the union of their byte
  // masks is a naturally aligned 1/2/4/8-byte block (then StoreGen(size, addr) of the union is exactly that mask, and
  // the D-cache's AMOALU writes the merged word as one store). Merging adjacent committed stores in program order is
  // invisible to this hart, and RVWMO allows other harts to see them become visible together.
  val stq_pair_idx = WrapInc(stq_execute_head, numStqEntries)
  val stq_pair_e   = stq(stq_pair_idx)
  def pairableSt(e: STQEntry): Bool = !e.uop.is_fence && !e.uop.is_amo && e.uop.mem_cmd === rocket.M_XWR &&
                                      !e.uop.exception && e.addr.valid && !e.addr_is_virtual && !e.addr_is_uncacheable
  val pmA      = GenByteMask(stq_commit_e.bits.addr.bits, stq_commit_e.bits.uop.mem_size)
  val pmB      = GenByteMask(stq_pair_e.bits.addr.bits, stq_pair_e.bits.uop.mem_size)
  val pmU      = pmA | pmB
  val pmU_size = Mux(pmU === 0xff.U, 3.U, Mux(pmU === 0x0f.U || pmU === 0xf0.U, 2.U,
                 Mux(pmU === 0x03.U || pmU === 0x0c.U || pmU === 0x30.U || pmU === 0xc0.U, 1.U, 0.U)))
  val pmU_ok   = PopCount(pmU) === (1.U << pmU_size)
  val pmU_off  = PriorityEncoder(pmU) // byte offset of the union in its word
  val stq_pair = enableStorePair.B && stq_pair_idx =/= stq_tail && stq_pair_e.valid && stq_pair_e.bits.committed &&
                 stq_pair_e.bits.data.valid && stq_commit_e.bits.committed &&
                 pairableSt(stq_commit_e.bits) && pairableSt(stq_pair_e.bits) &&
                 stq_commit_e.bits.addr.bits(corePAddrBits-1,3) === stq_pair_e.bits.addr.bits(corePAddrBits-1,3) && pmU_ok

  val ldq_wakeup_elig = (0 until numLdqEntries).map(i=> {
    val e = ldq(i).bits
    val block = selBlock(i) || p1_block_load_mask(i)
    e.addr.valid && !e.executed && !e.succeeded && !e.addr_is_virtual && !block && !ldWaiting(e) && // OrderGuard2
    !fwdWaitingSel(e) // ReplayWake: asleep on store data
  })
  // ReplayWake (B): a woken forward-waiting load (fwd_wait still set) that can_fire_load_wakeup would accept outside
  // the ROB head (not order_fail, not uncacheable) is selected ahead of the oldest-first choice; one such shot per wake
  val ldq_wakeup_fwd = (0 until numLdqEntries).map(i =>
    ldq_wakeup_elig(i) && ldq(i).valid && ldq(i).bits.fwd_wait && !ldq(i).bits.order_fail &&
    !ldq(i).bits.addr_is_uncacheable)
  // BoundForwardRefire: grant H creates an IQ vacancy at H+1, reaching LSU s0 at H+3.
  val bf_grant = WireInit(false.B)
  val bf_idx = if (enableBoundForwardRefire) Reg(UInt(ldqAddrSz.W)) else 0.U(ldqAddrSz.W)
  val bf_rob = if (enableBoundForwardRefire) Reg(UInt(robAddrSz.W)) else 0.U(robAddrSz.W)
  val bf_grant_1 = if (enableBoundForwardRefire) RegNext(bf_grant, false.B) else false.B
  val bf_due_next = if (enableBoundForwardRefire) RegNext(bf_grant_1, false.B) else false.B
  val bf_due = if (enableBoundForwardRefire) RegNext(bf_due_next, false.B) else false.B
  val ldq_wakeup_idx_next =
    if (fwdWakeFirst) Mux(ldq_wakeup_fwd.reduce(_||_), agePE(ldq_wakeup_fwd, ldq_head), // TimingLsuAgeSel: agePE
                                                         agePE(ldq_wakeup_elig, ldq_head))
    else agePE(ldq_wakeup_elig, ldq_head)
  val ldq_wakeup_idx_q = RegNext(ldq_wakeup_idx_next)
  // Retiming the owner choice into D keeps a new index mux out of the LDQ read cone. Same H+3 service.
  val ldq_wakeup_idx = if (enableBoundForwardRefire)
    RegNext(Mux(bf_due_next, bf_idx, ldq_wakeup_idx_next)) else ldq_wakeup_idx_q
  val ldq_wakeup_e   = ldq(ldq_wakeup_idx)
  // Owner ROB comparison beside the service read, rather than behind the wide effective-entry mux.
  val bf_identity_ok = if (enableBoundForwardRefire)
    !bf_due || ldq(bf_idx).bits.uop.rob_idx === bf_rob else true.B
  if (enableBoundForwardRefire) {
    assert(!bf_due || ldq_wakeup_idx === bf_idx, "[LSU] BoundForwardRefire: service index lost H+3 alignment")
    assert(!(bf_grant && (bf_grant_1 || bf_due_next)), "[LSU] BoundForwardRefire: overlapping owner captures")
  }
  // TimingWakeSel: the wakeup selection found a candidate (ldq_wakeup_fwd is a subset of ldq_wakeup_elig)
  val ldq_wakeup_sel_q = RegNext(ldq_wakeup_elig.reduce(_||_), false.B)
  if (enableWakeSelEarly) {
    // A registered index blocks its entry only when its selection had a candidate: an empty selection's index is the
    // encoder's default n-1, and blocking that entry would keep LDQ entry n-1 out of every selection while any other
    // load is eligible (an oldest load there starves behind younger same-address loads, which its LD-LD kill keeps
    // eligible: a livelock). The valid bits are flops, like the indices.
    val retry_sel_v = fire_fwd_retry || ldq_retry_sel_q // ldq_retry_idx's selection (fire_fwd_retry: a real candidate)
    for (i <- 0 until numLdqEntries) {
      // the retry slot's entry: registered with TimingFwdRetryReg (else both candidates, keeping the PTW response out)
      // TimingFwdSelBlock (timing): both registered retry candidates (oldest-first and refill-bypass), not the retry
      // slot's entry ldq_retry_idx: its fire_fwd_retry select (ldq_fwd_go, high fanout) left the candidate masks, and so
      // the four selections. The oldest-first candidate is also blocked in a refill-bypass cycle, where it loses the
      // slot: it is picked a cycle later (once per completed walk with a waiting load).
      sel_block(i) := ((bf_due || ldq_wakeup_sel_q) && ldq_wakeup_idx === i.U) ||
                      (if (enableTimingFwdSelBlock && enableFwdRetryReg)
                         (ldq_retry_sel_q && ldq_retry_idx_q === i.U) || (ldq_fwd_go && ldq_fwd_idx === i.U)
                       else if (enableFwdRetryReg || !ldqFwdRetry) retry_sel_v && ldq_retry_idx === i.U
                       else (ldq_retry_sel_q && ldq_retry_idx_q === i.U) || (ldq_fwd_valid && ldq_fwd_idx === i.U))
    }
  }

  // -----------------------
  // Determine what can fire

  // Can we fire a incoming load
  val can_fire_load_incoming = widthMap(w => exe_req(w).valid && exe_req(w).bits.uop.ctrl.is_load)

  // Can we fire an incoming store addrgen + store datagen
  val can_fire_stad_incoming = widthMap(w => exe_req(w).valid && exe_req(w).bits.uop.ctrl.is_sta
                                                              && exe_req(w).bits.uop.ctrl.is_std)

  // Can we fire an incoming store addrgen
  val can_fire_sta_incoming  = widthMap(w => exe_req(w).valid && exe_req(w).bits.uop.ctrl.is_sta
                                                              && !exe_req(w).bits.uop.ctrl.is_std)

  // Can we fire an incoming store datagen
  val can_fire_std_incoming  = widthMap(w => exe_req(w).valid && exe_req(w).bits.uop.ctrl.is_std
                                                              && !exe_req(w).bits.uop.ctrl.is_sta)

  // Can we fire an incoming sfence
  val can_fire_sfence        = widthMap(w => exe_req(w).valid && exe_req(w).bits.sfence.valid)

  // TimingWakeSel: stq_data_wen's sources (the STQ data write block below; std / stad incoming always fire, and the FP
  // store-data port is ready exactly when neither fires on pipe 0)
  for (w <- 0 until memWidth) {
    stdw_srcs(w).valid := can_fire_std_incoming(w) || can_fire_stad_incoming(w)
    stdw_srcs(w).bits  := stq_incoming_idx(w)
  }
  stdw_srcs(memWidth).valid := io.core.fp_stdata.valid && !(can_fire_std_incoming(0) || can_fire_stad_incoming(0))
  stdw_srcs(memWidth).bits  := io.core.fp_stdata.bits.uop.stq_idx
  // TimingStdWake (timing): the store-data unit already cleared every resolved bit of sd's br_mask (GetNewUopAndBrMask,
  // mispredicts included), so its kill here is always false; the unit's valid carries the kill (core.scala)
  for (k <- 0 until numStdPorts) {
    val sd = io.core.int_stdata(k)
    stdw_srcs(memWidth + 1 + k).valid := sd.valid && (enableTimingStdWake.B || !IsKilledByBranch(io.core.brupdate, sd.bits.uop)) && !io.core.exception
    stdw_srcs(memWidth + 1 + k).bits  := sd.bits.uop.stq_idx
  }

  // Can we fire a request from dcache to release a line
  // This needs to go through LDQ search to mark loads as dangerous
  val can_fire_release       = widthMap(w => (w == memWidth-1).B && io.dmem.release.valid)
  io.dmem.release.ready     := will_fire_release.reduce(_||_)

  // Can we retry a load that missed in the TLB
  val can_fire_load_retry    = widthMap(w =>
                               ( ldq_retry_e.valid                            &&
                                 ldq_retry_e.bits.addr.valid                  &&
                                 ldq_retry_e.bits.addr_is_virtual             &&
                                !p1_block_load_mask(ldq_retry_idx)            &&
                                !p2_block_load_mask(ldq_retry_idx)            &&
                                (if (dtlbPtqOn) true.B else RegNext(dtlb.io.miss_rdy)) && // DTLBMissQueue: PTQ waits instead
                                !store_needs_order                            &&
                                (w == memWidth-1).B                           && // TODO: Is this best scheduling?
                                !ldq_retry_e.bits.order_fail))

  // Can we retry a store addrgen that missed in the TLB
  // - Weird edge case when sta_retry and std_incoming for same entry in same cycle. Delay this
  val can_fire_sta_retry     = widthMap(w =>
                               ( stq_retry_e.valid                            &&
                                 stq_retry_e.bits.addr.valid                  &&
                                 stq_retry_e.bits.addr_is_virtual             &&
                                 (w == memWidth-1).B                          &&
                                 (if (dtlbPtqOn) true.B // DTLBMissQueue: PTQ waits instead
                                  else if (enableFastStaRetry) !stq_retry_e.bits.tlb_retry_wait || dtlb_miss_rdy_q // OrderGuard2
                                  else RegNext(dtlb.io.miss_rdy))             &&
                                 !(widthMap(i => (i != w).B               &&
                                                 can_fire_std_incoming(i) &&
                                                 stq_incoming_idx(i) === stq_retry_idx).reduce(_||_))
                               ))
  // Can we commit a store
  val can_fire_store_commit  = widthMap(w =>
                               ( stq_commit_e.valid                           &&
                                !stq_commit_e.bits.uop.is_fence               &&
                                !mem_xcpt_valid                               &&
                                !stq_commit_e.bits.uop.exception              &&
                                (w == 0).B                                    &&
                                (stq_commit_e.bits.committed || ( stq_commit_e.bits.uop.is_amo      &&
                                                                  stq_commit_e.bits.addr.valid      &&
                                                                 !stq_commit_e.bits.addr_is_virtual &&
                                                                  stq_commit_e.bits.data.valid))))

  // Can we wakeup a load that was nack'd
  val block_load_wakeup = WireInit(false.B)
  val can_fire_load_wakeup = widthMap(w =>
                             ( ldq_wakeup_e.valid && bf_identity_ok                   &&
                               ldq_wakeup_e.bits.addr.valid                            &&
                              !ldq_wakeup_e.bits.succeeded                             &&
                              !ldq_wakeup_e.bits.addr_is_virtual                       &&
                              !ldq_wakeup_e.bits.executed                              &&
                              !ldq_wakeup_e.bits.order_fail                            &&
                              !ldWaiting(ldq_wakeup_e.bits)                            && // OrderGuard2: asleep on a store
                              !fwdWaiting(ldq_wakeup_e.bits)                           && // ReplayWake: asleep on store data (the select is registered)
                              !p1_block_load_mask(ldq_wakeup_idx)                      &&
                              !p2_block_load_mask(ldq_wakeup_idx)                      &&
                              !store_needs_order                                       &&
                              !block_load_wakeup                                       &&
                              (w == memWidth-1).B                                      &&
                              (!ldq_wakeup_e.bits.addr_is_uncacheable || (io.core.commit_load_at_rob_head &&
                                                                          ldq_head === ldq_wakeup_idx &&
                                                                          ldq_wakeup_e.bits.st_dep_mask.asUInt === 0.U))))

  // RefireSlot: a registered one-cycle hold of the mem IQ's AGU port memWidth-1 for an old, ready re-fire (the registered
  // LDQ wakeup select) or DTLB retry (the registered oldest-first retry select, not the refill-bypass choice) that an
  // incoming op keeps off pipe memWidth-1 this cycle. The hold reaches the IQ next cycle, so that pipe has no incoming
  // op two cycles after it and lsu_sched's order fires the re-fire there. Inputs are registered selects / LDQ / STQ
  // state and exe_req's valid (from register-read flops, TimingB1Kill); no will_fire, DTLB or D-cache response term.
  // One hold per load (hold_used); a nacked load gets none; at most one hold in three cycles.
  val rs_hold   = RegInit(false.B)
  val rs_hold_1 = RegNext(rs_hold, false.B)
  io.core.refire_hold := rs_hold
  if (enableRefireSlot) {
    def rsAgeOk(idx: UInt): Bool = (idx - ldq_head)(ldqAddrSz-1, 0) < refireSlotDepth.U
    def rsFwdSleep(e: LDQEntry): Bool = // ReplayWake's sleep from registered state only (no stq_data_wen)
      if (enableFwdWake) e.fwd_wait && e.st_dep_mask(e.fwd_wait_idx) && !stq(e.fwd_wait_idx).bits.data.valid
      else false.B
    val rs_wke  = ldq(ldq_wakeup_idx_q) // Hold grants retain the ordinary selection, independent of owned service.
    val rs_wk   = rs_wke.valid && rs_wke.bits.addr.valid && !rs_wke.bits.addr_is_virtual && !rs_wke.bits.executed &&
                  !rs_wke.bits.succeeded && !rs_wke.bits.order_fail && !rs_wke.bits.addr_is_uncacheable &&
                  !rs_wke.bits.hold_used && !ldWaiting(rs_wke.bits) && !rsFwdSleep(rs_wke.bits) &&
                  !p1_block_load_mask(ldq_wakeup_idx_q) && !p2_block_load_mask(ldq_wakeup_idx_q) && rsAgeOk(ldq_wakeup_idx_q)
    val rs_rte  = ldq(ldq_retry_idx_q)
    val rs_rt   = rs_rte.valid && rs_rte.bits.addr.valid && rs_rte.bits.addr_is_virtual && !rs_rte.bits.order_fail &&
                  !rs_rte.bits.hold_used && !rs_rte.bits.tlb_wait && !rs_rte.bits.tlb_wait_full &&
                  !p1_block_load_mask(ldq_retry_idx_q) && !p2_block_load_mask(ldq_retry_idx_q) &&
                  rsAgeOk(ldq_retry_idx_q)
    val rs_req  = (rs_wk || rs_rt) && exe_req(memWidth-1).valid && !rs_hold && !rs_hold_1
    rs_hold := rs_req
    when (rs_req) { ldq(Mux(rs_wk, ldq_wakeup_idx_q, ldq_retry_idx_q)).bits.hold_used := true.B }
    if (enableBoundForwardRefire) {
      bf_grant := rs_req && rs_wk && rs_wke.bits.fwd_wait
      when (bf_grant) {
        bf_idx := ldq_wakeup_idx_q
        bf_rob := rs_wke.bits.uop.rob_idx
      }
    }
  } else {
    rs_hold := false.B
  }

  // Can we fire an incoming hellacache request
  val can_fire_hella_incoming  = WireInit(widthMap(w => false.B)) // This is assigned to in the hellashim ocntroller

  // Can we fire a hellacache request that the dcache nack'd
  val can_fire_hella_wakeup    = WireInit(widthMap(w => false.B)) // This is assigned to in the hellashim controller

  // LSQRelief (C, drain priority; completes the unused stq_almost_full above): store commits fire only on pipe 0 and
  // lose its D-cache slot to every incoming load there. While >= drainPriorityThreshold STQ entries are valid
  // (registered) and no store was nacked in the last drainNackCooldown cycles, an incoming load on pipe 0 whose cycle
  // the store at stq_execute_head could use yields the D-cache slot to it (not to a PTW request: exe_yield excludes
  // the hella cases). The yielding load still translates, writes its address and does its STQ/LDQ searches: it
  // forwards at s2 if an older store has its data, else it stays !executed and re-fires by LDQ wakeup (pipe 1).
  val stq_occ     = stq_tail - stq_head // valid entries (numStqEntries is a power of two; never full to wrap-around)
  val st_nack_cnt = RegInit(0.U(log2Ceil(drainNackCooldown + 1).W))
  when (io.dmem.nack.map(n => n.valid && !n.bits.is_hella && n.bits.uop.uses_stq).reduce(_||_)) {
    st_nack_cnt := drainNackCooldown.U
  } .elsewhen (st_nack_cnt =/= 0.U) {
    st_nack_cnt := st_nack_cnt - 1.U
  }
  val drain_prio = RegNext(enableDrainPriority.B && stq_occ >= drainPriorityThreshold.U, false.B) && st_nack_cnt === 0.U
  val exe_yield  = widthMap(w => (w == 0).B && enableDrainPriority.B && drain_prio && can_fire_load_incoming(w) &&
                                 can_fire_store_commit(w) && !can_fire_hella_incoming(w) && !can_fire_hella_wakeup(w))
  if (boomParams.enableDrainPriority && !enableDrainPriority) {
    println("[LSQRelief] drain priority is off: it needs memWidth 2 and a power-of-two STQ larger than drainPriorityThreshold")
  }

  //---------------------------------------------------------
  // Controller logic. Arbitrate which request actually fires

  val exe_tlb_valid = Wire(Vec(memWidth, Bool()))
  for (w <- 0 until memWidth) {
    var tlb_avail  = true.B
    var dc_avail   = true.B
    var lcam_avail = true.B
    var rob_avail  = true.B

    // LSQRelief (C): dc_yield = the op leaves the D-cache slot to a later (lower-priority) op: the store commit
    def lsu_sched(can_fire: Bool, uses_tlb:Boolean, uses_dc:Boolean, uses_lcam: Boolean, uses_rob:Boolean,
                  dc_yield: Bool = false.B): Bool = {
      val dc_use    = uses_dc.B && !dc_yield
      val will_fire = can_fire && !(uses_tlb.B && !tlb_avail) &&
                                  !(uses_lcam.B && !lcam_avail) &&
                                  !(dc_use && !dc_avail) &&
                                  !(uses_rob.B && !rob_avail)
      tlb_avail  = tlb_avail  && !(will_fire && uses_tlb.B)
      lcam_avail = lcam_avail && !(will_fire && uses_lcam.B)
      dc_avail   = dc_avail   && !(will_fire && dc_use)
      rob_avail  = rob_avail  && !(will_fire && uses_rob.B)
      dontTouch(will_fire) // dontTouch these so we can inspect the will_fire signals
      will_fire
    }

    // The order of these statements is the priority
    // Some restrictions
    //  - Incoming ops must get precedence, can't backpresure memaddrgen
    //  - Incoming hellacache ops must get precedence over retrying ops (PTW must get precedence over retrying translation)
    // Notes on performance
    //  - Prioritize releases, this speeds up cache line writebacks and refills
    //  - Store commits are lowest priority, since they don't "block" younger instructions unless stq fills up
    will_fire_load_incoming (w) := lsu_sched(can_fire_load_incoming (w) , true , true , true , false, // TLB , DC , LCAM
                                             exe_yield(w)) // LSQRelief (C): DC left to the store commit
    will_fire_stad_incoming (w) := lsu_sched(can_fire_stad_incoming (w) , true , false, true , true)  // TLB ,    , LCAM , ROB
    will_fire_sta_incoming  (w) := lsu_sched(can_fire_sta_incoming  (w) , true , false, true , true)  // TLB ,    , LCAM , ROB
    will_fire_std_incoming  (w) := lsu_sched(can_fire_std_incoming  (w) , false, false, false, true)  //                 , ROB
    will_fire_sfence        (w) := lsu_sched(can_fire_sfence        (w) , true , false, false, true)  // TLB ,    ,      , ROB
    will_fire_release       (w) := lsu_sched(can_fire_release       (w) , false, false, true , false) //            LCAM
    will_fire_hella_incoming(w) := lsu_sched(can_fire_hella_incoming(w) , true , true , false, false) // TLB , DC
    will_fire_hella_wakeup  (w) := lsu_sched(can_fire_hella_wakeup  (w) , false, true , false, false) //     , DC
    if (enableFastStaRetry) {
      // OrderGuard2: STA retries before load retries (the TODO below): an untranslated store blocks its younger
      // loads (guard / store-set sleep) and the ROB head
      will_fire_sta_retry   (w) := lsu_sched(can_fire_sta_retry     (w) , true , false, true , true)  // TLB ,    , LCAM , ROB
      will_fire_load_retry  (w) := lsu_sched(can_fire_load_retry    (w) , true , true , true , false) // TLB , DC , LCAM
    } else {
    will_fire_load_retry    (w) := lsu_sched(can_fire_load_retry    (w) , true , true , true , false) // TLB , DC , LCAM
    will_fire_sta_retry     (w) := lsu_sched(can_fire_sta_retry     (w) , true , false, true , true)  // TLB ,    , LCAM , ROB // TODO: This should be higher priority
    }
    will_fire_load_wakeup   (w) := lsu_sched(can_fire_load_wakeup   (w) , false, true , true , false) //     , DC , LCAM1
    will_fire_store_commit  (w) := lsu_sched(can_fire_store_commit  (w) , false, true , false, false) //     , DC


    assert(!(exe_req(w).valid && !(will_fire_load_incoming(w) || will_fire_stad_incoming(w) || will_fire_sta_incoming(w) || will_fire_std_incoming(w) || will_fire_sfence(w))))

    when (will_fire_load_wakeup(w)) {
      block_load_mask(ldq_wakeup_idx)           := true.B
    } .elsewhen (will_fire_load_incoming(w)) {
      block_load_mask(exe_req(w).bits.uop.ldq_idx) := true.B
    } .elsewhen (will_fire_load_retry(w)) {
      block_load_mask(ldq_retry_idx)            := true.B
    }
    exe_tlb_valid(w) := !tlb_avail
  }
  assert((memWidth == 1).B ||
    (!(will_fire_sfence.reduce(_||_) && !will_fire_sfence.reduce(_&&_)) &&
     !will_fire_hella_incoming.reduce(_&&_) &&
     !will_fire_hella_wakeup.reduce(_&&_)   &&
     !will_fire_load_retry.reduce(_&&_)     &&
     !will_fire_sta_retry.reduce(_&&_)      &&
     !will_fire_store_commit.reduce(_&&_)   &&
     !will_fire_load_wakeup.reduce(_&&_)),
    "Some operations is proceeding down multiple pipes")

  require(memWidth <= 2)

  //--------------------------------------------
  // TLB Access

  if (multiHella) {
    assert(!(0 until nHc).map(c => hc_state(c) =/= h_ready && hc_req(c).cmd === rocket.M_SFENCE).reduce(_||_),
      "SFENCE through hella interface not supported")
  } else {
    assert(!(hella_state =/= h_ready && hella_req.cmd === rocket.M_SFENCE),
      "SFENCE through hella interface not supported")
  }

  val exe_tlb_uop = widthMap(w =>
                    Mux(will_fire_load_incoming (w) ||
                        will_fire_stad_incoming (w) ||
                        will_fire_sta_incoming  (w) ||
                        will_fire_sfence        (w)  , exe_req(w).bits.uop,
                    Mux(will_fire_load_retry    (w)  , ldq_retry_e.bits.uop,
                    Mux(will_fire_sta_retry     (w)  , stq_retry_e.bits.uop,
                    Mux(will_fire_hella_incoming(w)  , NullMicroOp,
                                                       NullMicroOp)))))

  val exe_tlb_vaddr = widthMap(w =>
                    Mux(will_fire_load_incoming (w) ||
                        will_fire_stad_incoming (w) ||
                        will_fire_sta_incoming  (w)  , exe_req(w).bits.addr,
                    Mux(will_fire_sfence        (w)  , exe_req(w).bits.sfence.bits.addr,
                    Mux(will_fire_load_retry    (w)  , ldq_retry_e.bits.addr.bits,
                    Mux(will_fire_sta_retry     (w)  , stq_retry_e.bits.addr.bits,
                    Mux(will_fire_hella_incoming(w)  , hella_s1_req.addr,
                                                       0.U))))))

  val exe_sfence = WireInit((0.U).asTypeOf(Valid(new rocket.SFenceReq)))
  for (w <- 0 until memWidth) {
    when (will_fire_sfence(w)) {
      exe_sfence := exe_req(w).bits.sfence
    }
  }

  val exe_size   = widthMap(w =>
                   Mux(will_fire_load_incoming (w) ||
                       will_fire_stad_incoming (w) ||
                       will_fire_sta_incoming  (w) ||
                       will_fire_sfence        (w) ||
                       will_fire_load_retry    (w) ||
                       will_fire_sta_retry     (w)  , exe_tlb_uop(w).mem_size,
                   Mux(will_fire_hella_incoming(w)  , hella_s1_req.size,
                                                      0.U)))
  val exe_cmd    = widthMap(w =>
                   Mux(will_fire_load_incoming (w) ||
                       will_fire_stad_incoming (w) ||
                       will_fire_sta_incoming  (w) ||
                       will_fire_sfence        (w) ||
                       will_fire_load_retry    (w) ||
                       will_fire_sta_retry     (w)  , exe_tlb_uop(w).mem_cmd,
                   Mux(will_fire_hella_incoming(w)  , hella_s1_req.cmd,
                                                      0.U)))

  val exe_passthr= widthMap(w =>
                   Mux(will_fire_hella_incoming(w)  , hella_s1_req.phys,
                                                      false.B))
  val exe_kill   = widthMap(w =>
                   Mux(will_fire_hella_incoming(w)  , io.hellacache.s1_kill,
                                                      false.B))
  for (w <- 0 until memWidth) {
    dtlb.io.req(w).valid            := exe_tlb_valid(w)
    dtlb.io.req(w).bits.vaddr       := exe_tlb_vaddr(w)
    dtlb.io.req(w).bits.size        := exe_size(w)
    dtlb.io.req(w).bits.cmd         := exe_cmd(w)
    dtlb.io.req(w).bits.passthrough := exe_passthr(w)
    dtlb.io.req(w).bits.v           := io.ptw.status.v
    dtlb.io.req(w).bits.prv         := io.ptw.status.prv
  }
  dtlb.io.kill                      := exe_kill.reduce(_||_)
  dtlb.io.sfence                    := exe_sfence

  // exceptions
  val ma_ld = widthMap(w => will_fire_load_incoming(w) && exe_req(w).bits.mxcpt.valid) // We get ma_ld in memaddrcalc
  val ma_st = widthMap(w => (will_fire_sta_incoming(w) || will_fire_stad_incoming(w)) && exe_req(w).bits.mxcpt.valid) // We get ma_ld in memaddrcalc
  val pf_ld = widthMap(w => dtlb.io.req(w).valid && dtlb.io.resp(w).pf.ld && exe_tlb_uop(w).uses_ldq && !dtlb.io.resp(w).miss)
  val pf_st = widthMap(w => dtlb.io.req(w).valid && dtlb.io.resp(w).pf.st && exe_tlb_uop(w).uses_stq && !dtlb.io.resp(w).miss)
  val ae_ld = widthMap(w => dtlb.io.req(w).valid && dtlb.io.resp(w).ae.ld && exe_tlb_uop(w).uses_ldq && !dtlb.io.resp(w).miss)
  val ae_st = widthMap(w => dtlb.io.req(w).valid && dtlb.io.resp(w).ae.st && exe_tlb_uop(w).uses_stq && !dtlb.io.resp(w).miss)

  // TODO check for xcpt_if and verify that never happens on non-speculative instructions.
  val mem_xcpt_valids = RegNext(widthMap(w =>
                     (pf_ld(w) || pf_st(w) || ae_ld(w) || ae_st(w) || ma_ld(w) || ma_st(w)) &&
                     !io.core.exception &&
                     !IsKilledByBranch(io.core.brupdate, exe_tlb_uop(w))))
  val mem_xcpt_uops   = RegNext(widthMap(w => UpdateBrMask(io.core.brupdate, exe_tlb_uop(w))))
  val mem_xcpt_causes = RegNext(widthMap(w =>
    Mux(ma_ld(w), rocket.Causes.misaligned_load.U,
    Mux(ma_st(w), rocket.Causes.misaligned_store.U,
    Mux(pf_ld(w), rocket.Causes.load_page_fault.U,
    Mux(pf_st(w), rocket.Causes.store_page_fault.U,
    Mux(ae_ld(w), rocket.Causes.load_access.U,
                  rocket.Causes.store_access.U)))))))
  val mem_xcpt_vaddrs = RegNext(exe_tlb_vaddr)

  for (w <- 0 until memWidth) {
    assert (!(dtlb.io.req(w).valid && exe_tlb_uop(w).is_fence), "Fence is pretending to talk to the TLB")
    assert (!((will_fire_load_incoming(w) || will_fire_sta_incoming(w) || will_fire_stad_incoming(w)) &&
      exe_req(w).bits.mxcpt.valid && dtlb.io.req(w).valid &&
    !(exe_tlb_uop(w).ctrl.is_load || exe_tlb_uop(w).ctrl.is_sta)),
      "A uop that's not a load or store-address is throwing a memory exception.")
  }

  mem_xcpt_valid := mem_xcpt_valids.reduce(_||_)
  mem_xcpt_cause := mem_xcpt_causes(0)
  mem_xcpt_uop   := mem_xcpt_uops(0)
  mem_xcpt_vaddr := mem_xcpt_vaddrs(0)
  var xcpt_found = mem_xcpt_valids(0)
  var oldest_xcpt_rob_idx = mem_xcpt_uops(0).rob_idx
  for (w <- 1 until memWidth) {
    val is_older = WireInit(false.B)
    when (mem_xcpt_valids(w) &&
      (IsOlder(mem_xcpt_uops(w).rob_idx, oldest_xcpt_rob_idx, io.core.rob_head_idx) || !xcpt_found)) {
      is_older := true.B
      mem_xcpt_cause := mem_xcpt_causes(w)
      mem_xcpt_uop   := mem_xcpt_uops(w)
      mem_xcpt_vaddr := mem_xcpt_vaddrs(w)
    }
    xcpt_found = xcpt_found || mem_xcpt_valids(w)
    oldest_xcpt_rob_idx = Mux(is_older, mem_xcpt_uops(w).rob_idx, oldest_xcpt_rob_idx)
  }

  val exe_tlb_miss  = widthMap(w => dtlb.io.req(w).valid && (dtlb.io.resp(w).miss || !dtlb.io.req(w).ready))
  val exe_tlb_paddr = widthMap(w => Cat(dtlb.io.resp(w).paddr(paddrBits-1,corePgIdxBits),
                                        exe_tlb_vaddr(w)(corePgIdxBits-1,0)))
  val exe_tlb_uncacheable = widthMap(w => !(dtlb.io.resp(w).cacheable))

  for (w <- 0 until memWidth) {
    assert (exe_tlb_paddr(w) === dtlb.io.resp(w).paddr || exe_req(w).bits.sfence.valid, "[lsu] paddrs should match.")

    when (mem_xcpt_valids(w))
    {
      assert(RegNext(will_fire_load_incoming(w) || will_fire_stad_incoming(w) || will_fire_sta_incoming(w) ||
        will_fire_load_retry(w) || will_fire_sta_retry(w)))
      // Technically only faulting AMOs need this
      assert(mem_xcpt_uops(w).uses_ldq ^ mem_xcpt_uops(w).uses_stq)
      when (mem_xcpt_uops(w).uses_ldq)
      {
        ldq(mem_xcpt_uops(w).ldq_idx).bits.uop.exception := true.B
      }
        .otherwise
      {
        stq(mem_xcpt_uops(w).stq_idx).bits.uop.exception := true.B
      }
    }
  }



  //------------------------------
  // Issue Someting to Memory
  //
  // A memory op can come from many different places
  // The address either was freshly translated, or we are
  // reading a physical address from the LDQ,STQ, or the HellaCache adapter


  // defaults
  io.dmem.brupdate         := io.core.brupdate
  io.dmem.exception      := io.core.exception
  io.dmem.rob_head_idx   := io.core.rob_head_idx
  io.dmem.rob_pnr_idx    := io.core.rob_pnr_idx

  val dmem_req = Wire(Vec(memWidth, Valid(new BoomDCacheReq)))
  io.dmem.req.valid := dmem_req.map(_.valid).reduce(_||_)
  io.dmem.req.bits  := dmem_req
  val dmem_req_fire = widthMap(w => dmem_req(w).valid && io.dmem.req.fire)

  val s0_executing_loads = WireInit(VecInit((0 until numLdqEntries).map(x=>false.B)))

  // OrderGuard2: a load that fires from the IQ or a DTLB retry while asleep on its store (a store-set prediction)
  // still translates and writes its address into the LDQ, but sends nothing to the dcache, does no search and
  // sends no speculative wakeup; it re-fires by LDQ wakeup once the store has a translated address
  val exe_ld_sleep = widthMap(w =>
    (will_fire_load_incoming(w) && ldWaiting(ldq_incoming_e(w).bits)) ||
    (will_fire_load_retry(w)    && ldWaiting(ldq_retry_e.bits)))

  // DTLBMissQueue: a translation wait ends when its PTQ entry completes (tlb_wait) or any entry completes (tlb_wait_full),
  // or on an sfence. Written before the address writes below, so an entry that does a lookup this cycle takes the new
  // wait from that lookup (last connect); such a new wait never names an entry completing this cycle (the DTLB neither
  // merges into a completing entry nor allocates one), and a full-queue wait is not set when an entry completes.
  if (dtlbPtqOn) {
    val ptq_any_done = dtlb.io.ptq_done.orR
    for (i <- 0 until numLdqEntries) {
      when (dtlb.io.ptq_flush || dtlb.io.ptq_done(ldq(i).bits.tlb_wait_idx)) { ldq(i).bits.tlb_wait := false.B }
      when (dtlb.io.ptq_flush || ptq_any_done) { ldq(i).bits.tlb_wait_full := false.B }
    }
    for (i <- 0 until numStqEntries) {
      when (dtlb.io.ptq_flush || dtlb.io.ptq_done(stq(i).bits.tlb_wait_idx)) { stq(i).bits.tlb_wait := false.B }
      when (dtlb.io.ptq_flush || ptq_any_done) { stq(i).bits.tlb_wait_full := false.B }
    }
  }
  // DTLBMissQueue: the wait a lookup on pipe w leaves behind when it missed (see the address writes below)
  val exe_tlb_wait      = widthMap(w => dtlbPtqOn.B && exe_tlb_miss(w) && dtlb.io.ptq_wait(w).valid &&
                                        !dtlb.io.ptq_done(dtlb.io.ptq_wait(w).bits) && !dtlb.io.ptq_flush)
  val exe_tlb_wait_full = widthMap(w => dtlbPtqOn.B && exe_tlb_miss(w) && dtlb.io.ptq_full(w) &&
                                        !dtlb.io.ptq_done.orR && !dtlb.io.ptq_flush)
  // TimingTlbWaitReg (timing): the wait a lookup leaves (the DTLB miss -> PTQ merge / allocate chain over the pipes ->
  // every LDQ / STQ entry) is written a cycle later from registers, with that cycle's completion and sfence applied as
  // tlbWaiting does (after the completion clears above: last connect). In between the entry has its address and
  // addr_is_virtual but no wait: a load is held off every selection by its p1 block mask (it fired last cycle), a
  // store by stq_tw_pend. A killed entry is invalid then and is not written (it is reallocated only after that).
  if (dtlbPtqOn && enableTimingTlbWaitReg) {
    for (w <- 0 until memWidth) {
      tw_ld_v(w)   := will_fire_load_incoming(w) || will_fire_load_retry(w)
      tw_ld_idx(w) := Mux(will_fire_load_incoming(w), ldq_incoming_idx(w), ldq_retry_idx)
      tw_st_v(w)   := will_fire_sta_incoming(w) || will_fire_stad_incoming(w) || will_fire_sta_retry(w)
      tw_st_idx(w) := Mux(will_fire_sta_incoming(w) || will_fire_stad_incoming(w), stq_incoming_idx(w), stq_retry_idx)
      tw_wait(w)   := exe_tlb_wait(w)
      tw_widx(w)   := dtlb.io.ptq_wait(w).bits
      tw_full(w)   := exe_tlb_wait_full(w)
      val tw_w    = tw_wait(w) && !dtlb.io.ptq_done(tw_widx(w)) && !dtlb.io.ptq_flush
      val tw_f    = tw_full(w) && !dtlb.io.ptq_done.orR && !dtlb.io.ptq_flush
      when (tw_ld_v(w) && ldq(tw_ld_idx(w)).valid) {
        ldq(tw_ld_idx(w)).bits.tlb_wait      := tw_w
        ldq(tw_ld_idx(w)).bits.tlb_wait_idx  := tw_widx(w)
        ldq(tw_ld_idx(w)).bits.tlb_wait_full := tw_f
      }
      when (tw_st_v(w) && stq(tw_st_idx(w)).valid) {
        stq(tw_st_idx(w)).bits.tlb_wait      := tw_w
        stq(tw_st_idx(w)).bits.tlb_wait_idx  := tw_widx(w)
        stq(tw_st_idx(w)).bits.tlb_wait_full := tw_f
      }
    }
  } else {
    tw_ld_v.foreach(_ := false.B)
    tw_st_v.foreach(_ := false.B)
    tw_ld_idx := DontCare
    tw_st_idx := DontCare
    tw_wait   := DontCare
    tw_widx   := DontCare
    tw_full   := DontCare
  }

  // LSQRelief (C): a yielding load sends nothing to the D-cache; its s1 kills must not hit the store commit that
  // took its pipe-0 slot (no yield: the same as RegNext(dmem_req_fire(w)))
  val mem_ld_sent = widthMap(w => RegNext(dmem_req_fire(w) && !exe_yield(w)))

  for (w <- 0 until memWidth) {
    dmem_req(w).valid := false.B
    dmem_req(w).bits.uop   := NullMicroOp
    dmem_req(w).bits.addr  := 0.U
    dmem_req(w).bits.data  := 0.U
    dmem_req(w).bits.is_hella := false.B

    io.dmem.s1_kill(w) := false.B

    when (will_fire_load_incoming(w) && !exe_yield(w)) { // LSQRelief (C): a yielding load falls through to the store commit
      dmem_req(w).valid      := !exe_tlb_miss(w) && !exe_tlb_uncacheable(w) && !exe_ld_sleep(w) // OrderGuard2
      dmem_req(w).bits.addr  := exe_tlb_paddr(w)
      dmem_req(w).bits.uop   := exe_tlb_uop(w)

      s0_executing_loads(ldq_incoming_idx(w)) := dmem_req_fire(w)
      assert(!ldq_incoming_e(w).bits.executed)
    } .elsewhen (will_fire_load_retry(w)) {
      dmem_req(w).valid      := !exe_tlb_miss(w) && !exe_tlb_uncacheable(w) && !exe_ld_sleep(w) // OrderGuard2
      dmem_req(w).bits.addr  := exe_tlb_paddr(w)
      dmem_req(w).bits.uop   := exe_tlb_uop(w)

      s0_executing_loads(ldq_retry_idx) := dmem_req_fire(w)
      assert(!ldq_retry_e.bits.executed)
    } .elsewhen (will_fire_store_commit(w)) {
      dmem_req(w).valid         := true.B
      dmem_req(w).bits.addr     := stq_commit_e.bits.addr.bits
      dmem_req(w).bits.data     := (new freechips.rocketchip.rocket.StoreGen(
                                    stq_commit_e.bits.uop.mem_size, 0.U,
                                    stq_commit_e.bits.data.bits,
                                    coreDataBytes)).data
      dmem_req(w).bits.uop      := stq_commit_e.bits.uop

      stq_execute_head                     := Mux(dmem_req_fire(w),
                                                WrapInc(stq_execute_head, numStqEntries),
                                                stq_execute_head)

      stq(stq_execute_head).bits.succeeded := false.B

      // LSQRelief (B): the next store joins this request. The merged word has each store's bytes in their natural byte
      // lanes (StoreGen with address 0 replicates the data across the word), the younger store's bytes over the older's;
      // the request carries the union's address and size and the older store's uop (its stq_idx gets the response).
      // execute_head moves past both; a nack of the pair re-fires from its head store (paired again or alone).
      if (enableStorePair) {
        val wA = (new freechips.rocketchip.rocket.StoreGen(stq_commit_e.bits.uop.mem_size, 0.U,
                    stq_commit_e.bits.data.bits, coreDataBytes)).data
        val wB = (new freechips.rocketchip.rocket.StoreGen(stq_pair_e.bits.uop.mem_size, 0.U,
                    stq_pair_e.bits.data.bits, coreDataBytes)).data
        val bm = FillInterleaved(8, pmB)
        when (stq_pair) {
          dmem_req(w).bits.addr          := Cat(stq_commit_e.bits.addr.bits(corePAddrBits-1,3), pmU_off(2,0))
          dmem_req(w).bits.data          := (wB & bm) | (wA & ~bm)
          dmem_req(w).bits.uop.mem_size  := pmU_size
          stq_execute_head               := Mux(dmem_req_fire(w), WrapInc(stq_pair_idx, numStqEntries), stq_execute_head)
          stq(stq_pair_idx).bits.succeeded := false.B
        }
        when (dmem_req_fire(w)) { stq(stq_pair_idx).bits.pair_tail := stq_pair }
      }
    } .elsewhen (will_fire_load_wakeup(w)) {
      dmem_req(w).valid      := true.B
      dmem_req(w).bits.addr  := ldq_wakeup_e.bits.addr.bits
      dmem_req(w).bits.uop   := ldq_wakeup_e.bits.uop

      s0_executing_loads(ldq_wakeup_idx) := dmem_req_fire(w)
      // ReplayWake (B): the re-fire ends a store-data sleep; the next s1 search sets it again if the data is still missing
      if (enableFwdWake) { ldq(ldq_wakeup_idx).bits.fwd_wait := false.B }

      assert(!ldq_wakeup_e.bits.executed && !ldq_wakeup_e.bits.addr_is_virtual)
    } .elsewhen (will_fire_hella_incoming(w)) {
      if (multiHella) assert(hc_state(hc_s1) === h_s1) else assert(hella_state === h_s1)

      dmem_req(w).valid               := !io.hellacache.s1_kill && (!exe_tlb_miss(w) || hella_s1_req.phys)
      dmem_req(w).bits.addr           := exe_tlb_paddr(w)
      dmem_req(w).bits.data           := (new freechips.rocketchip.rocket.StoreGen(
        hella_s1_req.size, 0.U,
        io.hellacache.s1_data.data,
        coreDataBytes)).data
      dmem_req(w).bits.uop.mem_cmd    := hella_s1_req.cmd
      dmem_req(w).bits.uop.mem_size   := hella_s1_req.size
      dmem_req(w).bits.uop.mem_signed := hella_s1_req.signed
      dmem_req(w).bits.is_hella       := true.B

      if (multiHella) {
        dmem_req(w).bits.uop.ldq_idx  := hc_s1 // ParallelWalk: the context, echoed in the response / nack
        hc_paddr(hc_s1) := exe_tlb_paddr(w)
      } else {
        hella_paddr := exe_tlb_paddr(w)
      }
    }
      .elsewhen (will_fire_hella_wakeup(w))
    {
      if (multiHella) assert(hc_rp_vec.asUInt.orR) else assert(hella_state === h_replay)
      dmem_req(w).valid               := true.B
      dmem_req(w).bits.addr           := hella_rp_paddr
      dmem_req(w).bits.data           := (new freechips.rocketchip.rocket.StoreGen(
        hella_rp_req.size, 0.U,
        hella_rp_data.data,
        coreDataBytes)).data
      dmem_req(w).bits.uop.mem_cmd    := hella_rp_req.cmd
      dmem_req(w).bits.uop.mem_size   := hella_rp_req.size
      dmem_req(w).bits.uop.mem_signed := hella_rp_req.signed
      dmem_req(w).bits.is_hella       := true.B
      if (multiHella) { dmem_req(w).bits.uop.ldq_idx := hc_rp } // ParallelWalk
    }

    //-------------------------------------------------------------
    // Write Addr into the LAQ/SAQ
    when (will_fire_load_incoming(w) || will_fire_load_retry(w))
    {
      val ldq_idx = Mux(will_fire_load_incoming(w), ldq_incoming_idx(w), ldq_retry_idx)
      ldq(ldq_idx).bits.addr.valid          := true.B
      ldq(ldq_idx).bits.addr.bits           := Mux(exe_tlb_miss(w), exe_tlb_vaddr(w), exe_tlb_paddr(w))
      ldq(ldq_idx).bits.uop.pdst            := exe_tlb_uop(w).pdst
      ldq(ldq_idx).bits.addr_is_virtual     := exe_tlb_miss(w)
      ldq(ldq_idx).bits.addr_is_uncacheable := exe_tlb_uncacheable(w) && !exe_tlb_miss(w)
      if (dtlbPtqOn && !enableTimingTlbWaitReg) { // DTLBMissQueue: a genuine miss waits on its PTQ entry (or on any
                                                  // completion when the PTQ was full); TimingTlbWaitReg: a cycle later
        ldq(ldq_idx).bits.tlb_wait      := exe_tlb_wait(w)
        ldq(ldq_idx).bits.tlb_wait_idx  := dtlb.io.ptq_wait(w).bits
        ldq(ldq_idx).bits.tlb_wait_full := exe_tlb_wait_full(w)
      }

      assert(!(will_fire_load_incoming(w) && ldq_incoming_e(w).bits.addr.valid),
        "[lsu] Incoming load is overwriting a valid address")
    }

    when (will_fire_sta_incoming(w) || will_fire_stad_incoming(w) || will_fire_sta_retry(w))
    {
      val stq_idx = Mux(will_fire_sta_incoming(w) || will_fire_stad_incoming(w),
        stq_incoming_idx(w), stq_retry_idx)

      stq(stq_idx).bits.addr.valid := !pf_st(w) // Prevent AMOs from executing!
      stq(stq_idx).bits.addr.bits  := Mux(exe_tlb_miss(w), exe_tlb_vaddr(w), exe_tlb_paddr(w))
      stq(stq_idx).bits.uop.pdst   := exe_tlb_uop(w).pdst // Needed for AMOs
      stq(stq_idx).bits.addr_is_virtual := exe_tlb_miss(w)
      stq(stq_idx).bits.addr_is_uncacheable := exe_tlb_uncacheable(w) && !exe_tlb_miss(w) // LSQRelief (B)
      if (dtlbPtqOn && !enableTimingTlbWaitReg) { // DTLBMissQueue (TimingTlbWaitReg: a cycle later, above)
        stq(stq_idx).bits.tlb_wait      := exe_tlb_wait(w)
        stq(stq_idx).bits.tlb_wait_idx  := dtlb.io.ptq_wait(w).bits
        stq(stq_idx).bits.tlb_wait_full := exe_tlb_wait_full(w)
      }

      assert(!(will_fire_sta_incoming(w) && stq_incoming_e(w).bits.addr.valid),
        "[lsu] Incoming store is overwriting a valid address")

    }

    //-------------------------------------------------------------
    // Write data into the STQ
    if (w == 0)
      io.core.fp_stdata.ready := !will_fire_std_incoming(w) && !will_fire_stad_incoming(w)
    val fp_stdata_fire = io.core.fp_stdata.fire && (w == 0).B
    when (will_fire_std_incoming(w) || will_fire_stad_incoming(w) || fp_stdata_fire)
    {
      val sidx = Mux(will_fire_std_incoming(w) || will_fire_stad_incoming(w),
        stq_incoming_idx(w),
        io.core.fp_stdata.bits.uop.stq_idx)
      stq(sidx).bits.data.valid := true.B
      stq_data_wen(sidx)        := true.B // ReplayWake: ends a store-data sleep on this store (STD, STAD, FP data)
      stq(sidx).bits.data.bits  := Mux(will_fire_std_incoming(w) || will_fire_stad_incoming(w),
        exe_req(w).bits.data,
        io.core.fp_stdata.bits.data)
      assert(!(stq(sidx).bits.data.valid),
        "[lsu] Incoming store is overwriting a valid data entry")
    }
  }
  // StoreDataPort-Split: the data half of a split integer store arrives from a store-data unit in the cycle an AGU-port
  // STD would write it; it needs none of the TLB, LCAM, D-cache or ROB-port resources, so it is never refused
  for (k <- 0 until numStdPorts) {
    val sd      = io.core.int_stdata(k)
    val sd_fire = sd.valid && (enableTimingStdWake.B || !IsKilledByBranch(io.core.brupdate, sd.bits.uop)) && !io.core.exception
    when (sd_fire) {
      val sidx = sd.bits.uop.stq_idx
      stq(sidx).bits.data.valid := true.B
      stq(sidx).bits.data.bits  := sd.bits.data
      stq_data_wen(sidx)        := true.B // ReplayWake: ends a store-data sleep on this store
      assert(!stq(sidx).bits.data.valid, "[lsu] StoreDataPort: overwriting valid store data")
      assert(sd.bits.uop.uses_stq && !sd.bits.uop.is_amo, "[lsu] StoreDataPort: not an integer store's data")
    }
  }
  val will_fire_stdf_incoming = io.core.fp_stdata.fire
  require (xLen >= fLen) // for correct SDQ size

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Cache Access Cycle (Mem)
  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Note the DCache may not have accepted our request

  val exe_req_killed = widthMap(w => IsKilledByBranch(io.core.brupdate, exe_req(w).bits.uop))
  val stdf_killed = IsKilledByBranch(io.core.brupdate, io.core.fp_stdata.bits.uop)

  val fired_load_incoming  = widthMap(w => RegNext(will_fire_load_incoming(w) && !exe_req_killed(w)))
  val fired_stad_incoming  = widthMap(w => RegNext(will_fire_stad_incoming(w) && !exe_req_killed(w)))
  val fired_sta_incoming   = widthMap(w => RegNext(will_fire_sta_incoming (w) && !exe_req_killed(w)))
  val fired_std_incoming   = widthMap(w => RegNext(will_fire_std_incoming (w) && !exe_req_killed(w)))
  val fired_stdf_incoming  = RegNext(will_fire_stdf_incoming && !stdf_killed)
  val fired_sfence         = RegNext(will_fire_sfence)
  val fired_release        = RegNext(will_fire_release)
  val fired_load_retry     = widthMap(w => RegNext(will_fire_load_retry   (w) && !IsKilledByBranch(io.core.brupdate, ldq_retry_e.bits.uop)))
  val fired_sta_retry      = widthMap(w => RegNext(will_fire_sta_retry    (w) && !IsKilledByBranch(io.core.brupdate, stq_retry_e.bits.uop)))
  val fired_store_commit   = RegNext(will_fire_store_commit)
  val fired_load_wakeup    = widthMap(w => RegNext(will_fire_load_wakeup  (w) && !IsKilledByBranch(io.core.brupdate, ldq_wakeup_e.bits.uop)))
  val fired_hella_incoming = RegNext(will_fire_hella_incoming)
  val fired_hella_wakeup   = RegNext(will_fire_hella_wakeup)

  val mem_incoming_uop     = RegNext(widthMap(w => UpdateBrMask(io.core.brupdate, exe_req(w).bits.uop)))
  val mem_ldq_incoming_e   = RegNext(widthMap(w => UpdateBrMask(io.core.brupdate, ldq_incoming_e(w))))
  val mem_stq_incoming_e   = RegNext(widthMap(w => UpdateBrMask(io.core.brupdate, stq_incoming_e(w))))
  val mem_ldq_wakeup_e     = RegNext(UpdateBrMask(io.core.brupdate, ldq_wakeup_e))
  val mem_ldq_retry_e      = RegNext(UpdateBrMask(io.core.brupdate, ldq_retry_e))
  val mem_stq_retry_e      = RegNext(UpdateBrMask(io.core.brupdate, stq_retry_e))
  val mem_ldq_e            = widthMap(w =>
                             Mux(fired_load_incoming(w), mem_ldq_incoming_e(w),
                             Mux(fired_load_retry   (w), mem_ldq_retry_e,
                             Mux(fired_load_wakeup  (w), mem_ldq_wakeup_e, (0.U).asTypeOf(Valid(new LDQEntry))))))
  val mem_stq_e            = widthMap(w =>
                             Mux(fired_stad_incoming(w) ||
                                 fired_sta_incoming (w), mem_stq_incoming_e(w),
                             Mux(fired_sta_retry    (w), mem_stq_retry_e, (0.U).asTypeOf(Valid(new STQEntry)))))
  val mem_stdf_uop         = RegNext(UpdateBrMask(io.core.brupdate, io.core.fp_stdata.bits.uop))


  val mem_tlb_miss             = RegNext(exe_tlb_miss)
  val mem_tlb_uncacheable      = RegNext(exe_tlb_uncacheable)
  // LSQRelief (C): a yielding load's searches (lcam_addr) and forward (wb_forward_ld_addr) use its own translated
  // address; pipe 0's D-cache request that cycle is the store commit's
  val mem_paddr                = RegNext(widthMap(w => Mux(exe_yield(w), exe_tlb_paddr(w), dmem_req(w).bits.addr)))
  val mem_ld_sleep             = RegNext(exe_ld_sleep) // OrderGuard2

  // OrderGuard2 (fast STA retry): a retry that missed the DTLB marks its store tlb_retry_wait; the cycle after any
  // DTLB refill clears every mark (the clear wins), so a retry that missed only because it looked up in the refill
  // cycle, or whose page another walk just brought in, retries again at once
  if (enableFastStaRetry) {
    for (w <- 0 until memWidth) {
      when (fired_sta_retry(w) && mem_tlb_miss(w)) {
        stq(RegNext(stq_retry_idx)).bits.tlb_retry_wait := true.B
      }
    }
    when (RegNext(dtlb.io.ptw.resp.valid, false.B)) {
      stq.foreach(_.bits.tlb_retry_wait := false.B)
    }
  }

  // Task 1: Clr ROB busy bit
  val clr_bsy_valid   = RegInit(widthMap(w => false.B))
  val clr_bsy_rob_idx = Reg(Vec(memWidth, UInt(robAddrSz.W)))
  val clr_bsy_brmask  = Reg(Vec(memWidth, UInt(maxBrCount.W)))

  for (w <- 0 until memWidth) {
    clr_bsy_valid   (w) := false.B
    clr_bsy_rob_idx (w) := 0.U
    clr_bsy_brmask  (w) := 0.U


    when (fired_stad_incoming(w)) {
      clr_bsy_valid   (w) := mem_stq_incoming_e(w).valid           &&
                            !mem_tlb_miss(w)                       &&
                            !mem_stq_incoming_e(w).bits.uop.is_amo &&
                            !IsKilledByBranch(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
      clr_bsy_rob_idx (w) := mem_stq_incoming_e(w).bits.uop.rob_idx
      clr_bsy_brmask  (w) := GetNewBrMask(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
    } .elsewhen (fired_sta_incoming(w)) {
      clr_bsy_valid   (w) := mem_stq_incoming_e(w).valid            &&
                             mem_stq_incoming_e(w).bits.data.valid  &&
                            !mem_tlb_miss(w)                        &&
                            !mem_stq_incoming_e(w).bits.uop.is_amo  &&
                            !IsKilledByBranch(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
      clr_bsy_rob_idx (w) := mem_stq_incoming_e(w).bits.uop.rob_idx
      clr_bsy_brmask  (w) := GetNewBrMask(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
    } .elsewhen (fired_std_incoming(w)) {
      clr_bsy_valid   (w) := mem_stq_incoming_e(w).valid                 &&
                             mem_stq_incoming_e(w).bits.addr.valid       &&
                            !mem_stq_incoming_e(w).bits.addr_is_virtual  &&
                            !mem_stq_incoming_e(w).bits.uop.is_amo       &&
                            !IsKilledByBranch(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
      clr_bsy_rob_idx (w) := mem_stq_incoming_e(w).bits.uop.rob_idx
      clr_bsy_brmask  (w) := GetNewBrMask(io.core.brupdate, mem_stq_incoming_e(w).bits.uop)
    } .elsewhen (fired_sfence(w)) {
      clr_bsy_valid   (w) := (w == 0).B // SFence proceeds down all paths, only allow one to clr the rob
      clr_bsy_rob_idx (w) := mem_incoming_uop(w).rob_idx
      clr_bsy_brmask  (w) := GetNewBrMask(io.core.brupdate, mem_incoming_uop(w))
    } .elsewhen (fired_sta_retry(w)) {
      clr_bsy_valid   (w) := mem_stq_retry_e.valid            &&
                             mem_stq_retry_e.bits.data.valid  &&
                            !mem_tlb_miss(w)                  &&
                            !mem_stq_retry_e.bits.uop.is_amo  &&
                            !IsKilledByBranch(io.core.brupdate, mem_stq_retry_e.bits.uop)
      clr_bsy_rob_idx (w) := mem_stq_retry_e.bits.uop.rob_idx
      clr_bsy_brmask  (w) := GetNewBrMask(io.core.brupdate, mem_stq_retry_e.bits.uop)
    }

    io.core.clr_bsy(w).valid := clr_bsy_valid(w) &&
                               !IsKilledByBranch(io.core.brupdate, clr_bsy_brmask(w)) &&
                               !io.core.exception && !RegNext(io.core.exception) && !RegNext(RegNext(io.core.exception))
    io.core.clr_bsy(w).bits  := clr_bsy_rob_idx(w)
  }

  val stdf_clr_bsy_valid   = RegInit(false.B)
  val stdf_clr_bsy_rob_idx = Reg(UInt(robAddrSz.W))
  val stdf_clr_bsy_brmask  = Reg(UInt(maxBrCount.W))
  stdf_clr_bsy_valid   := false.B
  stdf_clr_bsy_rob_idx := 0.U
  stdf_clr_bsy_brmask  := 0.U
  when (fired_stdf_incoming) {
    val s_idx = mem_stdf_uop.stq_idx
    stdf_clr_bsy_valid   := stq(s_idx).valid                 &&
                            stq(s_idx).bits.addr.valid       &&
                            !stq(s_idx).bits.addr_is_virtual &&
                            !stq(s_idx).bits.uop.is_amo      &&
                            !IsKilledByBranch(io.core.brupdate, mem_stdf_uop)
    stdf_clr_bsy_rob_idx := mem_stdf_uop.rob_idx
    stdf_clr_bsy_brmask  := GetNewBrMask(io.core.brupdate, mem_stdf_uop)
  }



  io.core.clr_bsy(memWidth).valid := stdf_clr_bsy_valid &&
                                    !IsKilledByBranch(io.core.brupdate, stdf_clr_bsy_brmask) &&
                                    !io.core.exception && !RegNext(io.core.exception) && !RegNext(RegNext(io.core.exception))
  io.core.clr_bsy(memWidth).bits  := stdf_clr_bsy_rob_idx

  // StoreDataPort-Split: a store-data port clears its store's ROB busy bit the cycle after the data write, from the live
  // STQ entry (address valid and translated, not an AMO, not killed), registered: the FP store-data protocol above.
  // The STA's own clear is computed from the entry captured in its execute cycle and fires only if the data was
  // already there, so exactly one of the two fires whatever the order (data first, address first, or an STA retry in
  // the data-write cycle); rob.scala asserts on a second clear.
  for (k <- 0 until numStdPorts) {
    val sd           = io.core.int_stdata(k)
    val sd_fired     = RegNext(sd.valid && (enableTimingStdWake.B || !IsKilledByBranch(io.core.brupdate, sd.bits.uop)) && !io.core.exception, false.B)
    val sd_uop       = RegNext(UpdateBrMask(io.core.brupdate, sd.bits.uop))
    val std_clr_valid   = RegInit(false.B)
    val std_clr_rob_idx = Reg(UInt(robAddrSz.W))
    val std_clr_brmask  = Reg(UInt(maxBrCount.W))
    std_clr_valid   := false.B
    std_clr_rob_idx := 0.U
    std_clr_brmask  := 0.U
    when (sd_fired) {
      val s_idx = sd_uop.stq_idx
      std_clr_valid   := stq(s_idx).valid                 &&
                         stq(s_idx).bits.addr.valid       &&
                         !stq(s_idx).bits.addr_is_virtual &&
                         !stq(s_idx).bits.uop.is_amo      &&
                         !IsKilledByBranch(io.core.brupdate, sd_uop)
      std_clr_rob_idx := sd_uop.rob_idx
      std_clr_brmask  := GetNewBrMask(io.core.brupdate, sd_uop)
    }
    io.core.clr_bsy(memWidth + 1 + k).valid := std_clr_valid &&
                                               !IsKilledByBranch(io.core.brupdate, std_clr_brmask) &&
                                               !io.core.exception && !RegNext(io.core.exception) &&
                                               !RegNext(RegNext(io.core.exception))
    io.core.clr_bsy(memWidth + 1 + k).bits  := std_clr_rob_idx
  }



  // Task 2: Do LD-LD. ST-LD searches for ordering failures
  //         Do LD-ST search for forwarding opportunities
  // We have the opportunity to kill a request we sent last cycle. Use it wisely!

  // We translated a store last cycle
  val do_st_search = widthMap(w => (fired_stad_incoming(w) || fired_sta_incoming(w) || fired_sta_retry(w)) && !mem_tlb_miss(w))
  // We translated a load last cycle
  val do_ld_search = widthMap(w => ((fired_load_incoming(w) || fired_load_retry(w)) && !mem_tlb_miss(w) &&
                                    !mem_ld_sleep(w)) || // OrderGuard2: a sleeping load does no search
                     fired_load_wakeup(w))
  // We are making a local line visible to other harts
  val do_release_search = widthMap(w => fired_release(w))

  // Store addrs don't go to memory yet, get it from the TLB response
  // Load wakeups don't go through TLB, get it through memory
  // Load incoming and load retries go through both

  // TimingLcamReg: the search address is registered at the end of the exe stage (a store / STA retry / yielding
  // load: its translated address, else the D-cache request's; the kill in fired_* does not matter, a killed op does
  // no search), so the s1 LDQ / STQ comparators start from one flop per bit instead of the high-fanout fired_*
  // select and the release mux. The release search compares its registered line address per LDQ entry on its own.
  val lcam_addr_q = RegNext(widthMap(w => Mux(will_fire_stad_incoming(w) || will_fire_sta_incoming(w) ||
                                              will_fire_sta_retry(w) || exe_yield(w),
                                              exe_tlb_paddr(w), dmem_req(w).bits.addr)))
  val rel_addr_q  = RegNext(io.dmem.release.bits.address)
  val lcam_addr  = if (enableLcamReg) lcam_addr_q else
                   widthMap(w => Mux(fired_stad_incoming(w) || fired_sta_incoming(w) || fired_sta_retry(w),
                                     RegNext(exe_tlb_paddr(w)),
                                     Mux(fired_release(w), RegNext(io.dmem.release.bits.address),
                                         mem_paddr(w))))
  val lcam_uop   = widthMap(w => Mux(do_st_search(w), mem_stq_e(w).bits.uop,
                                 Mux(do_ld_search(w), mem_ldq_e(w).bits.uop, NullMicroOp)))

  val lcam_mask  = widthMap(w => GenByteMask(lcam_addr(w), lcam_uop(w).mem_size))
  val lcam_st_dep_mask = widthMap(w => mem_ldq_e(w).bits.st_dep_mask)
  val lcam_is_release = widthMap(w => fired_release(w))
  val lcam_ldq_idx  = widthMap(w =>
                      Mux(fired_load_incoming(w), mem_incoming_uop(w).ldq_idx,
                      Mux(fired_load_wakeup  (w), RegNext(ldq_wakeup_idx),
                      Mux(fired_load_retry   (w), RegNext(ldq_retry_idx), 0.U))))
  val lcam_stq_idx  = widthMap(w =>
                      Mux(fired_stad_incoming(w) ||
                          fired_sta_incoming (w), mem_incoming_uop(w).stq_idx,
                      Mux(fired_sta_retry    (w), RegNext(stq_retry_idx), 0.U)))

  val can_forward = WireInit(widthMap(w =>
    Mux(fired_load_incoming(w) || fired_load_retry(w), !mem_tlb_uncacheable(w),
      !ldq(lcam_ldq_idx(w)).bits.addr_is_uncacheable)))

  // Mask of stores which we conflict on address with
  val ldst_addr_matches    = WireInit(widthMap(w => VecInit((0 until numStqEntries).map(x=>false.B))))
  // Mask of stores which we can forward from
  val ldst_forward_matches = WireInit(widthMap(w => VecInit((0 until numStqEntries).map(x=>false.B))))

  val failed_loads     = WireInit(VecInit((0 until numLdqEntries).map(x=>false.B))) // Loads which we will report as failures (throws a mini-exception)
  // TimingXcptSearcher: the loads failed by a load's search (an older load found them executed and observed)
  val ll_fail          = WireInit(VecInit((0 until numLdqEntries).map(x=>false.B)))
  // OrderGuard2 (store sets): per pipe, the loads this pipe's store search found to have failed (training)
  val st_fail          = WireInit(widthMap(w => VecInit((0 until numLdqEntries).map(x=>false.B))))
  val nacking_loads    = WireInit(VecInit((0 until numLdqEntries).map(x=>false.B))) // Loads which are being nacked by dcache in the next stage

  val s1_executing_loads = RegNext(s0_executing_loads)
  val s1_set_execute     = WireInit(s1_executing_loads)

  val mem_forward_valid   = Wire(Vec(memWidth, Bool()))
  val mem_forward_ldq_idx = lcam_ldq_idx
  val mem_forward_ld_addr = lcam_addr
  val mem_forward_stq_idx = Wire(Vec(memWidth, UInt(log2Ceil(numStqEntries).W)))
  val mem_forward_stalled = Wire(Vec(memWidth, Bool()))

  // TimingStldNack: a forward that the LD-LD search below stops for an older load nacked this cycle (s1_nack_fwd_kill)
  // is dropped here, at the writeback register, instead of through can_forward in the s1 search
  val s1_nack_fwd_kill    = WireInit(widthMap(w => false.B))
  val wb_forward_valid    = RegNext(if (enableStldNackWb) widthMap(w => mem_forward_valid(w) && !s1_nack_fwd_kill(w))
                                    else mem_forward_valid)
  val wb_forward_ldq_idx  = RegNext(mem_forward_ldq_idx)
  val wb_forward_ld_addr  = RegNext(mem_forward_ld_addr)
  val wb_forward_stq_idx  = RegNext(mem_forward_stq_idx)

  for (i <- 0 until numLdqEntries) {
    val l_valid = ldq(i).valid
    val l_bits  = ldq(i).bits
    val l_addr  = ldq(i).bits.addr.bits
    val l_mask  = GenByteMask(l_addr, l_bits.uop.mem_size)

    val l_forwarders      = widthMap(w => wb_forward_valid(w) && wb_forward_ldq_idx(w) === i.U)
    val l_is_forwarding   = l_forwarders.reduce(_||_)
    val l_forward_stq_idx = Mux(l_is_forwarding, Mux1H(l_forwarders, wb_forward_stq_idx), l_bits.forward_stq_idx)


    val block_addr_matches = widthMap(w => lcam_addr(w) >> blockOffBits === l_addr >> blockOffBits)
    val dword_addr_matches = widthMap(w => block_addr_matches(w) && lcam_addr(w)(blockOffBits-1,3) === l_addr(blockOffBits-1,3))
    val rel_addr_matches   = widthMap(w => if (enableLcamReg) rel_addr_q >> blockOffBits === l_addr >> blockOffBits
                                           else block_addr_matches(w)) // TimingLcamReg: the release's own compare
    val mask_match   = widthMap(w => (l_mask & lcam_mask(w)) === l_mask)
    val mask_overlap = widthMap(w => (l_mask & lcam_mask(w)).orR)

    // Searcher is a store
    for (w <- 0 until memWidth) {

      when (do_release_search(w) &&
            l_valid              &&
            l_bits.addr.valid    &&
            rel_addr_matches(w)) {
        // This load has been observed, so if a younger load to the same address has not
        // executed yet, this load must be squashed
        ldq(i).bits.observed := true.B
      } .elsewhen (do_st_search(w)                                                                                                &&
                   l_valid                                                                                                        &&
                   l_bits.addr.valid                                                                                              &&
                   (l_bits.executed || l_bits.succeeded || l_is_forwarding)                                                       &&
                   !l_bits.addr_is_virtual                                                                                        &&
                   l_bits.st_dep_mask(lcam_stq_idx(w))                                                                            &&
                   dword_addr_matches(w)                                                                                          &&
                   mask_overlap(w)) {

        val forwarded_is_older = IsOlder(l_forward_stq_idx, lcam_stq_idx(w), l_bits.youngest_stq_idx)
        // We are older than this load, which overlapped us.
        when (!l_bits.forward_std_val || // If the load wasn't forwarded, it definitely failed
          ((l_forward_stq_idx =/= lcam_stq_idx(w)) && forwarded_is_older)) { // If the load forwarded from us, we might be ok
          ldq(i).bits.order_fail := true.B
          failed_loads(i)        := true.B
          st_fail(w)(i)          := true.B // OrderGuard2: store-set training
        }
      } .elsewhen (do_ld_search(w)            &&
                   l_valid                    &&
                   l_bits.addr.valid          &&
                   !l_bits.addr_is_virtual    &&
                   dword_addr_matches(w)      &&
                   mask_overlap(w)) {
        val searcher_is_older = IsOlder(lcam_ldq_idx(w), i.U, ldq_head)
        when (searcher_is_older) {
          when ((l_bits.executed || l_bits.succeeded || l_is_forwarding) &&
                !s1_executing_loads(i) && // If the load is proceeding in parallel we don't need to kill it
                l_bits.observed) {        // Its only a ordering failure if the cache line was observed between the younger load and us
            ldq(i).bits.order_fail := true.B
            failed_loads(i)        := true.B
            ll_fail(i)             := true.B // TimingXcptSearcher
          }
        } .elsewhen (lcam_ldq_idx(w) =/= i.U) {
          // The load is older, and either it hasn't executed, it was nacked, or it is ignoring its response
          // we need to kill ourselves, and prevent forwarding
          val older_nacked_prev = RegNext(nacking_loads(i))
          val older_nacked = nacking_loads(i) || older_nacked_prev
          // ReplayWake (A): an older load executing in s1 this cycle (its dcache request was accepted at s0, so both
          // read the cache in the same cycle or miss into the same line) does not kill this one. If the older one is
          // killed or nacked later and re-executes, its own search (searcher_is_older above) fails this load when the
          // line was observed (released) in between: the same backstop the opposite case relies on.
          val older_parallel = enableLdLdParallel.B && s1_executing_loads(i)
          val older_pending  = !(l_bits.executed || l_bits.succeeded) && !older_parallel
          // TimingLdNackPrev (timing): only the registered nack (older_nacked_prev) kills the searcher here; a load
          // nacked earlier has executed = false, so older_pending kills for it. This cycle's nack of the older load
          // (nacking_loads: the D-cache's s2 MSHR-accept decision) went through all 2 x 64 search terms into
          // every entry's s1_set_execute -> executed and the D-cache s1 kill. The searcher goes on as it does beside
          // an older load executing in s1 (older_parallel): when the nacked load re-executes, its own search
          // (searcher_is_older) fails this one if the line was observed in between. Forwarding still stops for it
          // (can_forward / TimingStldNack's s1_nack_fwd_kill below are unchanged).
          val older_nacked_kill = if (enableTimingLdNackPrev) older_nacked_prev else older_nacked
          when (older_pending || older_nacked_kill) {
            s1_set_execute(lcam_ldq_idx(w))    := false.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
          }
          // TimingStldNack: this cycle's nack (nacking_loads, the D-cache's s2 decision) stops the forward at writeback
          // (s1_nack_fwd_kill); can_forward, which gates the whole s1 forward search, sees only the registered nack
          when (older_pending || (if (enableStldNackWb) older_nacked_prev else older_nacked)) {
            can_forward(w)                     := false.B
          }
          if (enableStldNackWb) { when (nacking_loads(i)) { s1_nack_fwd_kill(w) := true.B } }
        }
      }
    }
  }

  for (i <- 0 until numStqEntries) {
    val s_addr = stq(i).bits.addr.bits
    val s_uop  = stq(i).bits.uop
    val dword_addr_matches = widthMap(w =>
                             ( stq(i).bits.addr.valid      &&
                              !stq(i).bits.addr_is_virtual &&
                              (s_addr(corePAddrBits-1,3) === lcam_addr(w)(corePAddrBits-1,3))))
    // OrderGuard2 (guard): an older store whose STA issued but missed the DTLB holds its virtual address; its page
    // offset equals its physical one, so compare the page-offset dword (bits [corePgIdxBits-1:3]). addr.valid
    // excludes fences (they keep a stale addr_is_virtual).
    val virt_dword_matches = widthMap(w => enableUntranslatedStoreGuard.B &&
                             stq(i).bits.addr.valid && stq(i).bits.addr_is_virtual &&
                             (s_addr(corePgIdxBits-1,3) === lcam_addr(w)(corePgIdxBits-1,3)))
    val write_mask = GenByteMask(s_addr, s_uop.mem_size)
    if (enableStldNackWb) {
      // TimingStldNack: the same matches as below, with ldst_addr_matches built without can_forward (it reaches
      // the forwarding age logic, the STQ muxes and the wait_st / fwd_wait updates). A full byte-mask match always
      // overlaps (lcam_mask is never 0), so a forwardable store is an overlapping physical match either way.
      for (w <- 0 until memWidth) {
        when (do_ld_search(w) && stq(i).valid && lcam_st_dep_mask(w)(i)) {
          val overlap = (lcam_mask(w) & write_mask) =/= 0.U
          when ((overlap && (dword_addr_matches(w) || virt_dword_matches(w))) || s_uop.is_fence || s_uop.is_amo) {
            ldst_addr_matches(w)(i)            := true.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
            s1_set_execute(lcam_ldq_idx(w))    := false.B
          }
          when (overlap && ((lcam_mask(w) & write_mask) === lcam_mask(w)) && !s_uop.is_fence && !s_uop.is_amo &&
                dword_addr_matches(w) && can_forward(w)) {
            ldst_forward_matches(w)(i)         := true.B
          }
        }
      }
    } else {
      for (w <- 0 until memWidth) {
        when (do_ld_search(w) && stq(i).valid && lcam_st_dep_mask(w)(i)) {
          when (((lcam_mask(w) & write_mask) === lcam_mask(w)) && !s_uop.is_fence && !s_uop.is_amo && dword_addr_matches(w) && can_forward(w))
          {
            ldst_addr_matches(w)(i)            := true.B
            ldst_forward_matches(w)(i)         := true.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
            s1_set_execute(lcam_ldq_idx(w))    := false.B
          }
            .elsewhen (((lcam_mask(w) & write_mask) =/= 0.U) && dword_addr_matches(w))
          {
            ldst_addr_matches(w)(i)            := true.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
            s1_set_execute(lcam_ldq_idx(w))    := false.B
          }
            .elsewhen (((lcam_mask(w) & write_mask) =/= 0.U) && virt_dword_matches(w))
          {
            // OrderGuard2 (guard): a conflict without forwarding, like a partial overlap; the load sleeps on this
            // store (set after forwarding_idx below) until it translates
            ldst_addr_matches(w)(i)            := true.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
            s1_set_execute(lcam_ldq_idx(w))    := false.B
          }
            .elsewhen (s_uop.is_fence || s_uop.is_amo)
          {
            ldst_addr_matches(w)(i)            := true.B
            io.dmem.s1_kill(w)                 := mem_ld_sent(w) // LSQRelief (C): was RegNext(dmem_req_fire(w))
            s1_set_execute(lcam_ldq_idx(w))    := false.B
          }
        }
      }
    }
  }

  // Set execute bit in LDQ
  for (i <- 0 until numLdqEntries) {
    when (s1_set_execute(i)) { ldq(i).bits.executed := true.B }
  }

  // SafeLoadPick: train a cycle after each IQ-fired load's s1 STQ search (registered here, so the search cone only
  // gains one OR into a flop): an older store overlapping its address (forwardable or not; not the fence / AMO match
  // terms) or a store-set sleep counts as a dependence. A load that missed the DTLB does not train (it retries).
  if (enableSafeLoadPick) {
    val fa_mask = VecInit(stq.map(e => e.bits.uop.is_fence || e.bits.uop.is_amo)).asUInt
    val ldp_tr_v   = RegNext(widthMap(w => fired_load_incoming(w) && (mem_ld_sleep(w) || !mem_tlb_miss(w))),
                             VecInit(Seq.fill(memWidth)(false.B)))
    val ldp_tr_hit = RegNext(widthMap(w => mem_ld_sleep(w) || (ldst_addr_matches(w).asUInt & ~fa_mask).orR))
    val ldp_tr_idx = RegNext(widthMap(w => ldpIdx(mem_incoming_uop(w).debug_pc)))
    for (w <- 0 until memWidth) {
      when (ldp_tr_v(w)) {
        val c = ldp_ctr.get(ldp_tr_idx(w))
        ldp_ctr.get(ldp_tr_idx(w)) := Mux(ldp_tr_hit(w), Mux(c >= 2.U, 3.U, c + 2.U), Mux(c === 0.U, 0.U, c - 1.U))
      }
    }
  }
  io.core.ldq_no_jump := (if (enableSafeLoadPick) VecInit(ldq.map(_.bits.no_jump)).asUInt else 0.U)

  // Find the youngest store which the load is dependent on
  val forwarding_age_logic = Seq.fill(memWidth) { Module(new ForwardingAgeLogic(numStqEntries)) }
  for (w <- 0 until memWidth) {
    forwarding_age_logic(w).io.addr_matches    := ldst_addr_matches(w).asUInt
    forwarding_age_logic(w).io.youngest_st_idx := lcam_uop(w).stq_idx
  }
  val forwarding_idx = widthMap(w => forwarding_age_logic(w).io.forwarding_idx)

  // Forward if st-ld forwarding is possible from the writemask and loadmask
  mem_forward_valid       := widthMap(w =>
                                  (ldst_forward_matches(w)(forwarding_idx(w))        &&
                                 !IsKilledByBranch(io.core.brupdate, lcam_uop(w))    &&
                                 !io.core.exception && !RegNext(io.core.exception)))
  mem_forward_stq_idx     := forwarding_idx
  mem_forward_stalled     := widthMap(w => ldst_addr_matches(w).reduce(_||_) &&
                                           !(mem_forward_valid(w) && !s1_nack_fwd_kill(w))) // TimingStldNack

  // OrderGuard2 (guard): a load whose youngest conflicting older store still holds a virtual address sleeps on it
  // (it stays !executed, and ldWaiting keeps it out of the LDQ wakeup until the store translates or drains). It then
  // re-fires, finds the store by physical address and forwards or reads the cache as usual. A virtual store never
  // forwards, so the forwarding age logic's youngest match is the store to wait for.
  if (enableUntranslatedStoreGuard) {
    for (w <- 0 until memWidth) {
      val fwd_st = stq(forwarding_idx(w)).bits
      // TimingStldNack: a virtual store never forwards (dword_addr_matches needs a physical address), so with one as
      // the youngest match mem_forward_stalled is just "any address match"; this keeps the forward decision off it
      val og_stalled = if (enableStldNackWb) ldst_addr_matches(w).reduce(_||_) else mem_forward_stalled(w)
      when (do_ld_search(w) && og_stalled && fwd_st.addr.valid && fwd_st.addr_is_virtual) {
        ldq(lcam_ldq_idx(w)).bits.wait_st_valid := true.B
        ldq(lcam_ldq_idx(w)).bits.wait_st_idx   := forwarding_idx(w)
      }
    }
  }
  // ReplayWake (B): a load whose youngest matching older store (a real store, not a fence or AMO) has no data and is
  // not writing it this cycle sleeps on that store until its data is coming (fwdWaiting); this replaces polling it
  // every ~3 cycles. A virtual-address guard match also sets wait_st_* above; both sleeps must end before the load is
  // eligible again. A forward dropped because a dcache response takes the pipe just re-fires as before.
  if (enableFwdWake) {
    for (w <- 0 until memWidth) {
      val f_idx = forwarding_idx(w)
      val f_st  = stq(f_idx)
      when (do_ld_search(w) && ldst_addr_matches(w).reduce(_||_) && f_st.valid && !f_st.bits.data.valid &&
            !stq_data_wen(f_idx) && !f_st.bits.uop.is_fence && !f_st.bits.uop.is_amo) {
        ldq(lcam_ldq_idx(w)).bits.fwd_wait     := true.B
        ldq(lcam_ldq_idx(w)).bits.fwd_wait_idx := f_idx
      }
    }
  }
  // TMA observability counters (architecturally invisible): register the per-event
  // bit-vectors one cycle BEFORE the Wallace PopCount. This pulls the wide popcount and
  // the core-side 64b accumulate off the deep dcache-nack launch path (s2_req -> MSHR
  // nack -> nacking_loads). A 1-cycle attribution delay on a free-running stat counter is
  // functionally exact; the functional uses of these vectors (replay, exceptions) are
  // untouched.
  val nacking_loads_perf  = RegNext(nacking_loads, VecInit(Seq.fill(numLdqEntries)(false.B)))
  // RefireSlot: a load the D-cache nacked gets no hold (MSHR-full polling never costs mem-IQ slots); a cycle late is
  // harmless (the block masks keep a just-nacked load out of the select that cycle)
  if (enableRefireSlot) {
    for (i <- 0 until numLdqEntries) { when (nacking_loads_perf(i) && ldq(i).valid) { ldq(i).bits.hold_used := true.B } }
  }
  val failed_loads_perf   = RegNext(failed_loads,  VecInit(Seq.fill(numLdqEntries)(false.B)))
  val will_fire_lwk_perf  = RegNext(will_fire_load_wakeup, VecInit(Seq.fill(memWidth)(false.B)))
  val mem_fwd_stall_perf  = RegNext(mem_forward_stalled.reduce(_||_), false.B)
  perfStldForwardStall    := mem_fwd_stall_perf.asUInt
  perfStldForwardWakeupRetry := PopCount(will_fire_lwk_perf)
  perfLoadOrderingFailure := PopCount(failed_loads_perf)
  perfLoadNackRetry       := PopCount(nacking_loads_perf)

  // Avoid deadlock with a 1-w LSU prioritizing load wakeups > store commits
  // On a 2W machine, load wakeups and store commits occupy separate pipelines,
  // so only add this logic for 1-w LSU
  if (memWidth == 1) {
    // Wakeups may repeatedly find a st->ld addr conflict and fail to forward,
    // repeated wakeups may block the store from ever committing
    // Disallow load wakeups 1 cycle after this happens to allow the stores to drain
    when (RegNext(ldst_addr_matches(0).reduce(_||_) && !mem_forward_valid(0))) {
      block_load_wakeup := true.B
    }

    // If stores remain blocked for 15 cycles, block load wakeups to get a store through
    val store_blocked_counter = Reg(UInt(4.W))
    when (will_fire_store_commit(0) || !can_fire_store_commit(0)) {
      store_blocked_counter := 0.U
    } .elsewhen (can_fire_store_commit(0) && !will_fire_store_commit(0)) {
      store_blocked_counter := Mux(store_blocked_counter === 15.U, 15.U, store_blocked_counter + 1.U)
    }
    when (store_blocked_counter === 15.U) {
      block_load_wakeup := true.B
    }
  }
  perfStldBlockLoadWakeup := block_load_wakeup.asUInt


  // Task 3: Clr unsafe bit in ROB for succesful translations
  //         Delay this a cycle to avoid going ahead of the exception broadcast
  //         The unsafe bit is cleared on the first translation, so no need to fire for load wakeups
  for (w <- 0 until memWidth) {
    io.core.clr_unsafe(w).valid := RegNext((do_st_search(w) || do_ld_search(w)) && !fired_load_wakeup(w)) && false.B
    io.core.clr_unsafe(w).bits  := RegNext(lcam_uop(w).rob_idx)
  }

  // detect which loads get marked as failures, but broadcast to the ROB the oldest failing load
  // TODO encapsulate this in an age-based  priority-encoder
  //   val l_idx = AgePriorityEncoder((Vec(Vec.tabulate(numLdqEntries)(i => failed_loads(i) && i.U >= laq_head)
  //   ++ failed_loads)).asUInt)
  val r_xcpt_valid = RegInit(false.B)
  val r_xcpt       = Reg(new Exception)
  val lx_uop       = WireInit(r_xcpt.uop) // the reported uop (TimingXcptOH: read from the LDQ in the report cycle)

  if (enableXcptSearcher) {
    // TimingXcptSearcher: no age select of this cycle's failing loads behind the searches.
    // - A non-AMO store whose search fails loads is reported itself (MINI_EXCEPTION_MEM_ORDERING: the ROB refetches
    //   from the store, which flushes the failing loads, all younger). The store is uncommitted: its ROB busy bit
    //   clears no earlier than this report reaches the ROB (clr_bsy is registered like r_xcpt). Its uop is the
    //   registered mem-stage STQ entry; only the per-pipe "failed any" is late.
    // - Load-load failures (an older load's search) and AMO-store failures are registered per LDQ entry and the
    //   oldest live one is reported a cycle later. The searching load / AMO is older and commits no earlier than its
    //   writeback (two cycles after the search; an AMO waits for its D-cache answer), so the failing load is still
    //   uncommitted when the report marks it. (Reporting the searcher would replay an MMIO load or an AMO.)
    // - The memory exceptions of this cycle's mem-stage ops, as before.
    // The oldest valid one is reported; on a tie (a store's own exception) the memory exception wins.
    val amo_fail  = VecInit((0 until numLdqEntries).map(i =>
                      (0 until memWidth).map(w => st_fail(w)(i) && mem_stq_e(w).bits.uop.is_amo).reduce(_||_)))
    val dl_fail_r = RegNext(VecInit((0 until numLdqEntries).map(i => (ll_fail(i) || amo_fail(i)) && !io.core.exception)),
                            VecInit(Seq.fill(numLdqEntries)(false.B)))
    val dl_live   = VecInit((0 until numLdqEntries).map(i =>
                      dl_fail_r(i) && ldq(i).valid && !IsKilledByBranch(io.core.brupdate, ldq(i).bits.uop)))
    val dl_valid  = dl_live.reduce(_||_)
    val dl_oh_w   = PriorityEncoderOH((VecInit(VecInit.tabulate(numLdqEntries)(i => dl_live(i) && i.U >= ldq_head) ++
                                       dl_live)).asUInt)
    val dl_oh     = dl_oh_w(numLdqEntries-1, 0) | dl_oh_w(2*numLdqEntries-1, numLdqEntries)
    val dl_uop    = Mux1H(dl_oh, ldq.map(_.bits.uop))

    val mx_valid  = mem_xcpt_valid && !IsKilledByBranch(io.core.brupdate, mem_xcpt_uop)
    val e_use_mx  = mx_valid && (!dl_valid || IsOlder(mem_xcpt_uop.rob_idx, dl_uop.rob_idx, io.core.rob_head_idx))
    val e_valid   = mx_valid || dl_valid
    val e_uop     = Mux(e_use_mx, mem_xcpt_uop, dl_uop)
    val e_cause   = Mux(e_use_mx, mem_xcpt_cause, MINI_EXCEPTION_MEM_ORDERING)

    val st_uop    = widthMap(w => mem_stq_e(w).bits.uop)
    val st_valid  = widthMap(w => st_fail(w).asUInt.orR && !st_uop(w).is_amo &&
                                  !IsKilledByBranch(io.core.brupdate, st_uop(w)))
    // the age terms are register-only; a store is chosen when strictly older than every other valid candidate
    val st_sel    = widthMap(w => st_valid(w) &&
                      (!e_valid || IsOlder(st_uop(w).rob_idx, e_uop.rob_idx, io.core.rob_head_idx)) &&
                      (0 until memWidth).filter(_ != w).map(v => !st_valid(v) ||
                        IsOlder(st_uop(w).rob_idx, st_uop(v).rob_idx, io.core.rob_head_idx)).foldLeft(true.B)(_&&_))
    val any_st    = st_sel.reduce(_||_)
    // branch masks updated before the late select
    val st_uop_u  = widthMap(w => { val u = WireInit(st_uop(w)); u.br_mask := GetNewBrMask(io.core.brupdate, st_uop(w)); u })
    val e_uop_u   = WireInit(e_uop)
    e_uop_u.br_mask := GetNewBrMask(io.core.brupdate, e_uop)

    r_xcpt_valid       := (e_valid || st_valid.reduce(_||_)) && !io.core.exception
    r_xcpt.uop         := Mux1H(st_sel :+ !any_st, st_uop_u :+ e_uop_u)
    r_xcpt.cause       := Mux(any_st, MINI_EXCEPTION_MEM_ORDERING, e_cause)
    r_xcpt.badvaddr    := mem_xcpt_vaddr
  } else {
    // TimingLsuXcpt: failing loads killed by this cycle's branch resolution drop out before the age select (each LDQ
    // entry's kill is its registered br_mask against the b1 mask). If the oldest failing load is killed, so is every
    // younger failing load and the younger of the two exception sources, so the report's valid needs no kill check of
    // the selected uop (the failed_loads -> age select -> 64-entry uop mux -> IsOlder -> kill chain into r_xcpt_valid).
    // TimingXcptOH reads the selected load's uop a cycle later, when this cycle's kill is no longer visible in its mask,
    // so it needs the kill applied here (TimingLsuXcpt's per-entry filter)
    val xcptKill    = enableLsuXcptKill || enableTimingXcptOH
    val failed_live = if (xcptKill) VecInit((0 until numLdqEntries).map(i =>
                        failed_loads(i) && !IsKilledByBranch(io.core.brupdate, ldq(i).bits.uop))) else failed_loads
    val temp_bits = (VecInit(VecInit.tabulate(numLdqEntries)(i =>
      failed_live(i) && i.U >= ldq_head) ++ failed_live)).asUInt
    val l_idx = PriorityEncoder(temp_bits)

    // one exception port, but multiple causes!
    // - 1) the incoming store-address finds a faulting load (it is by definition younger)
    // - 2) the incoming load or store address is excepting. It must be older and thus takes precedent.

    val ld_xcpt_valid = failed_live.reduce(_|_)
    // TimingLsuXcpt: the oldest failing load's uop by a one-hot select (no encode / decode), and the choice between the
    // two exception sources without a compare behind that select: the incoming memory exception is older than the oldest
    // failing load iff it is older than every failing load, compared per LDQ entry beside the age select (same value)
    val l_oh_wide     = PriorityEncoderOH(temp_bits)
    val l_oh          = l_oh_wide(numLdqEntries-1, 0) | l_oh_wide(2*numLdqEntries-1, numLdqEntries)
    val ld_xcpt_uop   = if (xcptKill) Mux1H(l_oh, ldq.map(_.bits.uop))
                        else ldq(Mux(l_idx >= numLdqEntries.U, l_idx - numLdqEntries.U, l_idx)).bits.uop
    val mem_older_all = (0 until numLdqEntries).map(i =>
                          !failed_live(i) || IsOlder(mem_xcpt_uop.rob_idx, ldq(i).bits.uop.rob_idx, io.core.rob_head_idx))
                          .reduce(_&&_)

    val use_mem_xcpt = if (xcptKill) (mem_xcpt_valid && mem_older_all) || !ld_xcpt_valid
                       else (mem_xcpt_valid && IsOlder(mem_xcpt_uop.rob_idx, ld_xcpt_uop.rob_idx, io.core.rob_head_idx)) || !ld_xcpt_valid

    val xcpt_uop = Mux(use_mem_xcpt, mem_xcpt_uop, ld_xcpt_uop)

    r_xcpt_valid := (if (xcptKill) (ld_xcpt_valid || (mem_xcpt_valid &&
                                                                 !IsKilledByBranch(io.core.brupdate, mem_xcpt_uop))) &&
                                           !io.core.exception
                     else (ld_xcpt_valid || mem_xcpt_valid) &&
                          !io.core.exception &&
                          !IsKilledByBranch(io.core.brupdate, xcpt_uop))
    // TimingXcptOH (timing): the oldest failing load is registered as its one-hot (r_xcpt_ld_oh) and its uop is read from
    // the LDQ in the report cycle, so the 64-entry uop select, the exception-source mux and the branch-mask update leave
    // the search cycle (lcam address -> CAM -> failed loads -> age select -> uop mux -> r_xcpt). Cycle-identical: the
    // report goes out in the same cycle; the entry still holds that load then (it was live, and it cannot commit before
    // the report: its searcher / failing store is older and still busy), and its mask has had this cycle's update, as
    // the registered copy would. The memory-exception uop stays registered (r_xcpt.uop).
    val r_xcpt_ld_oh  = if (enableTimingXcptOH) Some(Reg(UInt(numLdqEntries.W))) else None
    val r_xcpt_use_mx = if (enableTimingXcptOH) Some(Reg(Bool())) else None
    if (enableTimingXcptOH) {
      r_xcpt.uop         := mem_xcpt_uop
      r_xcpt.uop.br_mask := GetNewBrMask(io.core.brupdate, mem_xcpt_uop)
      r_xcpt_ld_oh.get   := l_oh
      r_xcpt_use_mx.get  := use_mem_xcpt
    } else {
      r_xcpt.uop         := xcpt_uop
      r_xcpt.uop.br_mask := GetNewBrMask(io.core.brupdate, xcpt_uop)
    }
    r_xcpt.cause       := Mux(use_mem_xcpt, mem_xcpt_cause, MINI_EXCEPTION_MEM_ORDERING)
    r_xcpt.badvaddr    := mem_xcpt_vaddr // TODO is there another register we can use instead?
    lx_uop := (if (enableTimingXcptOH) Mux(r_xcpt_use_mx.get, r_xcpt.uop, Mux1H(r_xcpt_ld_oh.get, ldq.map(_.bits.uop)))
               else r_xcpt.uop)
  }

  io.core.lxcpt.valid    := r_xcpt_valid && !io.core.exception && !IsKilledByBranch(io.core.brupdate, lx_uop)
  io.core.lxcpt.bits     := r_xcpt
  io.core.lxcpt.bits.uop := lx_uop

  // Task 4: Speculatively wakeup loads 1 cycle before they come back
  for (w <- 0 until memWidth) {
    io.core.spec_ld_wakeup(w).valid := enableFastLoadUse.B          &&
                                       fired_load_incoming(w)       &&
                                       !mem_ld_sleep(w)             && // OrderGuard2: a sleeping load never responds
                                       !RegNext(exe_yield(w))       && // LSQRelief (C): nor does a yielding one
                                       !mem_incoming_uop(w).fp_val  &&
                                       mem_incoming_uop(w).pdst =/= 0.U
    io.core.spec_ld_wakeup(w).bits  := mem_incoming_uop(w).pdst
  }

  // SpecHitWake (F1): per-PC 2-bit hit counters (reset 2). The incoming load's LDQ entry names its counter at s0, and the
  // counter's MSB rides with the load into s1 (mem_shw_pred). shwHitPredEntries = 0 announces every eligible load.
  val shw_ctr = if (enableSpecHitWake && shwHitPredEntries > 0)
                  Some(RegInit(VecInit(Seq.fill(shwHitPredEntries)(2.U(2.W))))) else None
  val exe_shw_idx  = widthMap(w => ldq(exe_req(w).bits.uop.ldq_idx).bits.shw_idx)
  val mem_shw_idx  = RegNext(exe_shw_idx)
  val mem_shw_pred = shw_ctr match {
    case Some(c) => RegNext(widthMap(w => c(exe_shw_idx(w))(1)))
    case None    => widthMap(w => true.B)
  }
  // SpecHitWake: a first-try integer load announces its pdst at s1 (all terms s1 flops) when its counter predicts a
  // hit. Excluded, as they never respond at s2: DTLB misses, uncacheable accesses, OrderGuard2 sleepers and LSQRelief
  // (C) yields. Re-fires, MSHR returns and DTLB retries are never announced (they keep the confirmed s2 wakeup).
  val shw_elig1 = widthMap(w => {
    val u = mem_incoming_uop(w)
    enableSpecHitWake.B && fired_load_incoming(w) && !mem_ld_sleep(w) && !RegNext(exe_yield(w)) &&
      !mem_tlb_miss(w) && !mem_tlb_uncacheable(w) && u.uses_ldq && !u.uses_stq && !u.is_amo && !u.fp_val &&
      u.ldst_val && u.dst_rtype === RT_FIX && u.pdst =/= 0.U
  })
  for (w <- 0 until memWidth) {
    io.core.spec_hit_wakeup(w).valid := shw_elig1(w) && mem_shw_pred(w)
    io.core.spec_hit_wakeup(w).bits  := mem_incoming_uop(w).pdst
    assert(!(io.core.spec_hit_wakeup(w).valid && io.core.spec_hit_wakeup(w).bits === 0.U),
      "SpecHitWake: a load to x0 must not be announced")
  }


  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // Writeback Cycle (St->Ld Forwarding Path)
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // Handle Memory Responses and nacks
  //----------------------------------
  val ld_iresp = Wire(Vec(memWidth, Valid(chiselTypeOf(io.core.exe(0).iresp.bits))))
  val ld_fresp = Wire(Vec(memWidth, Valid(chiselTypeOf(io.core.exe(0).fresp.bits))))
  for (w <- 0 until memWidth) {
    ld_iresp(w).valid := false.B
    ld_iresp(w).bits  := DontCare
    ld_fresp(w).valid := false.B
    ld_fresp(w).bits  := DontCare
  }

  val dmem_resp_fired = WireInit(widthMap(w => false.B))
  val wb_forward_success = WireInit(widthMap(w => false.B))

  for (w <- 0 until memWidth) {
    // Handle nacks
    when (io.dmem.nack(w).valid)
    {
      // We have to re-execute this!
      when (io.dmem.nack(w).bits.is_hella)
      {
        if (multiHella) {
          val nc = io.dmem.nack(w).bits.uop.ldq_idx(log2Ceil(nHc max 2)-1, 0)
          assert(hc_state(nc) === h_wait || hc_state(nc) === h_dead)
        } else {
          assert(hella_state === h_wait || hella_state === h_dead)
        }
      }
        .elsewhen (io.dmem.nack(w).bits.uop.uses_ldq)
      {
        assert(ldq(io.dmem.nack(w).bits.uop.ldq_idx).bits.executed)
        ldq(io.dmem.nack(w).bits.uop.ldq_idx).bits.executed  := false.B
        nacking_loads(io.dmem.nack(w).bits.uop.ldq_idx) := true.B
      }
        .otherwise
      {
        assert(io.dmem.nack(w).bits.uop.uses_stq)
        when (IsOlder(io.dmem.nack(w).bits.uop.stq_idx, stq_execute_head, stq_head)) {
          stq_execute_head := io.dmem.nack(w).bits.uop.stq_idx
        }
        // LSQRelief (B): a nacked pair re-fires from its head store, paired again or alone
        if (enableStorePair) {
          stq(WrapInc(io.dmem.nack(w).bits.uop.stq_idx, numStqEntries)).bits.pair_tail := false.B
        }
      }
    }
    // Handle the response
    when (io.dmem.resp(w).valid)
    {
      when (io.dmem.resp(w).bits.uop.uses_ldq)
      {
        assert(!io.dmem.resp(w).bits.is_hella)
        val ldq_idx = io.dmem.resp(w).bits.uop.ldq_idx
        val send_iresp = ldq(ldq_idx).bits.uop.dst_rtype === RT_FIX
        val send_fresp = ldq(ldq_idx).bits.uop.dst_rtype === RT_FLT

        ld_iresp(w).bits.uop  := ldq(ldq_idx).bits.uop
        ld_fresp(w).bits.uop  := ldq(ldq_idx).bits.uop
        ld_iresp(w).valid     := send_iresp
        ld_iresp(w).bits.data := io.dmem.resp(w).bits.data
        ld_fresp(w).valid     := send_fresp
        ld_fresp(w).bits.data := io.dmem.resp(w).bits.data

        assert(send_iresp ^ send_fresp)
        dmem_resp_fired(w) := true.B

        ldq(ldq_idx).bits.succeeded      := ld_iresp(w).valid || ld_fresp(w).valid
        ldq(ldq_idx).bits.debug_wb_data  := io.dmem.resp(w).bits.data
      }
        .elsewhen (io.dmem.resp(w).bits.uop.uses_stq)
      {
        assert(!io.dmem.resp(w).bits.is_hella)
        stq(io.dmem.resp(w).bits.uop.stq_idx).bits.succeeded := true.B
        // LSQRelief (B): the response of a paired request also completes its tail store
        if (enableStorePair) {
          val nidx = WrapInc(io.dmem.resp(w).bits.uop.stq_idx, numStqEntries)
          when (!io.dmem.resp(w).bits.uop.is_amo && stq(nidx).bits.pair_tail) {
            stq(nidx).bits.succeeded := true.B
            stq(nidx).bits.pair_tail := false.B
          }
        }
        when (io.dmem.resp(w).bits.uop.is_amo) {
          dmem_resp_fired(w) := true.B
          ld_iresp(w).valid     := true.B
          ld_iresp(w).bits.uop  := stq(io.dmem.resp(w).bits.uop.stq_idx).bits.uop
          ld_iresp(w).bits.data := io.dmem.resp(w).bits.data

          stq(io.dmem.resp(w).bits.uop.stq_idx).bits.debug_wb_data := io.dmem.resp(w).bits.data
        }
      }
    }


    when (dmem_resp_fired(w) && wb_forward_valid(w))
    {
      // Twiddle thumbs. Can't forward because dcache response takes precedence
    }
      .elsewhen (!dmem_resp_fired(w) && wb_forward_valid(w))
    {
      val f_idx       = wb_forward_ldq_idx(w)
      val forward_uop = ldq(f_idx).bits.uop
      val stq_e       = stq(wb_forward_stq_idx(w))
      val data_ready  = stq_e.bits.data.valid
      val live        = !IsKilledByBranch(io.core.brupdate, forward_uop)
      val storegen = new freechips.rocketchip.rocket.StoreGen(
                                stq_e.bits.uop.mem_size, stq_e.bits.addr.bits,
                                stq_e.bits.data.bits, coreDataBytes)
      val loadgen  = new freechips.rocketchip.rocket.LoadGen(
                                forward_uop.mem_size, forward_uop.mem_signed,
                                wb_forward_ld_addr(w),
                                storegen.data, false.B, coreDataBytes)

      ld_iresp(w).valid := (forward_uop.dst_rtype === RT_FIX) && data_ready && live
      ld_fresp(w).valid := (forward_uop.dst_rtype === RT_FLT) && data_ready && live
      ld_iresp(w).bits.uop  := forward_uop
      ld_fresp(w).bits.uop  := forward_uop
      ld_iresp(w).bits.data := loadgen.data
      ld_fresp(w).bits.data := loadgen.data

      when (data_ready && live) {
        wb_forward_success(w) := true.B
        ldq(f_idx).bits.succeeded := data_ready
        ldq(f_idx).bits.forward_std_val := true.B
        ldq(f_idx).bits.forward_stq_idx := wb_forward_stq_idx(w)

        ldq(f_idx).bits.debug_wb_data   := loadgen.data
      }
    }
  }
  perfStldForwardSuccess := PopCount(wb_forward_success)

  // ConfirmedLoadWake taps only the final winner above; data keeps its writeback register.
  for (w <- 0 until memWidth) {
    io.core.confirmed_ld_wakeup(w).valid := false.B
    io.core.confirmed_ld_wakeup(w).bits := 0.U
    // the wakeups that are a real ld_iresp of the lane (TimingRawWake also wakes for a branch-killed response)
    val clw_real = WireInit(io.core.confirmed_ld_wakeup(w).valid)
    if (enableConfirmedLoadWake && enableTimingRespWake) {
      // TimingRespWake: the same wakeups as tapping ld_iresp, without the LDQ uop mux on the D-cache path. A D-cache load
      // response wakes from its own uop: pdst, ldst_val, dst_rtype and the uses_* bits are its LDQ entry's, its branch
      // mask is kept current by the D-cache, which also drops killed / exception responses (dcache.scala io.lsu.resp).
      // A store-forward (a registered LDQ / STQ index) wakes from its LDQ entry, as before; the response wins a lane.
      // TimingRawWake (timing): the D-cache side from the lane's response before the D-cache's branch-kill filter
      // (io.dmem.resp_wake), with no kill check of its own, so neither kill compare (the response's mask against the b1
      // mispredict mask, in the D-cache and here on the selected uop) follows the MSHR answer -> response arbiter ->
      // response queue chain into the IQ wakeup. A response killed this cycle by a branch wakes its pdst anyway: every
      // waiting consumer of that pdst is younger than the load, so it dies by the same branch in this cycle, and the pdst
      // is freed only after the branch's recovery. A store-forward that loses the lane to a killed response loses its
      // early wakeup (its writeback wakeup still comes a cycle later). Exceptions still drop it (!io.core.exception).
      val r       = io.dmem.resp(w).bits.uop
      val r_lane  = if (enableTimingRawWake) io.dmem.resp_wake(w) else io.dmem.resp(w).valid
      val dmem_ld = r_lane && r.uses_ldq                                // ld_iresp from the D-cache (send_iresp below)
      val r_fired = if (enableTimingRawWake) r_lane && (r.uses_ldq || (r.uses_stq && r.is_amo)) else dmem_resp_fired(w)
      val f_uop   = ldq(wb_forward_ldq_idx(w)).bits.uop
      val f_ok    = !r_fired && wb_forward_valid(w) &&                  // ld_iresp from the forward (its valid)
                    stq(wb_forward_stq_idx(w)).bits.data.valid && !IsKilledByBranch(io.core.brupdate, f_uop)
      val u       = Mux(dmem_ld, r, f_uop)
      io.core.confirmed_ld_wakeup(w).bits := u.pdst
      if (enableTimingRawWake) {
        def wakes(x: MicroOp): Bool = x.uses_ldq && !x.uses_stq && !x.is_amo && x.ldst_val &&
                                      x.dst_rtype === RT_FIX && x.pdst =/= 0.U
        io.core.confirmed_ld_wakeup(w).valid := ((dmem_ld && wakes(r)) || (f_ok && wakes(f_uop))) && !io.core.exception
        clw_real := io.core.confirmed_ld_wakeup(w).valid && (!dmem_ld || io.dmem.resp(w).valid)
      } else {
        io.core.confirmed_ld_wakeup(w).valid := (dmem_ld || f_ok) &&
          u.uses_ldq && !u.uses_stq && !u.is_amo && u.ldst_val &&
          u.dst_rtype === RT_FIX && u.pdst =/= 0.U &&
          !IsKilledByBranch(io.core.brupdate, u) && !io.core.exception
      }
      assert(!clw_real || (ld_iresp(w).valid && ld_iresp(w).bits.uop.pdst === u.pdst),
        "TimingRespWake: a response wakeup must be the ld_iresp of its lane")
    } else if (enableConfirmedLoadWake) {
      val u = ld_iresp(w).bits.uop
      io.core.confirmed_ld_wakeup(w).bits := u.pdst
      io.core.confirmed_ld_wakeup(w).valid := ld_iresp(w).valid &&
        u.uses_ldq && !u.uses_stq && !u.is_amo && u.ldst_val &&
        u.dst_rtype === RT_FIX && u.pdst =/= 0.U &&
        !IsKilledByBranch(io.core.brupdate, u) && !io.core.exception
    }
    if (enableConfirmedLoadWake) {
      val u = ld_iresp(w).bits.uop

      val announced = RegNext(clw_real, false.B)
      val announced_pdst = RegEnable(u.pdst, clw_real)
      when (announced) {
        assert(io.core.exe(w).iresp.valid && io.core.exe(w).iresp.bits.uop.pdst === announced_pdst,
          "Confirmed load wakeup must mature on the same lane with the same destination")
      }
    }
  }

  // Timing: register the load-writeback result one cycle before it leaves the LSU.
  // Breaks the dcache-hit -> load-resp/forward-mux -> {issue-wakeup, regfile-write}
  // combinational cone (all top critical paths) into two pipeline stages. Costs 1
  // cycle of data latency; ConfirmedLoadWake recovers wakeup from metadata only, without speculation.
  for (w <- 0 until memWidth) {
    io.core.exe(w).iresp.valid := RegNext(ld_iresp(w).valid, false.B)
    io.core.exe(w).iresp.bits  := RegNext(ld_iresp(w).bits)
    io.core.exe(w).fresp.valid := RegNext(ld_fresp(w).valid, false.B)
    io.core.exe(w).fresp.bits  := RegNext(ld_fresp(w).bits)
  }

  // Initially assume the speculative load wakeup failed
  io.core.ld_miss         := RegNext(io.core.spec_ld_wakeup.map(_.valid).reduce(_||_))
  val spec_ld_succeed = widthMap(w =>
    !RegNext(io.core.spec_ld_wakeup(w).valid) ||
    (ld_iresp(w).valid &&
      ld_iresp(w).bits.uop.ldq_idx === RegNext(mem_incoming_uop(w).ldq_idx)
    )
  ).reduce(_&&_)
  when (spec_ld_succeed) {
    io.core.ld_miss := false.B
  }

  // SpecHitWake cancel: pipe w's load announced at s1 last cycle must be the integer load response on pipe w now (s2):
  // a D-cache response for its LDQ entry, or its store-forward. Registered once more, so the IQs and register read see
  // spec_hit_miss at writeback (load issue + 5) from a flop. Built from the response's own LDQ index (as
  // TimingRespWake) so the 64-entry LDQ uop mux stays off it; a branch-killed load counts as answered (its consumers die
  // by the same branch).
  val shw_ldq_idx = widthMap(w => RegNext(mem_incoming_uop(w).ldq_idx))
  val shw_resp    = widthMap(w =>
    (io.dmem.resp(w).valid && io.dmem.resp(w).bits.uop.uses_ldq &&
      io.dmem.resp(w).bits.uop.ldq_idx === shw_ldq_idx(w)) ||
    (!dmem_resp_fired(w) && wb_forward_valid(w) && stq(wb_forward_stq_idx(w)).bits.data.valid &&
      wb_forward_ldq_idx(w) === shw_ldq_idx(w)))
  val shw_announced = widthMap(w => RegNext(io.core.spec_hit_wakeup(w).valid, false.B))
  io.core.spec_hit_miss := RegNext(VecInit((0 until memWidth).map(w => shw_announced(w) && !shw_resp(w))).asUInt, 0.U)
  // Hit-filter training: every eligible first-try load, +1 if it answered at s2, -1 otherwise; registered and applied a
  // cycle later (pipe 0 last, so it wins a same-entry collision)
  shw_ctr.foreach { c =>
    val tr_v   = widthMap(w => RegNext(RegNext(shw_elig1(w), false.B), false.B))
    val tr_up  = widthMap(w => RegNext(shw_resp(w)))
    val tr_idx = widthMap(w => RegNext(RegNext(mem_shw_idx(w))))
    for (w <- (0 until memWidth).reverse) {
      when (tr_v(w)) {
        val old = c(tr_idx(w))
        c(tr_idx(w)) := Mux(tr_up(w), Mux(old === 3.U, 3.U, old + 1.U), Mux(old === 0.U, 0.U, old - 1.U))
      }
    }
  }

  // FastIssue (drain steer): store commits fire only on mem pipe 0, and only in a cycle without an incoming load
  // there. While at least storeDrainSteerDepth committed stores wait to fire (stq_execute_head + 0 .. depth-1 all
  // valid and committed; commit is in order), the mem IQ offers loads the highest free port, so a lone load (or one
  // issued next to a store half) leaves pipe 0 to the drain. Registered.
  io.core.stq_drain_hint := RegNext(enableStoreDrainSteer.B &&
    (0 until storeDrainSteerDepth).map(k => {
      val e = stq(WrapAdd(stq_execute_head, k.U, numStqEntries))
      e.valid && e.bits.committed
    }).reduce(_&&_), false.B)


  //-------------------------------------------------------------
  // Kill speculated entries on branch mispredict
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  // Kill stores
  val st_brkilled_mask = Wire(Vec(numStqEntries, Bool()))
  for (i <- 0 until numStqEntries)
  {
    st_brkilled_mask(i) := false.B

    when (stq(i).valid)
    {
      stq(i).bits.uop.br_mask := GetNewBrMask(io.core.brupdate, stq(i).bits.uop.br_mask)

      when (IsKilledByBranch(io.core.brupdate, stq(i).bits.uop))
      {
        stq(i).valid           := false.B
        stq(i).bits.addr.valid := false.B
        stq(i).bits.data.valid := false.B
        st_brkilled_mask(i)    := true.B
      }
    }

    assert (!(IsKilledByBranch(io.core.brupdate, stq(i).bits.uop) && stq(i).valid && stq(i).bits.committed),
      "Branch is trying to clear a committed store.")
  }

  // Kill loads
  for (i <- 0 until numLdqEntries)
  {
    when (ldq(i).valid)
    {
      ldq(i).bits.uop.br_mask := GetNewBrMask(io.core.brupdate, ldq(i).bits.uop.br_mask)
      when (IsKilledByBranch(io.core.brupdate, ldq(i).bits.uop))
      {
        ldq(i).valid           := false.B
        ldq(i).bits.addr.valid := false.B
      }
    }
  }

  //-------------------------------------------------------------
  when (io.core.brupdate.b2.mispredict && !io.core.exception)
  {
    stq_tail := io.core.brupdate.b2.uop.stq_idx
    ldq_tail := io.core.brupdate.b2.uop.ldq_idx
  }

  //-------------------------------------------------------------
  //-------------------------------------------------------------
  // dequeue old entries on commit
  //-------------------------------------------------------------
  //-------------------------------------------------------------

  var temp_stq_commit_head = stq_commit_head
  var temp_ldq_head        = ldq_head
  for (w <- 0 until coreWidth)
  {
    val commit_store = io.core.commit.valids(w) && io.core.commit.uops(w).uses_stq
    val commit_load  = io.core.commit.valids(w) && io.core.commit.uops(w).uses_ldq
    val idx = Mux(commit_store, temp_stq_commit_head, temp_ldq_head)
    when (commit_store)
    {
      stq(idx).bits.committed := true.B
    } .elsewhen (commit_load) {
      assert (ldq(idx).valid, "[lsu] trying to commit an un-allocated load entry.")
      assert ((ldq(idx).bits.executed || ldq(idx).bits.forward_std_val) && ldq(idx).bits.succeeded ,
        "[lsu] trying to commit an un-executed load entry.")

      ldq(idx).valid                 := false.B
      ldq(idx).bits.addr.valid       := false.B
      ldq(idx).bits.executed         := false.B
      ldq(idx).bits.succeeded        := false.B
      ldq(idx).bits.order_fail       := false.B
      ldq(idx).bits.forward_std_val  := false.B

    }

    if (MEMTRACE_PRINTF) {
      when (commit_store || commit_load) {
        val uop    = Mux(commit_store, stq(idx).bits.uop, ldq(idx).bits.uop)
        val addr   = Mux(commit_store, stq(idx).bits.addr.bits, ldq(idx).bits.addr.bits)
        val stdata = Mux(commit_store, stq(idx).bits.data.bits, 0.U)
        val wbdata = Mux(commit_store, stq(idx).bits.debug_wb_data, ldq(idx).bits.debug_wb_data)
        printf("MT %x %x %x %x %x %x %x\n",
          io.core.tsc_reg, uop.uopc, uop.mem_cmd, uop.mem_size, addr, stdata, wbdata)
      }
    }

    temp_stq_commit_head = Mux(commit_store,
                               WrapInc(temp_stq_commit_head, numStqEntries),
                               temp_stq_commit_head)

    temp_ldq_head        = Mux(commit_load,
                               WrapInc(temp_ldq_head, numLdqEntries),
                               temp_ldq_head)
  }
  stq_commit_head := temp_stq_commit_head
  ldq_head        := temp_ldq_head

  // store has been committed AND successfully sent data to memory
  when (stq(stq_head).valid && stq(stq_head).bits.committed)
  {
    when (stq(stq_head).bits.uop.is_fence && !io.dmem.ordered) {
      io.dmem.force_order := true.B
      store_needs_order   := true.B
    }
    clear_store := Mux(stq(stq_head).bits.uop.is_fence, io.dmem.ordered,
                                                        stq(stq_head).bits.succeeded)
  }

  when (clear_store)
  {
    stq(stq_head).valid           := false.B
    stq(stq_head).bits.addr.valid := false.B
    stq(stq_head).bits.data.valid := false.B
    stq(stq_head).bits.succeeded  := false.B
    stq(stq_head).bits.committed  := false.B

    stq_head := WrapInc(stq_head, numStqEntries)
    when (stq(stq_head).bits.uop.is_fence)
    {
      stq_execute_head := WrapInc(stq_execute_head, numStqEntries)
    }
  }


  // -----------------------
  // Hellacache interface
  // We need to time things like a HellaCache would
  io.hellacache.req.ready := false.B
  io.hellacache.s2_nack   := false.B
  io.hellacache.s2_xcpt   := (0.U).asTypeOf(new rocket.HellaCacheExceptions)
  io.hellacache.resp.valid := false.B
  io.hellacache.store_pending := stq.map(_.valid).reduce(_||_)
  if (multiHella) {
    // ParallelWalk: nHc contexts. Accept into the lowest free context; s1 / s2 as the single context (one of each);
    // responses and nacks by the context index the dmem request carried (uop.ldq_idx); a context replays when nacked
    // after s2. Two hella responses can arrive in one cycle (a pipe-1 hit and an MSHR response on pipe 0): one is
    // presented, the other a cycle later from hc_hold (with nHc = 3 at most one more can arrive in that cycle, and it
    // takes the freed hold; WalkOverlap's 4 contexts keep up to 2, below). A response frees its context in the cycle it
    // arrives.
    val cw       = log2Ceil(nHc max 2)
    val free_vec = VecInit(hc_state.map(_ === h_ready))
    val free_idx = PriorityEncoder(free_vec)
    io.hellacache.req.ready := free_vec.asUInt.orR
    when (io.hellacache.req.fire) {
      hc_req(free_idx)   := io.hellacache.req.bits
      hc_state(free_idx) := h_s1
      hc_s1              := free_idx
    }
    when (hc_state(hc_s1) === h_s1) {
      can_fire_hella_incoming(memWidth-1) := true.B

      hc_data(hc_s1) := io.hellacache.s1_data
      hc_xcpt(hc_s1) := dtlb.io.resp(memWidth-1)

      when (io.hellacache.s1_kill) {
        when (will_fire_hella_incoming(memWidth-1) && dmem_req_fire(memWidth-1)) {
          hc_state(hc_s1) := h_dead
        } .otherwise {
          hc_state(hc_s1) := h_ready
        }
      } .elsewhen (will_fire_hella_incoming(memWidth-1) && dmem_req_fire(memWidth-1)) {
        hc_state(hc_s1) := h_s2
      } .otherwise {
        hc_state(hc_s1) := h_s2_nack
      }
    }
    when (hc_state(hc_s2) === h_s2_nack) {
      io.hellacache.s2_nack := true.B
      hc_state(hc_s2) := h_ready
    } .elsewhen (hc_state(hc_s2) === h_s2) {
      io.hellacache.s2_xcpt := hc_xcpt(hc_s2)
      when (io.hellacache.s2_kill || hc_xcpt(hc_s2).asUInt =/= 0.U) {
        hc_state(hc_s2) := h_dead
      } .otherwise {
        hc_state(hc_s2) := h_wait
      }
    }

    // responses (live contexts deliver, dead ones only free) and nacks
    val hc_hold     = RegInit(false.B)
    val hc_hold_rsp = Reg(new rocket.HellaCacheResp)
    def hellaResp(c: UInt, data: UInt): rocket.HellaCacheResp = {
      val r = WireInit(0.U.asTypeOf(new rocket.HellaCacheResp))
      r.addr   := hc_req(c).addr
      r.tag    := hc_req(c).tag
      r.cmd    := hc_req(c).cmd
      r.signed := hc_req(c).signed
      r.size   := hc_req(c).size
      r.data   := data
      r
    }
    // WalkOverlap: a hella response's lane valid before the D-cache's kill / exception filter (resp_wake). A hella uop is
    // NullMicroOp (not uses_ldq; it belongs to no branch), so no branch or exception may drop its response: this is the
    // valid the filter means to pass, without the kill segment of the TL-D -> MSHR -> response-queue cone in front of
    // the hold and the walker's response registers (the filter's mask compare reads NullMicroOp's undriven br_mask)
    val hella_rsp_valid = (0 until memWidth).map(w => if (nHc > 3) io.dmem.resp_wake(w) else io.dmem.resp(w).valid)
    val live = (0 until memWidth).map { w =>
      val c = io.dmem.resp(w).bits.uop.ldq_idx(cw-1, 0)
      hella_rsp_valid(w) && io.dmem.resp(w).bits.is_hella && hc_state(c) === h_wait
    }
    val live_rsp = (0 until memWidth).map { w =>
      hellaResp(io.dmem.resp(w).bits.uop.ldq_idx(cw-1, 0), io.dmem.resp(w).bits.data)
    }
    for (w <- 0 until memWidth) {
      val c = io.dmem.resp(w).bits.uop.ldq_idx(cw-1, 0)
      when (hella_rsp_valid(w) && io.dmem.resp(w).bits.is_hella &&
            (hc_state(c) === h_wait || hc_state(c) === h_dead)) {
        hc_state(c) := h_ready
      }
      val nc = io.dmem.nack(w).bits.uop.ldq_idx(cw-1, 0)
      when (io.dmem.nack(w).valid && io.dmem.nack(w).bits.is_hella && hc_state(nc) === h_wait) {
        hc_state(nc) := h_replay
      }
      // a killed request that the D-cache nacks will never respond: free its context
      when (io.dmem.nack(w).valid && io.dmem.nack(w).bits.is_hella && hc_state(nc) === h_dead) {
        hc_state(nc) := h_ready
      }
    }
    // present: the held response first, then the new ones in pipe order; the first one not presented is held
    if (nHc <= 3) {
    val n_live   = PopCount(live)
    val pres_new = !hc_hold && live.reduce(_||_)
    io.hellacache.resp.valid := hc_hold || pres_new
    io.hellacache.resp.bits  := Mux(hc_hold, hc_hold_rsp, PriorityMux(live, live_rsp))
    val keep_new  = Mux(hc_hold, live.reduce(_||_), n_live > 1.U) // a new response not presented this cycle
    val keep_rsp  = Mux(hc_hold, PriorityMux(live, live_rsp), PriorityMux(live.reverse, live_rsp.reverse))
    hc_hold     := keep_new
    when (keep_new) { hc_hold_rsp := keep_rsp }
    assert(!(hc_hold && n_live > 1.U), "ParallelWalk: at most one hella response arrives while one is held")
    } else {
      // WalkOverlap (4+ contexts, PTW leaf slots >= 3): up to two responses arrive per cycle (a pipe-1 hit and an MSHR
      // response on pipe 0) and one is presented, so a burst from every context in flight leaves up to nHc - 2 behind
      // (a context freed by its response sends its next request no earlier than 2 cycles later and answers 2 after
      // that). They wait here oldest first, a valid prefix: candidate j (held ones, then the new ones in pipe order)
      // takes position "valid candidates before it" (0 = presented now, k + 1 = hold entry k).
      val nHold = nHc - 2
      val hq_v  = RegInit(VecInit(Seq.fill(nHold)(false.B)))
      val hq_r  = Reg(Vec(nHold, new rocket.HellaCacheResp))
      val cv    = hq_v.toSeq ++ live
      val cr    = hq_r.toSeq ++ live_rsp
      val before = cv.scanLeft(0.U(log2Ceil(cv.size + 1).W))((acc, v) => acc + v.asUInt)
      io.hellacache.resp.valid := cv.reduce(_||_)
      io.hellacache.resp.bits  := PriorityMux(cv, cr)
      for (k <- 0 until nHold) {
        val sel = cv.indices.map(j => cv(j) && before(j) === (k + 1).U)
        hq_v(k) := sel.reduce(_||_)
        when (sel.reduce(_||_)) { hq_r(k) := Mux1H(sel, cr) }
      }
      assert(PopCount(cv) <= (nHold + 1).U, "WalkOverlap: more hella responses than the hold keeps")
      hc_hold := false.B // the single-entry hold is unused
    }

    when (hc_rp_vec.asUInt.orR) {
      can_fire_hella_wakeup(memWidth-1) := true.B
      when (will_fire_hella_wakeup(memWidth-1) && dmem_req_fire(memWidth-1)) {
        hc_state(hc_rp) := h_wait
      }
    }
  } else {
    when (hella_state === h_ready) {
      io.hellacache.req.ready := true.B
      when (io.hellacache.req.fire) {
        hella_req   := io.hellacache.req.bits
        hella_state := h_s1
      }
    } .elsewhen (hella_state === h_s1) {
      can_fire_hella_incoming(memWidth-1) := true.B

      hella_data := io.hellacache.s1_data
      hella_xcpt := dtlb.io.resp(memWidth-1)

      when (io.hellacache.s1_kill) {
        when (will_fire_hella_incoming(memWidth-1) && dmem_req_fire(memWidth-1)) {
          hella_state := h_dead
        } .otherwise {
          hella_state := h_ready
        }
      } .elsewhen (will_fire_hella_incoming(memWidth-1) && dmem_req_fire(memWidth-1)) {
        hella_state := h_s2
      } .otherwise {
        hella_state := h_s2_nack
      }
    } .elsewhen (hella_state === h_s2_nack) {
      io.hellacache.s2_nack := true.B
      hella_state := h_ready
    } .elsewhen (hella_state === h_s2) {
      io.hellacache.s2_xcpt := hella_xcpt
      when (io.hellacache.s2_kill || hella_xcpt.asUInt =/= 0.U) {
        hella_state := h_dead
      } .otherwise {
        hella_state := h_wait
      }
    } .elsewhen (hella_state === h_wait) {
      for (w <- 0 until memWidth) {
        when (io.dmem.resp(w).valid && io.dmem.resp(w).bits.is_hella) {
          hella_state := h_ready

          io.hellacache.resp.valid       := true.B
          io.hellacache.resp.bits.addr   := hella_req.addr
          io.hellacache.resp.bits.tag    := hella_req.tag
          io.hellacache.resp.bits.cmd    := hella_req.cmd
          io.hellacache.resp.bits.signed := hella_req.signed
          io.hellacache.resp.bits.size   := hella_req.size
          io.hellacache.resp.bits.data   := io.dmem.resp(w).bits.data
        } .elsewhen (io.dmem.nack(w).valid && io.dmem.nack(w).bits.is_hella) {
          hella_state := h_replay
        }
      }
    } .elsewhen (hella_state === h_replay) {
      can_fire_hella_wakeup(memWidth-1) := true.B

      when (will_fire_hella_wakeup(memWidth-1) && dmem_req_fire(memWidth-1)) {
        hella_state := h_wait
      }
    } .elsewhen (hella_state === h_dead) {
      for (w <- 0 until memWidth) {
        when (io.dmem.resp(w).valid && io.dmem.resp(w).bits.is_hella) {
          hella_state := h_ready
        }
      }
    }
  }

  //-------------------------------------------------------------
  // Exception / Reset

  // for the live_store_mask, need to kill stores that haven't been committed
  val st_exc_killed_mask = WireInit(VecInit((0 until numStqEntries).map(x=>false.B)))

  when (reset.asBool || io.core.exception)
  {
    ldq_head := 0.U
    ldq_tail := 0.U

    when (reset.asBool)
    {
      stq_head := 0.U
      stq_tail := 0.U
      stq_commit_head  := 0.U
      stq_execute_head := 0.U

      for (i <- 0 until numStqEntries)
      {
        stq(i).valid           := false.B
        stq(i).bits.addr.valid := false.B
        stq(i).bits.data.valid := false.B
        stq(i).bits.uop        := NullMicroOp
      }
    }
      .otherwise // exception
    {
      stq_tail := stq_commit_head

      for (i <- 0 until numStqEntries)
      {
        when (!stq(i).bits.committed && !stq(i).bits.succeeded)
        {
          stq(i).valid           := false.B
          stq(i).bits.addr.valid := false.B
          stq(i).bits.data.valid := false.B
          st_exc_killed_mask(i)  := true.B
        }
      }
    }

    for (i <- 0 until numLdqEntries)
    {
      ldq(i).valid           := false.B
      ldq(i).bits.addr.valid := false.B
      ldq(i).bits.executed   := false.B
    }
  }

  //-------------------------------------------------------------
  // Live Store Mask
  // track a bit-array of stores that are alive
  // (could maybe be re-produced from the stq_head/stq_tail, but need to know include spec_killed entries)

  // TODO is this the most efficient way to compute the live store mask?
  live_store_mask := next_live_store_disp & // TimingLsuDisEarly: the dispatched mask (next_live_store_mask without it)
                    ~(st_brkilled_mask.asUInt) &
                    ~(st_exc_killed_mask.asUInt)

  //-------------------------------------------------------------
  // OrderGuard2: store-set state
  if (enableStoreSets) {
    // LFST: this cycle's dispatched stores, minus the entry of a store that drains now or was killed by a branch;
    // cleared on reset and on every exception (which kills all uncommitted stores)
    for (k <- 0 until numStoreSets) {
      val e = lfst_dispatched(k)
      lfst(k).valid := e.valid && !(clear_store && e.bits === stq_head) && !st_brkilled_mask(e.bits)
      lfst(k).bits  := e.bits
    }
    when (reset.asBool || io.core.exception) {
      lfst.foreach(_.valid := false.B)
    }

    // Training: on a store->load ordering failure, the lowest pipe that found one puts its oldest failing load's PC
    // and its store's PC into one set the next cycle (neither has a set: the store's SSIT index bits name a new
    // one; one has a set: the other joins it; both: both take the smaller ID)
    // TimingXcptSearcher: from the registered store-search failures and store PCs (training a cycle later), so the
    // age select and the LDQ PC read are off the search cycle
    // TimingXcptOH: the same (its report no longer hides this training's CAM -> age select -> LDQ PC read chain)
    val trReg      = enableXcptSearcher || enableTimingXcptOH
    val tr_fail    = if (trReg) RegNext(st_fail, VecInit(Seq.fill(memWidth)(VecInit(Seq.fill(numLdqEntries)(false.B)))))
                     else st_fail
    val tr_pcs     = if (trReg) RegNext(VecInit(lcam_uop.map(_.debug_pc))) else VecInit(lcam_uop.map(_.debug_pc))
    val tr_any     = widthMap(w => tr_fail(w).asUInt.orR)
    val tr_vec     = PriorityMux(tr_any, tr_fail.map(_.asUInt))
    val tr_ld_idx  = agePE(tr_vec.asBools, ldq_head) // TimingLsuAgeSel (perf_opt 0): log-depth, same index
    val tr_st_pc   = PriorityMux(tr_any, tr_pcs)
    val r_tr_valid = RegNext(tr_any.asUInt.orR, false.B)
    val r_tr_ld_pc = RegNext(ldq(tr_ld_idx).bits.uop.debug_pc)
    val r_tr_st_pc = RegNext(tr_st_pc)
    val tr_li  = ssitIdx(r_tr_ld_pc)
    val tr_si  = ssitIdx(r_tr_st_pc)
    val tr_lv  = ssit_valid(tr_li)
    val tr_sv  = ssit_valid(tr_si)
    val tr_lid = ssit_id(tr_li)
    val tr_sid = ssit_id(tr_si)
    val tr_new = Mux(tr_lv && tr_sv, Mux(tr_lid < tr_sid, tr_lid, tr_sid),
                 Mux(tr_lv, tr_lid,
                 Mux(tr_sv, tr_sid, tr_si(ssidBits-1, 0))))
    when (r_tr_valid) {
      ssit_valid     := ssit_valid | UIntToOH(tr_li, ssitEntries) | UIntToOH(tr_si, ssitEntries)
      ssit_id(tr_li) := tr_new
      ssit_id(tr_si) := tr_new
      ldp_ctr.foreach(t => t(ldpIdx(r_tr_ld_pc)) := 3.U) // SafeLoadPick: an ordering failure (wins over the search training)
    }

    // The SSIT valid bits clear every ssitClearCycles cycles, so stale false dependences die out
    val ssit_clear_ctr = RegInit(0.U(log2Ceil(ssitClearCycles).W))
    ssit_clear_ctr := ssit_clear_ctr + 1.U
    when (ssit_clear_ctr === (ssitClearCycles - 1).U) {
      ssit_valid := 0.U
      ldp_ctr.foreach(_.foreach(_ := 0.U)) // SafeLoadPick: cleared with the SSIT (stale dependences die out)
    }
  }

}

/**
 * Object to take an address and generate an 8-bit mask of which bytes within a
 * double-word.
 */
object GenByteMask
{
   def apply(addr: UInt, size: UInt): UInt =
   {
      val mask = Wire(UInt(8.W))
      mask := MuxCase(255.U(8.W), Array(
                   (size === 0.U) -> (1.U(8.W) << addr(2,0)),
                   (size === 1.U) -> (3.U(8.W) << (addr(2,1) << 1.U)),
                   (size === 2.U) -> Mux(addr(2), 240.U(8.W), 15.U(8.W)),
                   (size === 3.U) -> 255.U(8.W)))
      mask
   }
}

/**
 * ...
 */
class ForwardingAgeLogic(num_entries: Int)(implicit p: Parameters) extends BoomModule()(p)
{
   val io = IO(new Bundle
   {
      val addr_matches    = Input(UInt(num_entries.W)) // bit vector of addresses that match
                                                       // between the load and the SAQ
      val youngest_st_idx = Input(UInt(stqAddrSz.W)) // needed to get "age"

      val forwarding_val  = Output(Bool())
      val forwarding_idx  = Output(UInt(stqAddrSz.W))
   })

   // generating mask that zeroes out anything younger than tail
   val age_mask = Wire(Vec(num_entries, Bool()))
   for (i <- 0 until num_entries)
   {
      age_mask(i) := true.B
      when (i.U >= io.youngest_st_idx) // currently the tail points PAST last store, so use >=
      {
         age_mask(i) := false.B
      }
   }

   // Priority encoder with moving tail: double length
   val matches = Wire(UInt((2*num_entries).W))
   matches := Cat(io.addr_matches & age_mask.asUInt,
                  io.addr_matches)

   val found_match = Wire(Bool())
   found_match       := false.B
   io.forwarding_idx := 0.U

   // look for youngest, approach from the oldest side, let the last one found stick
   for (i <- 0 until (2*num_entries))
   {
      when (matches(i))
      {
         found_match := true.B
         io.forwarding_idx := (i % num_entries).U
      }
   }

   io.forwarding_val := found_match
}
