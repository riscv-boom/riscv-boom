//******************************************************************************
// Ported from Rocket-Chip
// See LICENSE.Berkeley and LICENSE.SiFive in Rocket-Chip for license details.
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.lsu

import chisel3._
import pmu.PMUScopeKey
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.tile._
import freechips.rocketchip.util._
import freechips.rocketchip.rocket._

import boom.v5.common._
import boom.v5.exu.BrUpdateInfo
import boom.v5.util.{IsKilledByBranch, GetNewBrMask, BranchKillableQueue, IsOlder, UpdateBrMask, AgePriorityEncoder, WrapInc,
                     FastPriorityArbiter}

class BoomDCacheReqInternal(implicit p: Parameters) extends BoomDCacheReq()(p)
  with HasL1HellaCacheParameters
{
  // miss info
  val tag_match = Bool()
  val old_meta  = new L1Metadata
  val way_en    = UInt(nWays.W)

  // Used in the MSHRs
  val sdq_id    = UInt(log2Ceil(cfg.nSDQ).W)
}

// StreamFillPort: a probe-missed stream fill from the D-cache's private tag probe. The rest of its MSHR request is fixed
// (NullMicroOp's M_PFR, no tag match, an L1DStreamFill fill: req_pf_fill), so only these lines reach the MSHRs.
class BoomStreamFillReq(implicit p: Parameters) extends BoomBundle()(p)
  with HasL1HellaCacheParameters
{
  val addr     = UInt(coreMaxAddrBits.W) // the line's physical address (block offset zero)
  val way_en   = UInt(nWays.W)           // the victim way (the replacer's choice in the probe's P1)
  val old_meta = new L1Metadata          // the victim's metadata, from the probe's tag read
}


class BoomMSHR(implicit edge: TLEdgeOut, p: Parameters) extends BoomModule()(p)
  with HasL1HellaCacheParameters
{
  val io = IO(new Bundle {
    val id = Input(UInt())

    val req_pri_val = Input(Bool())
    val req_pri_rdy = Output(Bool())
    val req_pri_rdy_next = Output(Bool())
    val req_sec_val = Input(Bool())
    val req_sec_rdy = Output(Bool())

    val clear_prefetch = Input(Bool())
    val brupdate       = Input(new BrUpdateInfo)
    val exception    = Input(Bool())
    val rob_pnr_idx  = Input(UInt(robAddrSz.W))
    val rob_head_idx = Input(UInt(robAddrSz.W))

    val req          = Input(new BoomDCacheReqInternal)
    val req_is_probe = Input(Bool())

    val idx = Output(Valid(UInt()))
    val way = Output(Valid(UInt()))
    val tag = Output(Valid(UInt()))


    val mem_acquire = Decoupled(new TLBundleA(edge.bundle))

    val mem_grant   = Flipped(Decoupled(new TLBundleD(edge.bundle)))
    val mem_finish  = Decoupled(new TLBundleE(edge.bundle))

    val prober_state = Input(Valid(UInt(coreMaxAddrBits.W)))

    val refill      = Decoupled(new L1DataWriteReq)

    val meta_write  = Decoupled(new L1MetaWriteReq)
    val meta_read   = Decoupled(new L1MetaReadReq)
    val meta_resp   = Input(Valid(new L1Metadata))
    val wb_req      = Decoupled(new WritebackReq(edge.bundle))

    // To inform the prefetcher when we are commiting the fetch of this line
    val commit_val  = Output(Bool())
    val commit_addr = Output(UInt(coreMaxAddrBits.W))
    val commit_coh  = Output(new ClientMetadata)

    // Reading from the line buffer
    val lb_read       = Decoupled(new LineBufferReadReq)
    val lb_resp       = Input(UInt(encRowBits.W))
    val lb_write      = Decoupled(new LineBufferWriteReq)

    // Replays go through the cache pipeline again
    val replay      = Decoupled(new BoomDCacheReqInternal)
    // Resp go straight out to the core
    val resp        = Decoupled(new BoomDCacheResp)

    // Writeback unit tells us when it is done processing our wb
    val wb_resp     = Input(Bool())

    val probe_rdy   = Output(Bool())

    val refill_active = Output(Bool())

    // L1DStreamFill: the primary request is a stream fill (installed at grant time, not parked); this MSHR's meta
    // write installs a prefetched line no demand has merged into (marks it); it holds such a line
    val req_pf_fill = Input(Bool())
    val pf_mark     = Output(Bool())
    val pf_line     = Output(Bool())

    // FastInstall-R: the line is in the data array with its tag written (the file masks block_hit), and this cycle's
    // io.refill request is a grant beat (it wins the refill port over line-buffer commits)
    val installed   = Output(Bool())
    val refill_fast = Output(Bool())

    // StreamFillPort: a lowest-priority primary allocation from the D-cache's stream-fill probe (presented only while no
    // s2 lane can allocate) and its request lines (the lane request bus io.req is not used for it)
    val pf_pri_val  = if (enableStreamFillPort) Some(Input(Bool())) else None
    val pf_req      = if (enableStreamFillPort) Some(Input(new BoomStreamFillReq)) else None
  })

  // TODO: Optimize this. We don't want to mess with cache during speculation
  // s_refill_req      : Make a request for a new cache line
  // s_refill_resp     : Store the refill response into our buffer
  // s_drain_rpq_loads : Drain out loads from the rpq
  //                   : If miss was misspeculated, go to s_invalid
  // s_wb_req          : Write back the evicted cache line
  // s_wb_resp         : Finish writing back the evicted cache line
  // s_meta_write_req  : Write the metadata for new cache lne
  // s_meta_write_resp :

  val s_invalid :: s_refill_req :: s_refill_resp :: s_drain_rpq_loads :: s_meta_read :: s_meta_resp_1 :: s_meta_resp_2 :: s_meta_clear :: s_wb_meta_read :: s_wb_req :: s_wb_resp :: s_commit_line :: s_drain_rpq :: s_meta_write_req :: s_mem_finish_1 :: s_mem_finish_2 :: s_prefetched :: s_prefetch :: Nil = Enum(18)

  val state = RegInit(s_invalid)
  val next_state = WireInit(state)
  state := next_state

  val req     = Reg(new BoomDCacheReqInternal)
  val req_idx = req.addr(untagBits-1, blockOffBits)
  val req_tag = req.addr >> untagBits
  val req_block_addr = (req.addr >> blockOffBits) << blockOffBits
  val req_needs_wb = RegInit(false.B)

  val new_coh = RegInit(ClientMetadata.onReset)
  val (_, shrink_param, coh_on_clear) = req.old_meta.coh.onCacheControl(M_FLUSH)
  val grow_param = new_coh.onAccess(req.uop.mem_cmd)._2
  val coh_on_grant = new_coh.onGrant(req.uop.mem_cmd, io.mem_grant.bits.param)

  // We only accept secondary misses if the original request had sufficient permissions
  val (cmd_requires_second_acquire, is_hit_again, _, dirtier_coh, dirtier_cmd) =
    new_coh.onSecondaryAccess(req.uop.mem_cmd, io.req.uop.mem_cmd)

  val (_, _, refill_done, refill_address_inc) = edge.addr_inc(io.mem_grant)
  val sec_rdy = (!cmd_requires_second_acquire && !io.req_is_probe &&
                 !state.isOneOf(s_invalid, s_meta_write_req, s_mem_finish_1, s_mem_finish_2))// Always accept secondary misses

  // TimingRpqHead: the RPQ head entry and its valid in registers (BranchKillableQueue headReg), so the line-buffer
  // drain / late drain / early restart requests and answers start from flops, not the deq_ptr-indexed RPQ read
  val rpq = Module(new BranchKillableQueue(new BoomDCacheReqInternal, cfg.nRPQ, u => u.uses_ldq, false,
                                           headReg = enableRpqHeadReg))
  rpq.io.brupdate := io.brupdate
  rpq.io.flush  := io.exception
  assert(!(state === s_invalid && !rpq.io.empty))

  rpq.io.enq.valid := ((io.req_pri_val && io.req_pri_rdy) || (io.req_sec_val && io.req_sec_rdy)) && !isPrefetch(io.req.uop.mem_cmd)
  rpq.io.enq.bits  := io.req
  rpq.io.deq.ready := false.B


  val grantack = Reg(Valid(new TLBundleE(edge.bundle)))
  val refill_ctr  = Reg(UInt(log2Ceil(cacheDataBeats).W))
  val commit_line = Reg(Bool())
  val grant_had_data = Reg(Bool())
  val finish_to_prefetch = Reg(Bool())
  // LowLatencyMissPath (mshrEarlyRestart): the line buffer holds this line as granted, and no RPQ store has been
  // replayed into the line since (the late drain below may answer loads from it)
  val lb_valid = RegInit(false.B)

  // FastInstall-R: a clean-victim plain-load / stream-fill refill writes each grant beat into the victim way as it
  // arrives (fast), then writes its tag in the first s_drain_rpq_loads cycle (installed); from then on its line is an
  // ordinary hit. fast_held: a beat lost the refill port last cycle (it was held). fast_wrote: a beat went into the
  // victim way, so a fallback must never park the line (iter 20 fix 2).
  val fast       = RegInit(false.B)
  val installed  = RegInit(false.B)
  val fast_held  = RegInit(false.B)
  val fast_wrote = RegInit(false.B)
  val fastIns    = if (enableFastInstall) fast else false.B
  io.installed   := (if (enableFastInstall) installed && fast else false.B)
  io.refill_fast := false.B
  if (enableFastInstall) {
    // a write merging before the install drops the fast path (the parent's sequence re-commits the same beats); one
    // merging in the install cycle leaves installed set with fast clear: io.installed stays low, block_hit in force
    when (rpq.io.enq.fire && isWrite(io.req.uop.mem_cmd) && !installed) { fast := false.B }
    fast_held := state === s_refill_resp && fast && io.mem_grant.valid && !io.mem_grant.ready
    assert(!(fast_wrote && state === s_prefetch), "FastInstall: a line with written beats was parked")
  }

  // Latching register: true when a demand request has entered the RPQ for this MSHR allocation
  val has_demand = RegInit(false.B)
  when (state.isOneOf(s_invalid, s_prefetch)) {
    has_demand := false.B
  }
  when (rpq.io.enq.fire) {
    has_demand := true.B
  }

  // L1DStreamFill: this allocation is a stream fill (set in handle_pri_req): with no demand merged in it installs the
  // line after the grant (s_drain_rpq_loads -> s_meta_read) instead of parking in s_prefetch
  val pf_fill = RegInit(false.B)
  io.pf_mark := (state === s_meta_write_req || (state === s_drain_rpq_loads && fastIns && !installed)) && // the install's
                isPrefetch(req.uop.mem_cmd) && !has_demand                                                // meta write
  io.pf_line := state =/= s_invalid && isPrefetch(req.uop.mem_cmd) && !has_demand

  // Block probes if a tag write we started is still in the pipeline
  val meta_hazard = RegInit(0.U(2.W))
  when (meta_hazard =/= 0.U) { meta_hazard := meta_hazard + 1.U }
  when (io.meta_write.fire) { meta_hazard := 1.U }
  // LowLatencyMissPath (mshrFastPrefetchHit): a parked prefetch drained in s_drain_rpq_loads already sent its
  // GrantAck, so the L2 may probe the line before it is installed: hold probes off unless the GrantAck is pending
  val drain_probe_rdy = if (mshrFastPrefetchHit) grantack.valid else true.B
  io.probe_rdy   := (meta_hazard === 0.U && (state.isOneOf(s_invalid, s_refill_req, s_refill_resp) ||
                     (state === s_drain_rpq_loads && drain_probe_rdy) || (state === s_meta_read && grantack.valid)))
  io.idx.valid := state =/= s_invalid
  io.tag.valid := state =/= s_invalid
  io.way.valid := !state.isOneOf(s_invalid, s_prefetch)
  io.refill_active := !state.isOneOf(s_invalid, s_prefetch, s_prefetched) && has_demand
  io.idx.bits := req_idx
  io.tag.bits := req_tag
  io.way.bits := req.way_en

  io.meta_write.valid    := false.B
  io.meta_write.bits     := DontCare
  io.req_pri_rdy         := false.B
  io.req_pri_rdy_next    := next_state.isOneOf(s_invalid, s_prefetch) // In s_prefetch, the buffered line can be discarded to accept a new primary request
  io.req_sec_rdy         := sec_rdy && rpq.io.enq.ready
  io.mem_acquire.valid   := false.B
  io.mem_acquire.bits    := DontCare
  io.refill.valid        := false.B
  io.refill.bits         := DontCare
  io.replay.valid        := false.B
  io.replay.bits         := DontCare
  io.wb_req.valid        := false.B
  io.wb_req.bits         := DontCare
  io.resp.valid          := false.B
  io.resp.bits           := DontCare
  io.commit_val          := false.B
  io.commit_addr         := req.addr
  io.commit_coh          := coh_on_grant
  io.meta_read.valid     := false.B
  io.meta_read.bits      := DontCare
  io.mem_finish.valid    := false.B
  io.mem_finish.bits     := DontCare
  io.lb_write.valid      := false.B
  io.lb_write.bits       := DontCare
  io.lb_read.valid       := false.B
  io.lb_read.bits        := DontCare
  io.mem_grant.ready     := false.B

  when (io.req_sec_val && io.req_sec_rdy) {
    req.uop.mem_cmd := dirtier_cmd
    when (is_hit_again) {
      new_coh := dirtier_coh
    }
  }

  def handle_pri_req(old_state: UInt): UInt = {
    val new_state = WireInit(old_state)
    grantack.valid := false.B
    refill_ctr := 0.U
    assert(rpq.io.enq.ready)
    req := io.req
    if (enableL1DStreamFill) { pf_fill := io.req_pf_fill && isPrefetch(io.req.uop.mem_cmd) }
    val old_coh   = io.req.old_meta.coh
    req_needs_wb := old_coh.onCacheControl(M_FLUSH)._1 // does the line we are evicting need to be written back
    if (enableFastInstall) {
      // FastInstall-R: a clean (or invalid) victim, not an upgrade, a plain load (also PTW / hella reads) or a stream fill
      val cmd = io.req.uop.mem_cmd
      installed  := false.B
      fast_wrote := false.B
      fast       := !io.req.tag_match && !old_coh.onCacheControl(M_FLUSH)._1 &&
                    ((isRead(cmd) && !isWrite(cmd) && cmd =/= M_XLR && !isPrefetch(cmd)) ||
                     (enableL1DStreamFill.B && io.req_pf_fill && isPrefetch(cmd)))   // never a parking NL prefetch
    }
    when (io.req.tag_match) {
      val (is_hit, _, coh_on_hit) = old_coh.onAccess(io.req.uop.mem_cmd)
      when (is_hit) { // set dirty bit
        assert(isWrite(io.req.uop.mem_cmd))
        new_coh     := coh_on_hit
        new_state   := s_drain_rpq
      } .otherwise { // upgrade permissions
        new_coh     := old_coh
        new_state   := s_refill_req
      }
    } .otherwise { // refill and writeback if necessary
      new_coh     := ClientMetadata.onReset
      new_state   := s_refill_req
    }
    if (mshrEarlyRestart) {
      commit_line := false.B // LowLatencyMissPath: early restart may set it during the refill
      lb_valid    := false.B
    }
    new_state
  }

  // StreamFillPort: the stream-fill probe's allocation, the lowest branch of s_invalid / s_prefetch (a lane allocation,
  // merge or clear of this MSHR in the same cycle wins). handle_pri_req for a tag-miss M_PFR stream fill (req_pf_fill
  // set) from the probe's own request lines; only the req fields the MSHR reads are loaded (addr, mem_cmd, old_meta,
  // way_en). No acquire_on_alloc: s_refill_req sends the Acquire (prefetch source id) the next cycle, so the
  // allocation cycle's A-channel valid keeps the lane terms only.
  val pf_go = io.pf_pri_val.getOrElse(false.B)
  def handle_pf_req(pf: BoomStreamFillReq): UInt = {
    val victim_dirty = pf.old_meta.coh.onCacheControl(M_FLUSH)._1
    grantack.valid  := false.B
    refill_ctr      := 0.U
    req.uop.mem_cmd := M_PFR
    req.addr        := pf.addr
    req.tag_match   := false.B
    req.old_meta    := pf.old_meta
    req.way_en      := pf.way_en
    pf_fill         := true.B         // enableStreamFillPort implies enableL1DStreamFill
    req_needs_wb    := victim_dirty
    if (enableFastInstall) {
      installed  := false.B
      fast_wrote := false.B
      fast       := !victim_dirty     // FastInstall-R: a clean (or invalid) victim, as for a lane stream fill
    }
    new_coh := ClientMetadata.onReset
    if (mshrEarlyRestart) {
      commit_line := false.B
      lb_valid    := false.B
    }
    s_refill_req
  }

  // LowLatencyMissPath (mshrAcquireOnAlloc): an MSHR accepting a primary miss that needs a refill (tag miss, or tag
  // match without permission) drives the Acquire from io.req in the allocation cycle -- the same Acquire, with the
  // same source id, that s_refill_req presents (prefetch range for an L1D-prefetcher allocation: has_demand is
  // still false then) -- and skips s_refill_req if it fires; otherwise s_refill_req re-presents it next cycle.
  def acquire_on_alloc(ns: UInt): UInt = if (mshrAcquireOnAlloc) {
    val c0   = io.req.old_meta.coh
    val need = !io.req.tag_match || !c0.onAccess(io.req.uop.mem_cmd)._1
    val coh0 = Mux(io.req.tag_match, c0, ClientMetadata.onReset)
    val src  = if (enablePrefetching) {
      Mux(isPrefetch(io.req.uop.mem_cmd), BoomDCacheSourceIds.pfBase(cfg.nMSHRs).U +& io.id, io.id)
    } else io.id
    io.mem_acquire.valid := need
    io.mem_acquire.bits  := edge.AcquireBlock(
      fromSource      = src,
      toAddress       = (io.req.addr >> blockOffBits) << blockOffBits,
      lgSize          = lgCacheBlockBytes.U,
      growPermissions = coh0.onAccess(io.req.uop.mem_cmd)._2)._2
    Mux(ns === s_refill_req && io.mem_acquire.fire, s_refill_resp, ns)
  } else ns

  // The RPQ head is a plain load (drained from the line buffer; LowLatencyMissPath: or answered from the grant)
  val drain_load = (isRead(rpq.io.deq.bits.uop.mem_cmd) &&
                   !isWrite(rpq.io.deq.bits.uop.mem_cmd) &&
                   (rpq.io.deq.bits.uop.mem_cmd =/= M_XLR)) // LR should go through replay

  // TimingMshrRawHead: the head a load answer (line-buffer drain, late drain, early restart) is formed from: the RPQ
  // head before this cycle's branch kill / exception flush, its uop with the stored branch mask. The kill (b1 mask ->
  // BranchKillableQueue deq.valid) sat in front of the line-buffer read arbiter, the line-buffer read, LoadGen, the
  // response arbiter and the flow response queue into the LSU / PTW / IQ wakeups; a killed answer now goes out and the
  // D-cache's io.lsu.resp filter (or the response queue's enqueue) drops it. The RPQ dequeues it as before (it is dead).
  val rpq_head_v   = if (enableMshrRawHead) rpq.io.deq_raw_valid else rpq.io.deq.valid
  val rpq_head_uop = WireInit(rpq.io.deq.bits.uop)
  if (enableMshrRawHead) { rpq_head_uop.br_mask := rpq.io.deq_raw_mask }

  when (state === s_invalid) {
    io.req_pri_rdy := true.B
    grant_had_data := false.B

    when (io.req_pri_val && io.req_pri_rdy) {
      next_state := acquire_on_alloc(handle_pri_req(state)) // LowLatencyMissPath
    } .elsewhen (pf_go) {
      io.pf_req.foreach { pf => next_state := handle_pf_req(pf) } // StreamFillPort (lowest priority)
    }
  } .elsewhen (state === s_refill_req) {
    io.mem_acquire.valid := true.B
    // TODO: Use AcquirePerm if just doing permissions acquire
    // A refill started by the L1D prefetcher (no demand merged in yet) uses this
    // MSHR's id in the prefetch range, so the L2 can tell it from a demand miss.
    val acquire_source = if (enablePrefetching) {
      Mux(isPrefetch(req.uop.mem_cmd) && !has_demand, BoomDCacheSourceIds.pfBase(cfg.nMSHRs).U +& io.id, io.id)
    } else io.id
    io.mem_acquire.bits  := edge.AcquireBlock(
      fromSource      = acquire_source,
      toAddress       = Cat(req_tag, req_idx) << blockOffBits,
      lgSize          = lgCacheBlockBytes.U,
      growPermissions = grow_param)._2
    when (io.mem_acquire.fire) {
      next_state := s_refill_resp
    }
  } .elsewhen (state === s_refill_resp) {
    when (edge.hasData(io.mem_grant.bits)) {
      io.mem_grant.ready      := io.lb_write.ready
      io.lb_write.valid       := io.mem_grant.valid
      io.lb_write.bits.id     := io.id
      io.lb_write.bits.offset := refill_address_inc >> rowOffBits
      io.lb_write.bits.data   := io.mem_grant.bits.data
      if (enableFastInstall) {
        // FastInstall-R: the beat also goes into the victim way's row through the refill port (priority over the
        // other MSHRs' line-buffer commits, below the s3 store write). A beat that loses the port is held one cycle;
        // if it loses again it goes into the line buffer only and the refill falls back to the parent's sequence.
        when (fast) {
          io.refill.valid       := io.mem_grant.valid
          io.refill.bits.addr   := req_block_addr | refill_address_inc
          io.refill.bits.way_en := req.way_en
          io.refill.bits.wmask  := ~(0.U(rowWords.W))
          io.refill.bits.data   := io.mem_grant.bits.data
          io.refill_fast        := io.mem_grant.valid
          io.mem_grant.ready    := io.lb_write.ready && (io.refill.ready || fast_held)
          when (io.mem_grant.fire && !io.refill.ready) { fast := false.B }  // taken without its data write
          when (io.refill.fire) { fast_wrote := true.B }
        }
        when (io.mem_grant.valid && (io.mem_grant.bits.denied || io.mem_grant.bits.corrupt)) { fast := false.B }
      }
    } .otherwise {
      io.mem_grant.ready      := true.B
    }

    when (io.mem_grant.fire) {
      grant_had_data := edge.hasData(io.mem_grant.bits)
    }
    if (mshrEarlyRestart) {
      // LowLatencyMissPath early restart: a plain load at the RPQ head whose row is the arriving grant beat is
      // answered from the beat (same word select and LoadGen as s_drain_rpq_loads) and dequeued; the beat is still
      // written to the line buffer and the remaining loads drain as before. Repeats every beat for the new RPQ head.
      val er_rp_addr  = Cat(req_tag, req_idx, rpq.io.deq.bits.addr(blockOffBits-1,0))
      val er_word_idx = if (rowWords == 1) 0.U else er_rp_addr(log2Up(rowWords*coreDataBytes)-1, log2Up(wordBytes))
      val er_loadgen  = new LoadGen(rpq.io.deq.bits.uop.mem_size, rpq.io.deq.bits.uop.mem_signed, er_rp_addr,
                          io.mem_grant.bits.data >> Cat(er_word_idx, 0.U(log2Up(coreDataBits).W)), false.B, wordBytes)
      val er_row      = if (cacheDataBeats == 1) true.B else
                        rpq.io.deq.bits.addr(blockOffBits-1, rowOffBits) === (refill_address_inc >> rowOffBits)
      val er          = io.mem_grant.valid && edge.hasData(io.mem_grant.bits) && !io.mem_grant.bits.denied &&
                        !io.mem_grant.bits.corrupt && rpq_head_v && drain_load && er_row
      io.resp.valid         := er
      io.resp.bits.uop      := rpq_head_uop
      io.resp.bits.data     := er_loadgen.data
      io.resp.bits.is_hella := rpq.io.deq.bits.is_hella
      rpq.io.deq.ready      := io.resp.ready && er
      when (rpq.io.deq.fire) {
        commit_line := true.B
      }
    }
    when (refill_done) {
      if (mshrEarlyRestart) { lb_valid := edge.hasData(io.mem_grant.bits) }
      grantack.valid := edge.isRequest(io.mem_grant.bits)
      grantack.bits := edge.GrantAck(io.mem_grant.bits)
      next_state := Mux(grant_had_data, s_drain_rpq_loads, s_drain_rpq)
      assert(!(!grant_had_data && req_needs_wb))
      if (!mshrEarlyRestart) { commit_line := false.B } // LowLatencyMissPath: cleared at allocation instead
      new_coh := coh_on_grant

    }
  } .elsewhen (state === s_drain_rpq_loads) {
    // drain all loads for now (drain_load: module scope, LowLatencyMissPath)
    val rp_addr = Cat(req_tag, req_idx, rpq.io.deq.bits.addr(blockOffBits-1,0))
    val word_idx  = if (rowWords == 1) 0.U else rp_addr(log2Up(rowWords*coreDataBytes)-1, log2Up(wordBytes))
    val data      = io.lb_resp
    val data_word = data >> Cat(word_idx, 0.U(log2Up(coreDataBits).W))
    val loadgen = new LoadGen(rpq.io.deq.bits.uop.mem_size, rpq.io.deq.bits.uop.mem_signed,
      Cat(req_tag, req_idx, rpq.io.deq.bits.addr(blockOffBits-1,0)),
      data_word, false.B, wordBytes)


    rpq.io.deq.ready       := io.resp.ready && io.lb_read.ready && drain_load
    io.lb_read.valid       := rpq_head_v && drain_load
    io.lb_read.bits.id     := io.id
    io.lb_read.bits.offset := rpq.io.deq.bits.addr >> rowOffBits

    io.resp.valid     := rpq_head_v && io.lb_read.fire && drain_load
    io.resp.bits.uop  := rpq_head_uop
    io.resp.bits.data := loadgen.data
    io.resp.bits.is_hella := rpq.io.deq.bits.is_hella
    // L1DStreamFill: a stream fill with no demand is not parked: it takes the install branch below (and does not
    // re-arm the next-line slot). FastInstall-R: nor is a line with a beat already in the data array (iter 20 fix 2)
    val park_ok = (if (enableL1DStreamFill) !pf_fill else true.B) && (if (enableFastInstall) !fast_wrote else true.B)
    when (rpq.io.deq.fire) {
      commit_line   := true.B
    }
      .elsewhen (!fastIns && rpq.io.empty && !commit_line && park_ok)
    {
      when (!rpq.io.enq.fire) {
        next_state := s_mem_finish_1
        finish_to_prefetch := enablePrefetching.B
      }
    } .elsewhen (!fastIns && (rpq.io.empty || (rpq.io.deq.valid && !drain_load))) {
      // io.commit_val is for the prefetcher. it tells the prefetcher that this line was correctly acquired
      // The prefetcher should consider fetching the next line
      io.commit_val := (if (enableL1DStreamFill) !pf_fill || has_demand else true.B)
      next_state := s_meta_read
    }
    if (enableFastInstall) {
      // FastInstall-R: every beat is in the victim way: write {req_tag, coh_on_grant} now (waiting only while the prober
      // works on this set; probes are not held off, iter 20 fix 1), then the line is an ordinary hit. Loads already in
      // the RPQ keep draining from the line buffer; a write reaching the head afterwards takes s_drain_rpq ->
      // s_meta_write_req (dirty coherence); an empty RPQ finishes (GrantAck) and frees the MSHR.
      when (fast && !installed) {
        io.meta_write.valid         := !(io.prober_state.valid &&
                                         io.prober_state.bits(untagBits-1, blockOffBits) === req_idx)
        io.meta_write.bits.idx      := req_idx
        io.meta_write.bits.way_en   := req.way_en
        io.meta_write.bits.data.tag := req_tag
        io.meta_write.bits.data.coh := new_coh            // = coh_on_grant (set at refill_done)
        when (io.meta_write.fire) {
          installed     := true.B
          io.commit_val := (if (enableL1DStreamFill) !pf_fill || has_demand else true.B)
        }
      }
      when (fast && installed) {
        when (rpq.io.empty && !rpq.io.enq.fire) {
          next_state              := s_mem_finish_1
          finish_to_prefetch := false.B
        } .elsewhen (rpq.io.deq.valid && !drain_load) {
          next_state := s_drain_rpq                            // parent's replay -> s_meta_write_req (dirty coh)
        }
      }
    }
  } .elsewhen (state === s_meta_read) {
    io.meta_read.valid := !io.prober_state.valid || !grantack.valid || (io.prober_state.bits(untagBits-1,blockOffBits) =/= req_idx)
    io.meta_read.bits.idx := req_idx
    io.meta_read.bits.tag := req_tag
    io.meta_read.bits.way_en := req.way_en
    when (io.meta_read.fire) {
      next_state := s_meta_resp_1
    }
  } .elsewhen (state === s_meta_resp_1) {
    next_state := s_meta_resp_2
  } .elsewhen (state === s_meta_resp_2) {
    val needs_wb = io.meta_resp.bits.coh.onCacheControl(M_FLUSH)._1
    next_state := Mux(!io.meta_resp.valid, s_meta_read, // Prober could have nack'd this read
             Mux(needs_wb, s_meta_clear, s_commit_line))
  } .elsewhen (state === s_meta_clear) {
    io.meta_write.valid         := true.B
    io.meta_write.bits.idx      := req_idx
    io.meta_write.bits.data.coh := coh_on_clear
    io.meta_write.bits.data.tag := req_tag
    io.meta_write.bits.way_en   := req.way_en

    when (io.meta_write.fire) {
      next_state := s_wb_req
    }
  } .elsewhen (state === s_wb_req) {
    io.wb_req.valid          := true.B

    io.wb_req.bits.tag       := req.old_meta.tag
    io.wb_req.bits.idx       := req_idx
    io.wb_req.bits.param     := shrink_param
    io.wb_req.bits.way_en    := req.way_en
    io.wb_req.bits.source    := io.id
    io.wb_req.bits.voluntary := true.B
    when (io.wb_req.fire) {
      next_state := s_wb_resp
    }
  } .elsewhen (state === s_wb_resp) {
    when (io.wb_resp) {
      next_state := s_commit_line
    }
  } .elsewhen (state === s_commit_line) {
    io.lb_read.valid       := true.B
    io.lb_read.bits.id     := io.id
    io.lb_read.bits.offset := refill_ctr

    io.refill.valid       := io.lb_read.fire
    io.refill.bits.addr   := req_block_addr | (refill_ctr << rowOffBits)
    io.refill.bits.way_en := req.way_en
    io.refill.bits.wmask  := ~(0.U(rowWords.W))
    io.refill.bits.data   := io.lb_resp
    when (io.refill.fire) {
      refill_ctr := refill_ctr + 1.U
      when (refill_ctr === (cacheDataBeats - 1).U) {
        next_state := s_drain_rpq
      }
    }
  } .elsewhen (state === s_drain_rpq) {
    io.replay <> rpq.io.deq
    io.replay.bits.way_en    := req.way_en
    io.replay.bits.addr := Cat(req_tag, req_idx, rpq.io.deq.bits.addr(blockOffBits-1,0))
    when (io.replay.fire && isWrite(rpq.io.deq.bits.uop.mem_cmd)) {
      // Set dirty bit
      val (is_hit, _, coh_on_hit) = new_coh.onAccess(rpq.io.deq.bits.uop.mem_cmd)
      assert(is_hit, "We still don't have permissions for this store")
      new_coh := coh_on_hit
      if (mshrEarlyRestart) { lb_valid := false.B } // the line buffer no longer matches the line
    }
    when (rpq.io.empty && !rpq.io.enq.valid) {
      next_state := s_meta_write_req
    }
  } .elsewhen (state === s_meta_write_req) {
    io.meta_write.valid         := true.B
    io.meta_write.bits.idx      := req_idx
    io.meta_write.bits.data.coh := new_coh
    io.meta_write.bits.data.tag := req_tag
    io.meta_write.bits.way_en   := req.way_en
    when (io.meta_write.fire) {
      next_state := s_mem_finish_1
      finish_to_prefetch := false.B
    }
  } .elsewhen (state === s_mem_finish_1) {
    io.mem_finish.valid := grantack.valid
    io.mem_finish.bits  := grantack.bits
    when (io.mem_finish.fire || !grantack.valid) {
      grantack.valid := false.B
      next_state := s_mem_finish_2
    }
  } .elsewhen (state === s_mem_finish_2) {
    next_state := Mux(finish_to_prefetch, s_prefetch, s_invalid)
  } .elsewhen (state === s_prefetch) {
    io.req_pri_rdy := true.B
    when ((io.req_sec_val && !io.req_sec_rdy) || io.clear_prefetch) {
      next_state := s_invalid
    } .elsewhen (io.req_sec_val && io.req_sec_rdy) {
      val (is_hit, _, coh_on_hit) = new_coh.onAccess(io.req.uop.mem_cmd)
      when (is_hit) { // Proceed with refill
        new_coh := coh_on_hit
        if (mshrFastPrefetchHit) {
          // LowLatencyMissPath: a load drains from the line buffer next cycle, then the line is committed as after a
          // demand refill (s_drain_rpq_loads raises commit_val, re-arming the next-line prefetcher); other requests
          // install the line first, as before. The GrantAck was already sent: see drain_probe_rdy.
          val sec_is_load = isRead(io.req.uop.mem_cmd) && !isWrite(io.req.uop.mem_cmd) && io.req.uop.mem_cmd =/= M_XLR
          next_state       := Mux(sec_is_load, s_drain_rpq_loads, s_meta_read)
          commit_line := false.B
        } else {
          next_state := s_meta_read
        }
      } .otherwise { // Reacquire this line
        new_coh := ClientMetadata.onReset
        next_state := s_refill_req
        if (mshrEarlyRestart) { commit_line := false.B; lb_valid := false.B }
      }
    } .elsewhen (io.req_pri_val && io.req_pri_rdy) {
      grant_had_data := false.B
      next_state := acquire_on_alloc(handle_pri_req(state)) // LowLatencyMissPath
    } .elsewhen (pf_go) {
      io.pf_req.foreach { pf => // StreamFillPort (lowest priority: a lane clear, merge or allocation wins)
        grant_had_data := false.B
        next_state := handle_pf_req(pf)
      }
    }
  }

  // LowLatencyMissPath (mshrEarlyRestart) late drain: a plain load reaching the RPQ head after s_drain_rpq_loads --
  // while the line is being committed, or in s_drain_rpq until an RPQ store is replayed into the line -- is answered
  // from the line buffer (same word select and LoadGen as s_drain_rpq_loads) instead of waiting to be replayed
  // through the cache pipeline. The line is still held: the GrantAck goes out in s_mem_finish_1 (after a fast
  // prefetch hit, probe_rdy stays low until then). The state machine is unchanged.
  if (mshrEarlyRestart) {
    val late_drain = lb_valid && rpq_head_v && drain_load &&
                     state.isOneOf(s_meta_read, s_meta_resp_1, s_meta_resp_2, s_meta_clear, s_wb_req, s_wb_resp, s_drain_rpq)
    val ld_addr    = Cat(req_tag, req_idx, rpq.io.deq.bits.addr(blockOffBits-1,0))
    val ld_word    = if (rowWords == 1) 0.U else ld_addr(log2Up(rowWords*coreDataBytes)-1, log2Up(wordBytes))
    val ld_gen     = new LoadGen(rpq.io.deq.bits.uop.mem_size, rpq.io.deq.bits.uop.mem_signed, ld_addr,
                       io.lb_resp >> Cat(ld_word, 0.U(log2Up(coreDataBits).W)), false.B, wordBytes)
    when (late_drain) {
      io.replay.valid        := false.B
      rpq.io.deq.ready       := io.resp.ready && io.lb_read.ready
      io.lb_read.valid       := true.B
      io.lb_read.bits.id     := io.id
      io.lb_read.bits.offset := rpq.io.deq.bits.addr >> rowOffBits
      io.resp.valid          := io.lb_read.fire
      io.resp.bits.uop       := rpq_head_uop
      io.resp.bits.data      := ld_gen.data
      io.resp.bits.is_hella  := rpq.io.deq.bits.is_hella
    }
  }
}

class BoomIOMSHR(id: Int)(implicit edge: TLEdgeOut, p: Parameters) extends BoomModule()(p)
  with HasL1HellaCacheParameters
{
  val io = IO(new Bundle {
    val req  = Flipped(Decoupled(new BoomDCacheReq))
    val resp = Decoupled(new BoomDCacheResp)
    val mem_access = Decoupled(new TLBundleA(edge.bundle))
    val mem_ack    = Flipped(Valid(new TLBundleD(edge.bundle)))

    // We don't need brupdate in here because uncacheable operations are guaranteed non-speculative
  })

  def beatOffset(addr: UInt) = addr.extract(beatOffBits-1, wordOffBits)

  def wordFromBeat(addr: UInt, dat: UInt) = {
    val shift = Cat(beatOffset(addr), 0.U((wordOffBits+log2Ceil(wordBytes)).W))
    (dat >> shift)(wordBits-1, 0)
  }

  val req = Reg(new BoomDCacheReq)
  val grant_word = Reg(UInt(wordBits.W))

  val s_idle :: s_mem_access :: s_mem_ack :: s_resp :: Nil = Enum(4)

  val state = RegInit(s_idle)
  io.req.ready := state === s_idle

  val loadgen = new LoadGen(req.uop.mem_size, req.uop.mem_signed, req.addr, grant_word, false.B, wordBytes)

  val a_source  = id.U
  val a_address = req.addr
  val a_size    = req.uop.mem_size
  val a_data    = Fill(beatWords, req.data)

  val get      = edge.Get(a_source, a_address, a_size)._2
  val put      = edge.Put(a_source, a_address, a_size, a_data)._2
  val atomics  = if (edge.manager.anySupportLogical) {
    MuxLookup(req.uop.mem_cmd, (0.U).asTypeOf(new TLBundleA(edge.bundle)))(Array(
      M_XA_SWAP -> edge.Logical(a_source, a_address, a_size, a_data, TLAtomics.SWAP)._2,
      M_XA_XOR  -> edge.Logical(a_source, a_address, a_size, a_data, TLAtomics.XOR) ._2,
      M_XA_OR   -> edge.Logical(a_source, a_address, a_size, a_data, TLAtomics.OR)  ._2,
      M_XA_AND  -> edge.Logical(a_source, a_address, a_size, a_data, TLAtomics.AND) ._2,
      M_XA_ADD  -> edge.Arithmetic(a_source, a_address, a_size, a_data, TLAtomics.ADD)._2,
      M_XA_MIN  -> edge.Arithmetic(a_source, a_address, a_size, a_data, TLAtomics.MIN)._2,
      M_XA_MAX  -> edge.Arithmetic(a_source, a_address, a_size, a_data, TLAtomics.MAX)._2,
      M_XA_MINU -> edge.Arithmetic(a_source, a_address, a_size, a_data, TLAtomics.MINU)._2,
      M_XA_MAXU -> edge.Arithmetic(a_source, a_address, a_size, a_data, TLAtomics.MAXU)._2))
  } else {
    // If no managers support atomics, assert fail if processor asks for them
    assert(state === s_idle || !isAMO(req.uop.mem_cmd))
    (0.U).asTypeOf(new TLBundleA(edge.bundle))
  }
  assert(state === s_idle || req.uop.mem_cmd =/= M_XSC)

  io.mem_access.valid := state === s_mem_access
  io.mem_access.bits  := Mux(isAMO(req.uop.mem_cmd), atomics, Mux(isRead(req.uop.mem_cmd), get, put))

  val send_resp = isRead(req.uop.mem_cmd)

  io.resp.valid     := (state === s_resp) && send_resp
  io.resp.bits.is_hella := req.is_hella
  io.resp.bits.uop  := req.uop
  io.resp.bits.data := loadgen.data

  when (io.req.fire) {
    req   := io.req.bits
    state := s_mem_access
  }
  when (io.mem_access.fire) {
    state := s_mem_ack
  }
  // LowLatencyMissPath: through the flow tile crossing a zero-latency device (e.g. the sbus-attached TLBusTracer
  // control registers) can answer in the request's own cycle, and BoomMSHRFile consumes that ack at once, so take it.
  when ((state === s_mem_ack || io.mem_access.fire) && io.mem_ack.valid) {
    state := s_resp
    when (isRead(req.uop.mem_cmd)) {
      grant_word := wordFromBeat(req.addr, io.mem_ack.bits.data)
    }
  }
  when (state === s_resp) {
    when (!send_resp || io.resp.fire) {
      state := s_idle
    }
  }
}

class LineBufferReadReq(implicit p: Parameters) extends BoomBundle()(p)
  with HasL1HellaCacheParameters
{
  val id      = UInt(log2Ceil(nLBEntries).W)
  val offset  = UInt(log2Ceil(cacheDataBeats).W)
  def lb_addr = Cat(id, offset)
}

class LineBufferWriteReq(implicit p: Parameters) extends LineBufferReadReq()(p)
{
  val data   = UInt(encRowBits.W)
}

class LineBufferMetaWriteReq(implicit p: Parameters) extends BoomBundle()(p)
{
  val id   = UInt(log2Ceil(nLBEntries).W)
  val coh  = new ClientMetadata
  val addr = UInt(coreMaxAddrBits.W)
}

class LineBufferMeta(implicit p: Parameters) extends BoomBundle()(p)
  with HasL1HellaCacheParameters
{
  val coh  = new ClientMetadata
  val addr = UInt(coreMaxAddrBits.W)
}

class BoomMSHRFile(implicit edge: TLEdgeOut, p: Parameters) extends BoomModule()(p)
  with HasL1HellaCacheParameters
{
  val io = IO(new Bundle {
    val req  = Flipped(Vec(memWidth, Decoupled(new BoomDCacheReqInternal))) // Req from s2 of DCache pipe
    val req_is_probe = Input(Vec(memWidth, Bool()))
    val resp = Decoupled(new BoomDCacheResp)
    val secondary_miss = Output(Vec(memWidth, Bool()))
    val block_hit = Output(Vec(memWidth, Bool()))

    val brupdate       = Input(new BrUpdateInfo)
    val exception    = Input(Bool())
    val rob_pnr_idx  = Input(UInt(robAddrSz.W))
    val rob_head_idx = Input(UInt(robAddrSz.W))

    val mem_acquire  = Decoupled(new TLBundleA(edge.bundle))
    val mem_grant    = Flipped(Decoupled(new TLBundleD(edge.bundle)))
    val mem_finish   = Decoupled(new TLBundleE(edge.bundle))

    val refill     = Decoupled(new L1DataWriteReq)
    val meta_write = Decoupled(new L1MetaWriteReq)
    val meta_read  = Decoupled(new L1MetaReadReq)
    val meta_resp  = Input(Valid(new L1Metadata))
    val replay     = Decoupled(new BoomDCacheReqInternal)
    val prefetch   = Decoupled(new BoomDCacheReq)
    val wb_req     = Decoupled(new WritebackReq(edge.bundle))

    val prober_state = Input(Valid(UInt(coreMaxAddrBits.W)))

    val clear_all = Input(Bool()) // Clears all uncommitted MSHRs to prepare for fence

    val wb_resp   = Input(Bool())

    val fence_rdy = Output(Bool())
    val probe_rdy = Output(Bool())

    val refill_in_flight = Output(Bool())

    // L1DStreamFill: the s2 prefetch request is a stream fill; io.prefetch presents a stream fill; the training event,
    // the P-hit / unused counts from the D-cache; an MSHR meta write installs a prefetched line (mark it)
    val req_pf_fill   = Input(Bool())
    val prefetch_fill = Output(Bool())
    val pf_train      = Flipped(Valid(UInt((coreMaxAddrBits - lgCacheBlockBytes).W)))
    val pf_used       = Input(UInt(2.W))
    val pf_unused     = Input(Bool())
    val pf_mark       = Output(Bool())

    // StreamFillPort: the D-cache probe's probe-missed stream fill (a lowest-priority allocation: the D-cache presents
    // it only while no s2 lane can allocate), whether its line is already held by an MSHR, and the stream engine's
    // confirmed-stream fill candidates (physical lines) for the probe
    val pf_req       = if (enableStreamFillPort) Some(Flipped(Decoupled(new BoomStreamFillReq))) else None
    val pf_redundant = if (enableStreamFillPort) Some(Output(Bool())) else None
    val stream_fill  = if (enableStreamFillPort) Some(Decoupled(UInt((coreMaxAddrBits - lgCacheBlockBytes).W))) else None
  })

  val req_idx = OHToUInt(io.req.map(_.valid))
  val req     = io.req(req_idx)
  val req_is_probe = io.req_is_probe(0)

  for (w <- 0 until memWidth)
    io.req(w).ready := false.B

  // L1DStreamFill: the stream engine with the next-line slot inside it, instead of the bare NLPrefetcher
  val streamPf = if (enableL1DStreamFill) Some(Module(new L1DStreamFillPrefetcher(cfg.nMSHRs))) else None
  val prefetcher: DataPrefetcher = streamPf.getOrElse(if (enablePrefetching) Module(new NLPrefetcher)
                                                      else Module(new NullPrefetcher))

  io.prefetch <> prefetcher.io.prefetch


  val cacheable = edge.manager.supportsAcquireBFast(req.bits.addr, lgCacheBlockBytes.U)

  // --------------------
  // The MSHR SDQ
  val sdq_val      = RegInit(0.U(cfg.nSDQ.W))
  val sdq_alloc_id = PriorityEncoder(~sdq_val(cfg.nSDQ-1,0))
  val sdq_rdy      = !sdq_val.andR
  val sdq_enq      = req.fire && cacheable && isWrite(req.bits.uop.mem_cmd)
  val sdq          = Mem(cfg.nSDQ, UInt(coreDataBits.W))

  when (sdq_enq) {
    sdq(sdq_alloc_id) := req.bits.data
  }

  // --------------------
  // The LineBuffer Data
  // Holds refilling lines, prefetched lines
  // TimingLbPrivRead (timing): the line buffer in registers (lb_32x256 was the same 1W1R flop array) and each MSHR
  // reads its own rows (lb_read.bits.id is always its own id) on a private row mux, always ready. Gone: the shared
  // read arbiter (16-way grant + address mux), the 32:1 x 256-bit read mux, and the rule that blocked every read in a
  // grant-beat write cycle, which put the D channel (lb_write_arb fire) in front of each line-buffer answer's
  // io.resp.valid -> resp_arb -> flow respq -> LSU / PTW / IQ wakeup. An MSHR writes its rows only in s_refill_resp,
  // where it never reads them (the early restart answers from the beat), so no read meets a same-row write; answers
  // and line commits now also go on in grant-beat cycles.
  val lb      = if (enableTimingLbPrivRead) None else Some(Mem(nLBEntries * cacheDataBeats, UInt(encRowBits.W)))
  val lb_rows = if (enableTimingLbPrivRead) Some(Reg(Vec(nLBEntries * cacheDataBeats, UInt(encRowBits.W)))) else None
  // TimingMshrFastArb: the line-buffer read and response arbiters as FastPriorityArbiters (same function: log-depth
  // grant, one-hot data) on the MSHR answer -> line-buffer read -> response -> LSU -> IQ wakeup cone
  val lb_read_arb_io: Option[ArbiterIO[LineBufferReadReq]] = if (enableTimingLbPrivRead) None else Some(
    if (enableMshrFastArb) { val m = Module(new FastPriorityArbiter(new LineBufferReadReq, cfg.nMSHRs)); m.suggestName("lb_read_arb"); m.io }
    else                   { val m = Module(new Arbiter(new LineBufferReadReq, cfg.nMSHRs));             m.suggestName("lb_read_arb"); m.io })
  val lb_write_arb = Module(new Arbiter(new LineBufferWriteReq, cfg.nMSHRs))

  lb_write_arb.io.out.ready := true.B

  val lb_read_data = WireInit(0.U(encRowBits.W))
  lb_rows.foreach { rows =>
    when (lb_write_arb.io.out.fire) {
      rows(lb_write_arb.io.out.bits.lb_addr) := lb_write_arb.io.out.bits.data
    }
  }
  lb_read_arb_io.foreach { lb_read_arb =>
    lb_read_arb.out.ready := false.B
    when (lb_write_arb.io.out.fire) {
      lb.get.write(lb_write_arb.io.out.bits.lb_addr, lb_write_arb.io.out.bits.data)
    } .otherwise {
      lb_read_arb.out.ready := true.B
      when (lb_read_arb.out.fire) {
        lb_read_data := lb.get.read(lb_read_arb.out.bits.lb_addr)
      }
    }
  }
  // TimingLbPrivRead: MSHR i's rows are Cat(i, offset)
  def lbOwnRow(i: Int, offset: UInt): UInt =
    if (cacheDataBeats == 1) lb_rows.get(i)
    else VecInit((0 until cacheDataBeats).map(b => lb_rows.get(i * cacheDataBeats + b)))(offset)
  def widthMap[T <: Data](f: Int => T) = VecInit((0 until memWidth).map(f))




  val idx_matches = Wire(Vec(memWidth, Vec(cfg.nMSHRs, Bool())))
  val tag_matches = Wire(Vec(memWidth, Vec(cfg.nMSHRs, Bool())))
  val way_matches = Wire(Vec(memWidth, Vec(cfg.nMSHRs, Bool())))

  val tag_match   = widthMap(w => Mux1H(idx_matches(w), tag_matches(w)))
  val idx_match   = widthMap(w => idx_matches(w).reduce(_||_))
  val way_match   = widthMap(w => Mux1H(idx_matches(w), way_matches(w)))

  val wb_tag_list = Wire(Vec(cfg.nMSHRs, UInt(tagBits.W)))

  val meta_write_arb = Module(new Arbiter(new L1MetaWriteReq           , cfg.nMSHRs))
  val meta_read_arb  = Module(new Arbiter(new L1MetaReadReq            , cfg.nMSHRs))
  val wb_req_arb     = Module(new Arbiter(new WritebackReq(edge.bundle), cfg.nMSHRs))
  val replay_arb     = Module(new Arbiter(new BoomDCacheReqInternal    , cfg.nMSHRs))
  val resp_arb_io: ArbiterIO[BoomDCacheResp] =                                        // TimingMshrFastArb
    if (enableMshrFastArb) { val m = Module(new FastPriorityArbiter(new BoomDCacheResp, cfg.nMSHRs + nIOMSHRs)); m.suggestName("resp_arb"); m.io }
    else                   { val m = Module(new Arbiter(new BoomDCacheResp, cfg.nMSHRs + nIOMSHRs));             m.suggestName("resp_arb"); m.io }
  val refill_arb     = Module(new Arbiter(new L1DataWriteReq           , cfg.nMSHRs))

  val commit_vals    = Wire(Vec(cfg.nMSHRs, Bool()))
  val commit_addrs   = Wire(Vec(cfg.nMSHRs, UInt(coreMaxAddrBits.W)))
  val commit_cohs    = Wire(Vec(cfg.nMSHRs, new ClientMetadata))

  var sec_rdy   = false.B

  io.fence_rdy := true.B
  io.probe_rdy := true.B
  io.mem_grant.ready := false.B

  val mshr_alloc_idx = Wire(UInt())
  val pri_rdy = WireInit(false.B)
  val pri_val = req.valid && sdq_rdy && cacheable && !idx_match(req_idx)
  val mshrs = (0 until cfg.nMSHRs) map { i =>
    val mshr = Module(new BoomMSHR)
    mshr.io.id := i.U(log2Ceil(cfg.nMSHRs).W)

    for (w <- 0 until memWidth) {
      idx_matches(w)(i) := mshr.io.idx.valid && mshr.io.idx.bits === io.req(w).bits.addr(untagBits-1,blockOffBits)
      tag_matches(w)(i) := mshr.io.tag.valid && mshr.io.tag.bits === io.req(w).bits.addr >> untagBits
      way_matches(w)(i) := mshr.io.way.valid && mshr.io.way.bits === io.req(w).bits.way_en
    }
    wb_tag_list(i) := mshr.io.wb_req.bits.tag



    mshr.io.req_pri_val  := (i.U === mshr_alloc_idx) && pri_val
    mshr.io.req_pf_fill  := io.req_pf_fill // L1DStreamFill: prefetches come on lane 0 only
    when (i.U === mshr_alloc_idx) {
      pri_rdy := mshr.io.req_pri_rdy
    }

    mshr.io.req_sec_val  := req.valid && sdq_rdy && tag_match(req_idx) && idx_matches(req_idx)(i) && cacheable
    mshr.io.req          := req.bits
    mshr.io.req_is_probe := req_is_probe
    mshr.io.req.sdq_id   := sdq_alloc_id

    // Clear because of a FENCE, a request to the same idx as a prefetched line,
    // a probe to that prefetched line, all mshrs are in use
    mshr.io.clear_prefetch := ((io.clear_all && !req.valid)||
      (req.valid && idx_matches(req_idx)(i) && cacheable && !tag_match(req_idx)) ||
      (req_is_probe && idx_matches(req_idx)(i)))
    mshr.io.brupdate       := io.brupdate
    mshr.io.exception    := io.exception
    mshr.io.rob_pnr_idx  := io.rob_pnr_idx
    mshr.io.rob_head_idx := io.rob_head_idx

    mshr.io.prober_state := io.prober_state

    mshr.io.wb_resp      := io.wb_resp

    meta_write_arb.io.in(i) <> mshr.io.meta_write
    meta_read_arb.io.in(i)  <> mshr.io.meta_read
    mshr.io.meta_resp       := io.meta_resp
    wb_req_arb.io.in(i)     <> mshr.io.wb_req
    replay_arb.io.in(i)     <> mshr.io.replay
    refill_arb.io.in(i)     <> mshr.io.refill

    lb_read_arb_io match {
      case Some(lb_read_arb) =>
        lb_read_arb.in(i)      <> mshr.io.lb_read
        mshr.io.lb_resp        := lb_read_data
      case None =>             // TimingLbPrivRead: its own rows, never blocked
        mshr.io.lb_read.ready  := true.B
        mshr.io.lb_resp        := lbOwnRow(i, mshr.io.lb_read.bits.offset)
    }
    lb_write_arb.io.in(i)      <> mshr.io.lb_write

    commit_vals(i)  := mshr.io.commit_val
    commit_addrs(i) := mshr.io.commit_addr
    commit_cohs(i)  := mshr.io.commit_coh

    mshr.io.mem_grant.valid := false.B
    mshr.io.mem_grant.bits  := DontCare
    // Grants come back on either of this MSHR's ids (demand or prefetch range)
    val grant_is_mine = io.mem_grant.bits.source === i.U ||
      (if (enablePrefetching) io.mem_grant.bits.source === (BoomDCacheSourceIds.pfBase(cfg.nMSHRs) + i).U else false.B)
    when (grant_is_mine) {
      mshr.io.mem_grant <> io.mem_grant
    }

    sec_rdy   = sec_rdy || (mshr.io.req_sec_rdy && mshr.io.req_sec_val)
    resp_arb_io.in(i) <> mshr.io.resp

    when (!mshr.io.req_pri_rdy) {
      io.fence_rdy := false.B
    }
    for (w <- 0 until memWidth) {
      when (!mshr.io.probe_rdy && idx_matches(w)(i) && io.req_is_probe(w)) {
        io.probe_rdy := false.B
      }
    }

    mshr
  }

  // StreamFillPort: the probe's request has its own index / tag comparators (the lanes' idx_matches, block_hit,
  // secondary_miss and io.req(w).ready are unchanged) and allocates the allocation MSHR through its own request lines
  // into the MSHRs' lowest-priority branch. The D-cache presents it only while no s2 lane can allocate (lanes first,
  // one allocation per cycle). It needs no SDQ entry. A fill whose line an MSHR already holds is redundant (dropped).
  io.pf_req.foreach { pf =>
    val pf_idx         = pf.bits.addr(untagBits-1, blockOffBits)
    val pf_tag         = pf.bits.addr >> untagBits
    val pf_idx_matches = VecInit(mshrs.map(m => m.io.idx.valid && m.io.idx.bits === pf_idx))
    val pf_tag_matches = VecInit(mshrs.map(m => m.io.tag.valid && m.io.tag.bits === pf_tag))
    val pf_pri_val     = pf.valid && !pf_idx_matches.asUInt.orR   // no MSHR holds the set
    pf.ready            := pf_pri_val && pri_rdy
    io.pf_redundant.get := (pf_idx_matches.asUInt & pf_tag_matches.asUInt).orR
    for (i <- 0 until cfg.nMSHRs) {
      mshrs(i).io.pf_pri_val.get := (i.U === mshr_alloc_idx) && pf_pri_val
      mshrs(i).io.pf_req.get     := pf.bits
    }
  }

  // Try to round-robin the MSHRs
  val mshr_head      = RegInit(0.U(log2Ceil(cfg.nMSHRs).W))
  // StreamFillPort: a stream-fill allocation leaves its MSHR out of the next choice, so the lanes find a free allocation
  // MSHR the next cycle (after a lane allocation the parent's one-cycle gap stays); mshr_head moves on lane allocations
  if (enableMshrRotate) {
    require(cfg.nMSHRs >= 2, "MSHRRotate requires at least two MSHRs")
    val freeMask = VecInit(mshrs.map(_.io.req_pri_rdy)).asUInt
    val otherMask = freeMask & ~UIntToOH(mshr_alloc_idx, cfg.nMSHRs)
    val nextMask = Mux(otherMask.orR, otherMask, freeMask)
    mshr_alloc_idx := RegNext(AgePriorityEncoder(nextMask.asBools, mshr_head), 0.U(log2Ceil(cfg.nMSHRs).W))
    when (pri_rdy && pri_val) { mshr_head := WrapInc(mshr_head, cfg.nMSHRs) }
  } else {
    // Reflect the current allocation when selecting the next MSHR: req_pri_rdy_next comes from each MSHR's next_state,
    // so an MSHR taken this cycle (by a lane or by a stream fill) is already excluded from the next choice
    val mshr_head_next = Mux(pri_rdy && pri_val, WrapInc(mshr_alloc_idx, cfg.nMSHRs), mshr_head)
    mshr_head := mshr_head_next
    mshr_alloc_idx := RegNext(AgePriorityEncoder(mshrs.map(m => m.io.req_pri_rdy_next), mshr_head_next))
  }


  io.meta_write <> meta_write_arb.io.out
  io.meta_read  <> meta_read_arb.io.out
  io.wb_req     <> wb_req_arb.io.out

  val mmio_alloc_arb = Module(new Arbiter(Bool(), nIOMSHRs))


  var mmio_rdy = false.B

  val mmios = (0 until nIOMSHRs) map { i =>
    val id = BoomDCacheSourceIds.mmioBase(cfg.nMSHRs, enablePrefetching) + i // after wb unit and prefetch ids
    val mshr = Module(new BoomIOMSHR(id))

    mmio_alloc_arb.io.in(i).valid := mshr.io.req.ready
    mmio_alloc_arb.io.in(i).bits  := DontCare
    mshr.io.req.valid := mmio_alloc_arb.io.in(i).ready
    mshr.io.req.bits  := req.bits

    mmio_rdy = mmio_rdy || mshr.io.req.ready

    mshr.io.mem_ack.bits  := io.mem_grant.bits
    mshr.io.mem_ack.valid := io.mem_grant.valid && io.mem_grant.bits.source === id.U
    when (io.mem_grant.bits.source === id.U) {
      io.mem_grant.ready := true.B
    }

    resp_arb_io.in(cfg.nMSHRs + i) <> mshr.io.resp
    when (!mshr.io.req.ready) {
      io.fence_rdy := false.B
    }
    mshr
  }

  mmio_alloc_arb.io.out.ready := req.valid && !cacheable

  TLArbiter.lowestFromSeq(edge, io.mem_acquire, mshrs.map(_.io.mem_acquire) ++ mmios.map(_.io.mem_access))
  TLArbiter.lowestFromSeq(edge, io.mem_finish,  mshrs.map(_.io.mem_finish))

  // LowLatencyMissPath (mshrFlowResp): a response leaves in the cycle it is produced when the queue is empty. The
  // pass-through skips the queue's kill filter; io.lsu.resp (dcache.scala) re-filters branch kills and exceptions.
  // TimingMshrRawHead: the MSHRs may offer a killed answer (stored branch mask); a stored one is dropped at enqueue, a
  // flowing one keeps that mask for io.lsu.resp's kill filter (dcache.scala)
  val respq = Module(new BranchKillableQueue(new BoomDCacheResp, 4, u => u.uses_ldq, flow = mshrFlowResp,
                                             enqKill = enableMshrRawHead))
  respq.io.brupdate := io.brupdate
  respq.io.flush    := io.exception
  respq.io.enq      <> resp_arb_io.out
  io.resp           <> respq.io.deq

  for (w <- 0 until memWidth) {
    io.req(w).ready      := (w.U === req_idx) &&
      Mux(!cacheable, mmio_rdy, sdq_rdy && Mux(idx_match(w), tag_match(w) && sec_rdy, pri_rdy))
    io.secondary_miss(w) := idx_match(w) && way_match(w) && !tag_match(w)
    // FastInstall-R: a line its MSHR has installed (data written, tag written) is an ordinary hit
    io.block_hit(w)      := idx_match(w) && (if (enableFastInstall)
      Mux1H(idx_matches(w), (0 until cfg.nMSHRs).map(i => tag_matches(w)(i) && !mshrs(i).io.installed))
      else tag_match(w))
  }
  if (usingPMU) {
    val registry = p(PMUScopeKey).get
    // One selected input can allocate a new cacheable MSHR. Secondary merges,
    // permission upgrades and MMIO requests are excluded. Prefetches are included.
    val line_miss = PMUEventLogic.lineMissAllocation(
      req.fire, cacheable, idx_match(req_idx), req.bits.tag_match)
    registry.register("lsu.dcache_line_misses", line_miss, unit = "requests",
      description = "Accepted cacheable line-miss MSHR allocations including prefetches/speculation; excludes merges, permission upgrades and MMIO")
  }
  io.refill         <> refill_arb.io.out
  if (enableFastInstall) {
    // FastInstall-R: at most one grant beat arrives per cycle (one D channel); it wins the refill port over the other
    // MSHRs' line-buffer commits (a commit that loses re-reads its row next cycle: refill_ctr moves only on a fire)
    val fastBeat = mshrs.map(_.io.refill_fast)
    val anyFast  = fastBeat.reduce(_||_)
    for (i <- 0 until cfg.nMSHRs) {
      refill_arb.io.in(i).valid := mshrs(i).io.refill.valid && (fastBeat(i) || !anyFast)
      mshrs(i).io.refill.ready  := refill_arb.io.in(i).ready && (fastBeat(i) || !anyFast)
    }
  }

  val free_sdq = io.replay.fire && isWrite(io.replay.bits.uop.mem_cmd)

  io.replay <> replay_arb.io.out
  io.replay.bits.data := sdq(replay_arb.io.out.bits.sdq_id)

  when (io.replay.valid || sdq_enq) {
    sdq_val := sdq_val & ~(UIntToOH(replay_arb.io.out.bits.sdq_id) & Fill(cfg.nSDQ, free_sdq)) |
      PriorityEncoderOH(~sdq_val(cfg.nSDQ-1,0)) & Fill(cfg.nSDQ, sdq_enq)
  }

  io.refill_in_flight := mshrs.map(_.io.refill_active).reduce(_||_)

  // L1DStreamFill: an MSHR install marks its line prefetched; a demand merging into an MSHR that holds a prefetched line
  // no demand had asked for counts as a (late) use; the free-MSHR count gates the fills
  io.pf_mark := (0 until cfg.nMSHRs).map(i => meta_write_arb.io.in(i).fire && mshrs(i).io.pf_mark).reduce(_||_)
  io.prefetch_fill := false.B
  streamPf.foreach { sp =>
    io.prefetch_fill := sp.sio.prefetch_fill
    val late = RegNext((0 until cfg.nMSHRs).map(i => mshrs(i).io.req_sec_val && mshrs(i).io.req_sec_rdy &&
                         !isPrefetch(req.bits.uop.mem_cmd) && mshrs(i).io.pf_line).reduce(_||_), false.B)
    sp.sio.train      := io.pf_train
    sp.sio.free_mshrs := RegNext(PopCount(mshrs.map(_.io.req_pri_rdy)))
    sp.sio.clear      := io.clear_all
    sp.sio.used       := io.pf_used +& late.asUInt
    sp.sio.unused     := io.pf_unused
    io.stream_fill.foreach { sf => sf <> sp.sio.fill.get } // StreamFillPort: confirmed-stream fills to the D-cache probe
  }
  prefetcher.io.mshr_avail    := RegNext(pri_rdy)
  prefetcher.io.req_val       := RegNext(commit_vals.reduce(_||_))
  prefetcher.io.req_addr      := RegNext(Mux1H(commit_vals, commit_addrs))
  prefetcher.io.req_coh       := RegNext(Mux1H(commit_vals, commit_cohs))
}
