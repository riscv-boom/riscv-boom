//******************************************************************************
// Copyright (c) 2017 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Frontend
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.ifu

import chisel3._
import pmu.PMUScopeKey
import chisel3.util._

import org.chipsalliance.cde.config._
import freechips.rocketchip.subsystem._
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.rocket._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.tile._
import freechips.rocketchip.util._
import freechips.rocketchip.util.property._

import boom.v5.common._
import boom.v5.exu.{CommitExceptionSignals, BranchDecode, BrUpdateInfo, BranchDecodeSignals}
import boom.v5.util._


class FrontendResp(implicit p: Parameters) extends BoomBundle()(p) {
  val pc = UInt(vaddrBitsExtended.W)  // ID stage PC
  val data = UInt((fetchWidth * coreInstBits).W)
  val mask = UInt(fetchWidth.W)
  val xcpt = new FrontendExceptions
  val ghist = new GlobalHistory

  // fsrc provides the prediction FROM a branch in this packet
  // tsrc provides the prediction TO this packet
  val fsrc = UInt(BSRC_SZ.W)
  val tsrc = UInt(BSRC_SZ.W)

  // L0FetchCache: the packet came from the L0 at s1 (it is in F3 while its predictor lookup is at f2)
  val l0 = Bool()
}

class GlobalHistory(implicit p: Parameters) extends BoomBundle()(p)
  with HasBoomFrontendParameters
{
  // For the dual banked case, each bank ignores the contribution of the
  // last bank to the history. Thus we have to track the most recent update to the
  // history in that case
  val old_history = UInt(globalHistoryLength.W)

  val current_saw_branch_not_taken = Bool()

  // WideFetch32 (enableFineGHist): one history bit per sub-bank of at most ghistSubBankBytes: 1 for a taken
  // branch, 0 for a not-taken one, none if the sub-bank holds no branch. WideFetch32 used 8 B sub-banks (the
  // 16 B-fetch bank size); TageSC uses 4 B (ghistSubBankBytes = 4: up to 4 bits per 16 B bank). With one
  // sub-bank (flag off, or banks no larger than a sub-bank) this is stock BOOM's one bit per bank.
  def nGHistSubBanks: Int = if (enableFineGHist) (bankBytes / ghistSubBankBytes) max 1 else 1

  // Pending contribution of the most recent bank: new_hist_len bits, youngest in bit 0
  // (replaces stock BOOM's new_saw_branch_not_taken / new_saw_branch_taken).
  val new_hist_len  = UInt(log2Ceil(nGHistSubBanks+1).W)
  val new_hist_bits = UInt(nGHistSubBanks.W)

  val ras_idx = UInt(log2Ceil(nRasEntries).W)

  def shiftIn(hist: UInt, len: UInt, bits: UInt): UInt =
    (hist << len)(globalHistoryLength-1,0) | bits

  // (len, bits) added by one bank; not_taken/taken are bankWidth-wide slot masks, extra_nt per sub-bank
  def bankHist(not_taken: UInt, taken: UInt, extra_nt: UInt): (UInt, UInt) = {
    require(bankWidth % nGHistSubBanks == 0, "GlobalHistory: a bank must hold a whole number of sub-banks")
    val subWidth = bankWidth / nGHistSubBanks
    var len  = 0.U(log2Ceil(nGHistSubBanks+1).W)
    var bits = 0.U(nGHistSubBanks.W)
    for (s <- 0 until nGHistSubBanks) {
      val t = taken((s+1)*subWidth-1, s*subWidth).orR
      val n = not_taken((s+1)*subWidth-1, s*subWidth).orR || extra_nt(s)
      len  = Mux(t || n, len + 1.U, len)
      bits = Mux(t || n, Cat(bits, t)(nGHistSubBanks-1,0), bits)
    }
    (len, bits)
  }

  def histories(bank: Int) = {
    if (nBanks == 1) {
      old_history
    } else {
      require(nBanks == 2)
      if (bank == 0) {
        old_history
      } else {
        shiftIn(old_history, new_hist_len, new_hist_bits)
      }
    }
  }

  def ===(other: GlobalHistory): Bool = {
    ((old_history === other.old_history) &&
     (new_hist_len === other.new_hist_len) &&
     (new_hist_bits === other.new_hist_bits)
    )
  }
  def =/=(other: GlobalHistory): Bool = !(this === other)

  def update(branches: UInt, cfi_taken: Bool, cfi_is_br: Bool, cfi_idx: UInt,
    cfi_valid: Bool, addr: UInt,
    cfi_is_call: Bool, cfi_is_ret: Bool): GlobalHistory = {
    val cfi_idx_fixed = cfi_idx(log2Ceil(fetchWidth)-1,0)
    val cfi_idx_oh = UIntToOH(cfi_idx_fixed)
    val new_history = Wire(new GlobalHistory)

    val not_taken_branches = branches & Mux(cfi_valid,
                                            MaskLower(cfi_idx_oh) & ~Mux(cfi_is_br && cfi_taken, cfi_idx_oh, 0.U(fetchWidth.W)),
                                            ~(0.U(fetchWidth.W)))
    val taken_branches = Mux(cfi_valid && cfi_taken && cfi_is_br, cfi_idx_oh, 0.U(fetchWidth.W))
    // current_saw_branch_not_taken counts in the sub-bank that holds the fetch address
    val first_sub = if (nGHistSubBanks == 1) 0.U else addr(log2Ceil(bankBytes)-1, log2Ceil(bankBytes/nGHistSubBanks))
    val first_nt  = Mux(current_saw_branch_not_taken, UIntToOH(first_sub, nGHistSubBanks), 0.U(nGHistSubBanks.W))

    new_history := DontCare
    new_history.current_saw_branch_not_taken := false.B
    if (nBanks == 1) {
      // In the single bank case every bank sees the history including the previous bank
      val (len, bits) = bankHist(not_taken_branches, taken_branches, first_nt)
      new_history.old_history   := shiftIn(histories(0), len, bits)
      new_history.new_hist_len  := 0.U
      new_history.new_hist_bits := 0.U
    } else {
      // In the two bank case every bank ignore the history added by the previous bank
      val cfi_in_bank_0 = cfi_valid && cfi_taken && cfi_idx_fixed < bankWidth.U
      val ignore_second_bank = cfi_in_bank_0 || mayNotBeDualBanked(addr)

      val (len0, bits0) = bankHist(not_taken_branches(bankWidth-1,0), taken_branches(bankWidth-1,0), first_nt)
      val (len1, bits1) = bankHist(not_taken_branches(fetchWidth-1,bankWidth), taken_branches(fetchWidth-1,bankWidth),
                                   0.U(nGHistSubBanks.W))
      when (ignore_second_bank) {
        new_history.old_history   := histories(1)
        new_history.new_hist_len  := len0
        new_history.new_hist_bits := bits0
      } .otherwise {
        new_history.old_history   := shiftIn(histories(1), len0, bits0)
        new_history.new_hist_len  := len1
        new_history.new_hist_bits := bits1
      }
    }
    new_history.ras_idx := Mux(cfi_valid && cfi_is_call, WrapInc(ras_idx, nRasEntries),
                           Mux(cfi_valid && cfi_is_ret , WrapDec(ras_idx, nRasEntries), ras_idx))
    new_history
  }

  // TimingF1GhistOH (timing): update() with the CFI as a one-hot plus the mask of the slots up to it (cfi_lowmask =
  // MaskLower(cfi_idx_oh) whenever cfi_valid), and the two-bank choice folded into one shift amount, so a late redirect
  // reaches the 128-bit history through one select level (no priority encode / decode, no shift-then-mux). Same result
  // as update(branches, cfi_taken, cfi_is_br, OHToUInt(cfi_idx_oh), cfi_valid, addr, cfi_is_call, cfi_is_ret).
  def updateOH(branches: UInt, cfi_taken: Bool, cfi_is_br: Bool, cfi_idx_oh: UInt, cfi_lowmask: UInt,
    cfi_valid: Bool, addr: UInt, cfi_is_call: Bool, cfi_is_ret: Bool): GlobalHistory = {
    val new_history = Wire(new GlobalHistory)

    val not_taken_branches = branches & Mux(cfi_valid,
                                            cfi_lowmask & ~Mux(cfi_is_br && cfi_taken, cfi_idx_oh, 0.U(fetchWidth.W)),
                                            ~(0.U(fetchWidth.W)))
    val taken_branches = Mux(cfi_valid && cfi_taken && cfi_is_br, cfi_idx_oh, 0.U(fetchWidth.W))
    val first_sub = if (nGHistSubBanks == 1) 0.U else addr(log2Ceil(bankBytes)-1, log2Ceil(bankBytes/nGHistSubBanks))
    val first_nt  = Mux(current_saw_branch_not_taken, UIntToOH(first_sub, nGHistSubBanks), 0.U(nGHistSubBanks.W))

    new_history := DontCare
    new_history.current_saw_branch_not_taken := false.B
    if (nBanks == 1) {
      val (len, bits) = bankHist(not_taken_branches, taken_branches, first_nt)
      new_history.old_history   := shiftIn(histories(0), len, bits)
      new_history.new_hist_len  := 0.U
      new_history.new_hist_bits := 0.U
    } else {
      val cfi_in_bank_0 = cfi_valid && cfi_taken && cfi_idx_oh(bankWidth-1, 0).orR
      val ignore_second_bank = cfi_in_bank_0 || mayNotBeDualBanked(addr)

      val (len0, bits0) = bankHist(not_taken_branches(bankWidth-1,0), taken_branches(bankWidth-1,0), first_nt)
      val (len1, bits1) = bankHist(not_taken_branches(fetchWidth-1,bankWidth), taken_branches(fetchWidth-1,bankWidth),
                                   0.U(nGHistSubBanks.W))
      // ignore_second_bank: histories(1) itself, which is shiftIn(histories(1), 0, 0)
      new_history.old_history   := shiftIn(histories(1), Mux(ignore_second_bank, 0.U, len0),
                                                         Mux(ignore_second_bank, 0.U, bits0))
      new_history.new_hist_len  := Mux(ignore_second_bank, len0, len1)
      new_history.new_hist_bits := Mux(ignore_second_bank, bits0, bits1)
    }
    new_history.ras_idx := Mux(cfi_valid && cfi_is_call, WrapInc(ras_idx, nRasEntries),
                           Mux(cfi_valid && cfi_is_ret , WrapDec(ras_idx, nRasEntries), ras_idx))
    new_history
  }

}

/**
 * Parameters to manage a L1 Banked ICache
 */
trait HasBoomFrontendParameters extends HasL1ICacheParameters
{
  // How many banks does the ICache use?
  val nBanks = if (cacheParams.fetchBytes <= 8) 1 else 2
  // How many bytes wide is a bank?
  val bankBytes = fetchBytes/nBanks

  val bankWidth = fetchWidth/nBanks

  require(nBanks == 1 || nBanks == 2)



  // How many "chunks"/interleavings make up a cache line?
  val numChunks = cacheParams.blockBytes / bankBytes

  // Which bank is the address pointing to?
  def bank(addr: UInt) = if (nBanks == 2) addr(log2Ceil(bankBytes)) else 0.U
  def isLastBankInBlock(addr: UInt) = {
    (nBanks == 2).B && addr(blockOffBits-1, log2Ceil(bankBytes)) === (numChunks-1).U
  }
  // SeamlessFetch (enableLineCrossFetch): a fetch in the last 16 B bank of a 64 B line reads the next line's first
  // bank too (same 4 KiB page; the I-cache reports cross_ok when that line hit), so only the last bank of a page
  // stays single-banked. fetchMask, nextFetch, bankMask, the global-history update and the predictor's bank-0
  // lookup/update gating all follow this one rule.
  def lineCross: Boolean = tileParams.core.asInstanceOf[BoomCoreParams].enableLineCrossFetch && nBanks == 2
  def isLastBankInPage(addr: UInt) = addr(pgIdxBits-1, log2Ceil(bankBytes)).andR
  // L0FetchCache: the L0 fetch path (two 16 B-bank arrays) is built with two banks per packet, and only when its packets
  // get TAGE's directions: EarlyPredict's f2 view (bpdTageAtF2) or L0RegEntry's registered entry and F3 check
  def l0FetchOn: Boolean = tileParams.core.asInstanceOf[BoomCoreParams].enableL0Fetch && nBanks == 2 &&
    (tileParams.core.asInstanceOf[BoomCoreParams].bpdTageAtF2 || tileParams.core.asInstanceOf[BoomCoreParams].enableL0RegEntry)
  // L0RegEntry (fetch): an L0 packet's first F3 cycle uses the registered f1 directions; TAGE's f2 decision only checks it
  def l0RegEntryOn: Boolean = l0FetchOn && tileParams.core.asInstanceOf[BoomCoreParams].enableL0RegEntry
  def mayNotBeDualBanked(addr: UInt) = {
    require(nBanks == 2)
    isLastBankInBlock(addr) && (if (lineCross) isLastBankInPage(addr) else true.B)
  }

  def blockAlign(addr: UInt) = ~(~addr | (cacheParams.blockBytes-1).U)
  def bankAlign(addr: UInt) = ~(~addr | (bankBytes-1).U)

  def fetchIdx(addr: UInt) = addr >> log2Ceil(fetchBytes)

  def nextBank(addr: UInt) = bankAlign(addr) + bankBytes.U
  def nextFetch(addr: UInt) = {
    if (nBanks == 1) {
      bankAlign(addr) + bankBytes.U
    } else {
      require(nBanks == 2)
      bankAlign(addr) + Mux(mayNotBeDualBanked(addr), bankBytes.U, fetchBytes.U)
    }
  }

  def fetchMask(addr: UInt) = {
    val idx = addr.extract(log2Ceil(fetchWidth)+log2Ceil(coreInstBytes)-1, log2Ceil(coreInstBytes))
    if (nBanks == 1) {
      ((1 << fetchWidth)-1).U << idx
    } else {
      val shamt = idx.extract(log2Ceil(fetchWidth)-2, 0)
      val end_mask = Mux(mayNotBeDualBanked(addr), Fill(fetchWidth/2, 1.U), Fill(fetchWidth, 1.U))
      ((1 << fetchWidth)-1).U << shamt & end_mask
    }
  }

  def bankMask(addr: UInt) = {
    val idx = addr.extract(log2Ceil(fetchWidth)+log2Ceil(coreInstBytes)-1, log2Ceil(coreInstBytes))
    if (nBanks == 1) {
      1.U(1.W)
    } else {
      Mux(mayNotBeDualBanked(addr), 1.U(2.W), 3.U(2.W))
    }
  }
}



/**
 * Bundle passed into the FetchBuffer and used to combine multiple
 * relevant signals together.
 */
class FetchBundle(implicit p: Parameters) extends BoomBundle
  with HasBoomFrontendParameters
{
  val pc            = UInt(vaddrBitsExtended.W)
  val next_pc       = UInt(vaddrBitsExtended.W)
  val edge_inst     = Vec(nBanks, Bool()) // True if 1st instruction in this bundle is pc - 2
  val insts         = Vec(fetchWidth, Bits(32.W))
  val exp_insts     = Vec(fetchWidth, Bits(32.W))

  // Information for sfb folding
  // NOTE: This IS NOT equivalent to uop.pc_lob, that gets calculated in the FB
  val sfbs                 = Vec(fetchWidth, Bool())
  val sfb_masks            = Vec(fetchWidth, UInt((2*fetchWidth).W))
  val sfb_dests            = Vec(fetchWidth, UInt((1+log2Ceil(fetchBytes)).W))
  val shadowable_mask      = Vec(fetchWidth, Bool())
  val shadowed_mask        = Vec(fetchWidth, Bool())

  val cfi_idx       = Valid(UInt(log2Ceil(fetchWidth).W))
  val cfi_type      = UInt(CFI_SZ.W)
  val cfi_is_call   = Bool()
  val cfi_is_ret    = Bool()
  val cfi_npc_plus4 = Bool()

  val ras_top       = UInt(vaddrBitsExtended.W)
  // Tage8RasCkpt: the RAS entries below the top (entry k-1 = ras[ras_idx - k]), checkpointed in the FTQ
  val ras_ckpt      = Vec((numRasCkptEntries-1) max 1, UInt(vaddrBitsExtended.W))

  val ftq_idx       = UInt(log2Ceil(ftqSz).W)
  val mask          = UInt(fetchWidth.W) // mark which words are valid instructions
  // F4DecodeBypass: slot i's one-hot rank among the packet's valid slots (0 if invalid or rank >= coreWidth)
  val fbp_rank      = if (enableFBDecodeBypass) Some(Vec(fetchWidth, UInt(coreWidth.W))) else None

  val br_mask       = UInt(fetchWidth.W)

  val ghist         = new GlobalHistory
  val lhist         = Vec(nBanks, UInt(localHistoryLength.W))

  val xcpt_pf_if    = Bool() // I-TLB miss (instruction fetch fault).
  val xcpt_ae_if    = Bool() // Access exception.

  val bp_debug_if_oh= Vec(fetchWidth, Bool())
  val bp_xcpt_if_oh = Vec(fetchWidth, Bool())

  val end_half      = Valid(UInt(16.W))


  val bpd_meta      = Vec(nBanks, UInt())
  // L0FetchCache: an L0-path packet in its first F3 cycle, whose bpd_meta is not known yet (the FTQ skips its
  // enqueue-time meta write; the frontend writes it a cycle later through enq_meta_late, or patches it in F4)
  val l0_late       = Bool()

  // Source of the prediction from this bundle
  val fsrc    = UInt(BSRC_SZ.W)
  // Source of the prediction to this bundle
  val tsrc    = UInt(BSRC_SZ.W)
}



/**
 * BOOM-specific extension of FrontendPerfEvents with I-cache lookup counter.
 * Avoids modifying rocket-chip's shared FrontendPerfEvents.
 */
class BoomFrontendPerfEvents extends FrontendPerfEvents {
  val lookups = Bool() // Resolved I-cache lookup outcomes (io.resp.valid || s2_miss); miss-rate denominator
  val icacheStall = Bool() // Cycle-level: frontend stalled on I-cache miss (not TLB miss)
  val itlbStall = Bool()   // Cycle-level: frontend stalled on I-TLB miss
}

/**
 * IO for the BOOM Frontend to/from the CPU
 */
class BoomFrontendIO(implicit p: Parameters) extends BoomBundle
{
  // Give the backend a packet of instructions.
  val fetchpacket       = Flipped(new DecoupledIO(new FetchBufferResp))

  // 1 for xcpt/jalr/auipc/flush
  // FastRecovery: 2 more (2/3) for the E-cycle / b1 mispredict redirect
  val get_pc            = Flipped(Vec(numFtqGetPcPorts, new GetPCFromFtqIO()))
  val debug_ftq_idx     = Output(Vec(coreWidth, UInt(log2Ceil(ftqSz).W)))
  val debug_fetch_pc    = Input(Vec(coreWidth, UInt(vaddrBitsExtended.W)))

  // Breakpoint info
  val status            = Output(new MStatus)
  val bp                = Output(Vec(nBreakpoints, new BP))
  val mcontext          = Output(UInt(coreParams.mcontextWidth.W))
  val scontext          = Output(UInt(coreParams.scontextWidth.W))

  val sfence = Valid(new SFenceReq)

  val brupdate          = Output(new BrUpdateInfo)

  // Redirects change the PC
  val redirect_flush   = Output(Bool()) // Flush and hang the frontend?
  val redirect_val     = Output(Bool()) // Redirect the frontend?
  val redirect_pc      = Output(UInt()) // Where do we redirect to?
  val redirect_ftq_idx = Output(UInt()) // Which ftq entry should we reset to?
  val redirect_ghist   = Output(new GlobalHistory) // What are we setting as the global history?

  val commit = Valid(UInt(ftqSz.W))

  val flush_icache = Output(Bool())

  val perf = Input(new BoomFrontendPerfEvents)
}

/**
 * Top level Frontend class
 *
 * @param icacheParams parameters for the icache
 * @param hartid id for the hardware thread of the core
 */
class BoomFrontend(val icacheParams: ICacheParams, staticIdForMetadataUseOnly: Int)(implicit p: Parameters) extends LazyModule
{
  lazy val module = new BoomFrontendModule(this)
  val icache = LazyModule(new boom.v5.ifu.ICache(icacheParams, staticIdForMetadataUseOnly))
  val masterNode = icache.masterNode
  val resetVectorSinkNode = BundleBridgeSink[UInt](Some(() =>
    UInt(masterNode.edges.out.head.bundle.addressBits.W)))
}

/**
 * Bundle wrapping the IO for the Frontend as a whole
 *
 * @param outer top level Frontend class
 */
class BoomFrontendBundle(val outer: BoomFrontend) extends CoreBundle()(outer.p)
{
  val cpu = Flipped(new BoomFrontendIO())
  val ptw = new TLBPTWIO()
}

/**
 * Main Frontend module that connects the icache, TLB, fetch controller,
 * and branch prediction pipeline together.
 *
 * @param outer top level Frontend class
 */
class BoomFrontendModule(outer: BoomFrontend) extends LazyModuleImp(outer)
  with HasBoomCoreParameters
  with HasBoomFrontendParameters
{
  val io = IO(new BoomFrontendBundle(outer))
  val io_reset_vector = outer.resetVectorSinkNode.bundle
  implicit val edge = outer.masterNode.edges.out(0)
  require(fetchWidth*coreInstBytes == outer.icacheParams.fetchBytes)

  val bpd = Module(new BranchPredictor)
  bpd.io.f3_fire := false.B
  bpd.io.l0_chk_taken.foreach(_ := 0.U) // TimingL0MisFanout (driven in the F3 block)
  bpd.io.l0_chk_mask.foreach(_ := 0.U)
  val ras = Module(new BoomRAS)

  val icache = outer.icache.module
  icache.io.invalidate := io.cpu.flush_icache
  val tlb = Module(new TLB(true, log2Ceil(fetchBytes), TLBConfig(
    nSets = nTLBSets,
    nWays = nTLBWays,
    nSectors = outer.icacheParams.nTLBBasePageSectors,
    nSuperpageEntries = outer.icacheParams.nTLBSuperpages)))
  io.ptw <> tlb.io.ptw
  io.cpu.perf.tlbMiss := io.ptw.req.fire
  io.cpu.perf.acquire := icache.io.perf.acquire
  if (usingPMU) {
    val registry = p(PMUScopeKey).get
    registry.register("frontend.icache_line_misses", icache.io.perf.acquire, unit = "requests",
      description = "Accepted instruction-cache refill requests, including speculative fetches")
    registry.register("frontend.itlb_walk_requests", io.ptw.req.fire, unit = "requests",
      description = "Accepted instruction-side PTW requests, including speculative translations")
  }
  io.cpu.perf.lookups := icache.io.perf.lookups

  // L0FetchCache: the L0 instruction store, looked up with the L1I at s0 / s1 (see the L0 block after F3)
  val l0 = if (l0FetchOn) Some(Module(new L0FetchCache)) else None
  val s1_l0_hit = WireInit(false.B) // L0FetchCache: the s1 packet enters F3 from the L0 this cycle
  // L0RegEntry: the L0 hit as the s0 next-PC select sees it, without s1_l0_hit's F3-ready term (F3 waits for TAGE's
  // check of an L0 packet). It differs only when F3 cannot take the hit, which then goes to s2 as an L1 access (with a
  // TLB miss it replays from s2, killing the fetch this let through), so no TAGE path reaches the s0 select.
  val s1_l0_hit_s0 = WireInit(false.B)
  // L0RegEntry: TAGE disagrees with the registered f1 directions an L0 packet's first F3 cycle used (it waits in F3)
  val l0_mis = WireInit(false.B)
  // L0RegEntry: the registered f1 directions (an L0 packet's f2 view, and the f2 directions without the f2 override)
  val f1r_taken = RegNext(VecInit(bpd.io.resp.f1.preds.map(_.taken)))

  // --------------------------------------------------------
  // **** NextPC Select (F0) ****
  //      Send request to ICache
  // --------------------------------------------------------

  val s0_vpc       = WireInit(0.U(vaddrBitsExtended.W))
  // TimingS0NextBank (timing): nextBank(s0_vpc), muxed from per-source precomputed values (every s0_vpc source below
  // sets it), for the predictors' bank-0 index and the L0's second-bank address: no incrementer follows the s0 select
  val s0_nb        = WireInit(bankBytes.U(vaddrBitsExtended.W))
  def nb40(x: UInt): UInt = nextBank(x.pad(vaddrBitsExtended))
  val s0_ghist     = WireInit((0.U).asTypeOf(new GlobalHistory))
  val s0_tsrc      = WireInit(0.U(BSRC_SZ.W))
  val s0_valid     = WireInit(false.B)
  val s0_is_replay = WireInit(false.B)
  val s0_is_sfence = WireInit(false.B)
  val s0_replay_resp = Wire(new TLBResp(log2Ceil(fetchBytes)))
  val s0_replay_bpd_resp = Wire(new BranchPredictionBundle)
  val s0_replay_ppc  = Wire(UInt())
  val s0_s1_use_f3_bpd_resp = WireInit(false.B)
  // TimingS0F1Last (timing): f1's next PC / next bank (the late uBTB / BTB decision through the first-redirect select)
  // enter s0 at the last frontend level, below only the sfence / core redirect: the f1 block sets s0_f1_take, every
  // later frontend source (f2 replay / redirect, F3 / F3RedirectReg, the L0 late JALR fix) clears it with early
  // selects, and f1's values are muxed in behind them, just before the sfence / redirect block. Same s0 values.
  val s0_f1_take = WireInit(false.B)




  when (RegNext(reset.asBool) && !reset.asBool) {
    s0_valid   := true.B
    s0_vpc     := io_reset_vector
    if (enableTimingS0NextBank) { s0_nb := nb40(io_reset_vector) }
    s0_ghist   := (0.U).asTypeOf(new GlobalHistory)
    s0_tsrc    := BSRC_C
  }

  icache.io.req.valid     := s0_valid
  icache.io.req.bits.addr := s0_vpc
  icache.io.req_nb        := s0_nb // TimingS0NextBank (read only with the flag)

  bpd.io.f0_req.valid      := s0_valid
  bpd.io.f0_req.bits.pc    := s0_vpc
  bpd.io.f0_req.bits.ghist := s0_ghist
  bpd.io.f0_nb             := s0_nb // TimingS0NextBank (read only with the flag)
  if (enableTimingS0NextBank) {
    assert(!s0_valid || s0_nb === nextBank(s0_vpc), "[frontend] TimingS0NextBank: s0_nb is not nextBank(s0_vpc)")
  }

  // --------------------------------------------------------
  // **** ICache Access (F1) ****
  //      Translate VPC
  // --------------------------------------------------------
  val s1_vpc       = RegNext(s0_vpc)
  val s1_valid     = RegNext(s0_valid, false.B)
  val s1_ghist     = RegNext(s0_ghist)
  val s1_is_replay = RegNext(s0_is_replay)
  val s1_is_sfence = RegNext(s0_is_sfence)
  val f1_clear     = WireInit(false.B)
  val s1_tsrc      = RegNext(s0_tsrc)
  tlb.io.req.valid      := (s1_valid && !s1_is_replay && !f1_clear) || s1_is_sfence
  tlb.io.req.bits.cmd   := DontCare
  tlb.io.req.bits.vaddr := s1_vpc
  tlb.io.req.bits.passthrough := false.B
  tlb.io.req.bits.size  := log2Ceil(coreInstBytes * fetchWidth).U
  tlb.io.req.bits.v     := io.ptw.status.v
  tlb.io.req.bits.prv   := io.ptw.status.prv
  tlb.io.sfence         := RegNext(io.cpu.sfence)
  tlb.io.kill           := false.B

  val s1_tlb_miss = !s1_is_replay && tlb.io.resp.miss
  val s1_tlb_resp = Mux(s1_is_replay, RegNext(s0_replay_resp), tlb.io.resp)
  val s1_ppc  = Mux(s1_is_replay, RegNext(s0_replay_ppc), tlb.io.resp.paddr)
  val s1_bpd_resp = bpd.io.resp.f1

  icache.io.s1_paddr := s1_ppc
  icache.io.s1_kill  := tlb.io.resp.miss || f1_clear

  val f1_mask = fetchMask(s1_vpc)
  val f1_redirects = (0 until fetchWidth) map { i =>
    s1_valid && f1_mask(i) && s1_bpd_resp.preds(i).predicted_pc.valid &&
    (s1_bpd_resp.preds(i).is_jal ||
      (s1_bpd_resp.preds(i).is_br && s1_bpd_resp.preds(i).taken))
  }
  val f1_redirect_idx = PriorityEncoder(f1_redirects)
  val f1_do_redirect = f1_redirects.reduce(_||_) && useBPD.B
  val f1_targs = s1_bpd_resp.preds.map(_.predicted_pc.bits)
  // EarlyPredict: a BTB-predicted call / return at f1 (the call/ret bits come only from a BTB hit). A return takes its
  // target from the early RAS copy at this stage's ras_idx; a call pushes its return address into that copy.
  // TimingF1GhistOH (timing): the first f1 redirect as a one-hot from one prefix OR (no priority encode + decode behind
  // the f1 predictions); the call / return bits, the target and the history update select with it
  def firstOH(v: UInt): UInt = v & ~((MaskUpper(v) << 1)(v.getWidth-1, 0)) // the lowest set bit, one-hot
  val f1_red_vec = VecInit(f1_redirects).asUInt
  val f1_red_pre = (MaskUpper(f1_red_vec) << 1)(fetchWidth-1, 0) // a redirect in an older slot
  val f1_red_oh  = f1_red_vec & ~f1_red_pre                      // firstOH(f1_red_vec)
  def f1Sel(f: BranchPrediction => Bool): Bool =
    if (enableTimingF1GhistOH) Mux1H(f1_red_oh, s1_bpd_resp.preds.map(f)) else f(s1_bpd_resp.preds(f1_redirect_idx))
  def f1SelU(v: Seq[UInt]): UInt = if (enableTimingF1GhistOH) Mux1H(f1_red_oh, v) else v(f1_redirect_idx)
  val f1_is_call = enableEarlyRAS.B && f1_do_redirect && f1Sel(_.is_call)
  val f1_is_ret  = enableEarlyRAS.B && f1_do_redirect && f1Sel(_.is_ret)
  ras.io.f1_read_idx := s1_ghist.ras_idx
  val f1_predicted_target = Mux(f1_do_redirect,
                                Mux(f1_is_ret, ras.io.f1_read_addr, f1SelU(f1_targs)),
                                nextFetch(s1_vpc))
  // TimingS0NextBank: the same select over each candidate's nextBank (the targets' increments run beside the f1 select)
  val f1_predicted_nb = Mux(f1_do_redirect,
                            Mux(f1_is_ret, nb40(ras.io.f1_read_addr), f1SelU(f1_targs.map(nb40(_)))),
                            nb40(nextFetch(s1_vpc)))

  val f1_predicted_ghist = if (enableTimingF1GhistOH) s1_ghist.updateOH( // TimingF1GhistOH
    s1_bpd_resp.preds.map(p => p.is_br && p.predicted_pc.valid).asUInt & f1_mask,
    f1Sel(_.taken) && f1_do_redirect,
    f1Sel(_.is_br),
    f1_red_oh,
    ~f1_red_pre,
    f1_do_redirect,
    s1_vpc,
    f1_is_call,
    f1_is_ret) else s1_ghist.update(
    s1_bpd_resp.preds.map(p => p.is_br && p.predicted_pc.valid).asUInt & f1_mask,
    s1_bpd_resp.preds(f1_redirect_idx).taken && f1_do_redirect,
    s1_bpd_resp.preds(f1_redirect_idx).is_br,
    f1_redirect_idx,
    f1_do_redirect,
    s1_vpc,
    f1_is_call,
    f1_is_ret)

  ras.io.spec_write(0).valid     := s1_valid && !f1_clear && f1_is_call
  ras.io.spec_write(0).bits.idx  := WrapInc(s1_ghist.ras_idx, nRasEntries)
  // TimingRasPushOH (timing): bankAlign(pc) + 2i + (npc_plus4 ? 4 : 2) for every slot i from flops (the carry into the
  // bank-address bits is a constant per slot and npc_plus4), one-hot selected by the first redirect: no add behind the
  // f1 redirect priority encoder
  def rasPushAddrs(pc: UInt, p4: Seq[Bool]): Seq[UInt] = {
    val lo  = log2Ceil(bankBytes)
    val nHi = ((2*fetchWidth + 2) >> lo) + 1
    val hi  = (0 until nHi).map(k => (pc >> lo) + k.U)
    def ra(i: Int, plus4: Boolean): UInt = {
      val off = 2*i + (if (plus4) 4 else 2)
      Cat(hi(off >> lo)(vaddrBitsExtended-lo-1, 0), (off & (bankBytes-1)).U(lo.W))
    }
    (0 until fetchWidth).map(i => Mux(p4(i), ra(i, true), ra(i, false)))
  }
  ras.io.spec_write(0).bits.addr := (if (enableTimingRasPushOH) {
    Mux1H(f1_red_oh, rasPushAddrs(s1_vpc, s1_bpd_resp.preds.map(_.npc_plus4))) // f1_red_oh: PriorityEncoderOH(f1_redirects)
  } else {
    bankAlign(s1_vpc) + (f1_redirect_idx << 1) + Mux(s1_bpd_resp.preds(f1_redirect_idx).npc_plus4, 4.U, 2.U)
  })

  // L0FetchCache: an L0 hit is taken only with an ITLB hit (see s1_l0_lookup), so this term never lets an access past a
  // TLB miss. Mappings change with sfence.vma AND with satp writes (Bare <-> Sv39, new root / ASID): the L0 is flushed
  // on both (see the L0 block), and the ITLB hit requirement keeps the fetch fault check in force.
  when (s1_valid && (!s1_tlb_miss || s1_l0_hit_s0)) { // L0RegEntry: s1_l0_hit_s0 (s1_l0_hit without it)
    // Stop fetching on fault
    s0_valid     := s1_l0_hit_s0 || !(s1_tlb_resp.ae.inst || s1_tlb_resp.pf.inst)
    s0_tsrc      := BSRC_1
    if (enableTimingS0F1Last) { s0_f1_take := true.B } else {
      s0_vpc     := f1_predicted_target
      if (enableTimingS0NextBank) { s0_nb := f1_predicted_nb }
    }
    s0_ghist     := f1_predicted_ghist
    s0_is_replay := false.B
  }

  // --------------------------------------------------------
  // **** ICache Response (F2) ****
  // --------------------------------------------------------

  val s2_valid = RegNext(s1_valid && !f1_clear && !s1_l0_hit, false.B) // L0FetchCache: an L0 hit left s1 for F3
  val s2_vpc   = RegNext(s1_vpc)
  val s2_ghist = Reg(new GlobalHistory)
  s2_ghist := s1_ghist
  val s2_ppc  = RegNext(s1_ppc)
  val s2_tsrc = RegNext(s1_tsrc) // tsrc provides the predictor component which provided the prediction TO this instruction
  val s2_fsrc = WireInit(BSRC_1) // fsrc provides the predictor component which provided the prediction FROM this instruction
  val f2_clear = WireInit(false.B)
  val s2_tlb_resp = RegNext(s1_tlb_resp)
  val s2_tlb_miss = RegNext(s1_tlb_miss)
  val s2_is_replay = RegNext(s1_is_replay) && s2_valid
  val s2_xcpt = s2_valid && (s2_tlb_resp.ae.inst || s2_tlb_resp.pf.inst) && !s2_is_replay
  val f3_ready = Wire(Bool())
  // L0RegEntry: F3's readiness for the F2 block's s0 decisions, without the L0 hold (s2 is empty in an L0 packet's
  // first F3 cycle, the only cycle the hold can act, so this equals f3_ready whenever s2 is valid)
  val f3_ready_s0 = Wire(Bool())

  // L3 TMA perf signals: cycle-level stall indicators
  // icacheStall: s2 has valid request, icache hasn't responded, and it's not a TLB miss
  io.cpu.perf.icacheStall := s2_valid && !icache.io.resp.valid && !s2_tlb_miss
  // itlbStall: s2 has valid request and TLB miss is active (guarded by s2_valid to avoid stale register state)
  io.cpu.perf.itlbStall   := s2_valid && s2_tlb_miss

  // L0FetchCache: the L1I access of an L0 hit runs on (its tags / PLRU stay warm) but never requests a refill
  icache.io.s2_kill := s2_xcpt || (if (l0FetchOn) RegNext(s1_l0_hit, false.B) else false.B)

  val f2_bpd_resp = WireInit(bpd.io.resp.f2)
  // L0RegEntry without EarlyPredict's f2 override: TAGE's f2 decision (computed for the L0 check) does not steer f2;
  // the f2 directions are the registered f1 ones, as with the override off
  if (l0RegEntryOn && !bpdTageAtF2) { for (i <- 0 until fetchWidth) { f2_bpd_resp.preds(i).taken := f1r_taken(i) } }
  // SeamlessFetch: a line-crossing access whose next line missed in the I-cache (no cross_ok) keeps only its first
  // bank; its fall-through is the next line's first bank, and the F2 next-PC/ghist check below redirects s0 there
  // if F1 predicted past it.
  val s2_cross_failed = (if (lineCross) isLastBankInBlock(s2_vpc) && !mayNotBeDualBanked(s2_vpc) &&
                                        !icache.io.resp.bits.cross_ok else false.B)
  val s2_cross_mask   = Mux(s2_cross_failed, Fill(fetchWidth/2, 1.U(1.W)), Fill(fetchWidth, 1.U(1.W))) // low half = first bank
  val f2_mask = fetchMask(s2_vpc) & s2_cross_mask
  // TimingS0NextBank: the fall-throughs (and their nextBank) registered from s1 (s2_vpc is s1_vpc registered), so no
  // adder follows the f2 decision (Genus shared one adder between the f1 and f2 fall-throughs behind the s0 select)
  val s2_nb1_r  = if (enableTimingS0NextBank) RegNext(bankAlign(s1_vpc) + bankBytes.U) else 0.U  // nextBank(s2_vpc)
  val s2_ff_r   = if (enableTimingS0NextBank) RegNext(nextFetch(s1_vpc)) else 0.U               // nextFetch(s2_vpc)
  val s2_nb2_r  = if (enableTimingS0NextBank) RegNext(bankAlign(s1_vpc) + (2*bankBytes).U) else 0.U
  val s2_ffnb_r = if (enableTimingS0NextBank) RegNext(nextFetch(s1_vpc) + bankBytes.U) else 0.U
  val f2_fallthrough = if (enableTimingS0NextBank) Mux(s2_cross_failed, s2_nb1_r, s2_ff_r)
                       else Mux(s2_cross_failed, bankAlign(s2_vpc) + bankBytes.U, nextFetch(s2_vpc))
  val f2_redirects = (0 until fetchWidth) map { i =>
    s2_valid && f2_mask(i) && f2_bpd_resp.preds(i).predicted_pc.valid &&
    (f2_bpd_resp.preds(i).is_jal ||
      (f2_bpd_resp.preds(i).is_br && f2_bpd_resp.preds(i).taken))
  }
  val f2_redirect_idx = PriorityEncoder(f2_redirects)
  val f2_targs = f2_bpd_resp.preds.map(_.predicted_pc.bits)
  val f2_do_redirect = f2_redirects.reduce(_||_) && useBPD.B
  // EarlyPredict: a BTB-predicted call / return at f2, as at f1
  val f2_is_call = enableEarlyRAS.B && f2_do_redirect && f2_bpd_resp.preds(f2_redirect_idx).is_call
  val f2_is_ret  = enableEarlyRAS.B && f2_do_redirect && f2_bpd_resp.preds(f2_redirect_idx).is_ret
  ras.io.f2_read_idx := s2_ghist.ras_idx
  val f2_predicted_target = Mux(f2_do_redirect,
                                Mux(f2_is_ret, ras.io.f2_read_addr, f2_targs(f2_redirect_idx)), // EarlyPredict
                                f2_fallthrough) // SeamlessFetch (was nextFetch(s2_vpc))
  val f2_predicted_nb = Mux(f2_do_redirect,                                                       // TimingS0NextBank
                            Mux(f2_is_ret, nb40(ras.io.f2_read_addr), f2_targs.map(nb40(_))(f2_redirect_idx)),
                            Mux(s2_cross_failed, s2_nb2_r, s2_ffnb_r))
  val f2_predicted_ghist = s2_ghist.update(
    f2_bpd_resp.preds.map(p => p.is_br && p.predicted_pc.valid).asUInt & f2_mask,
    f2_bpd_resp.preds(f2_redirect_idx).taken && f2_do_redirect,
    f2_bpd_resp.preds(f2_redirect_idx).is_br,
    f2_redirect_idx,
    f2_do_redirect,
    s2_vpc,
    f2_is_call,
    f2_is_ret)

  ras.io.spec_write(1).valid     := s2_valid && !f2_clear && f2_is_call
  ras.io.spec_write(1).bits.idx  := WrapInc(s2_ghist.ras_idx, nRasEntries)
  ras.io.spec_write(1).bits.addr := bankAlign(s2_vpc) + (f2_redirect_idx << 1) + Mux(
    f2_bpd_resp.preds(f2_redirect_idx).npc_plus4, 4.U, 2.U)

  // EarlyPredict: with ras_idx predicted at f1/f2, a stage whose ras_idx differs is corrected too
  // (GlobalHistory's =/= ignores ras_idx)
  def ghDiff(a: GlobalHistory, b: GlobalHistory): Bool =
    if (enableEarlyRAS) (a =/= b) || (a.ras_idx =/= b.ras_idx) else (a =/= b)

  val f2_correct_f1_ghist = ghDiff(s1_ghist, f2_predicted_ghist) && enableGHistStallRepair.B

  // TimingF2CheckEq (timing): F2's successor check (s1 holds f2's next PC with f2's history) from equalities formed on
  // flops beside the f2 decision, one per candidate first redirect (each slot, or none): s1_vpc against that
  // candidate's target (its f2 target, the f2 RAS read for a return, the fall-through), and s1's history against s2's
  // history as update() leaves it for that candidate (the 128-bit compare is shared per bank-0 shift length). The f2
  // first redirect, one-hot, only selects a candidate's result: no priority encode -> target mux / history update ->
  // 40- / 128-bit compare behind it. Same decision as (s1_vpc === f2_predicted_target) && !f2_correct_f1_ghist.
  val f2_succ_ok = if (enableTimingF2CheckEq && useBPD && nBanks == 2) {
    val gh   = s2_ghist
    val L    = globalHistoryLength
    val nSub = gh.nGHistSubBanks
    val H1   = gh.histories(1)
    val s1o  = s1_ghist.old_history
    // update()'s old_history without ignore_second_bank is H1 << len0 | bits0 (bits0 < 2^len0): the part above the
    // len0 bank-0 bits against s1, per len0
    val upperEq = VecInit((0 to nSub).map(k => (H1 << k)(L-1, k) === s1o(L-1, k)))
    val first_sub = if (nSub == 1) 0.U else s2_vpc(log2Ceil(bankBytes)-1, log2Ceil(bankBytes/nSub))
    val first_nt  = Mux(gh.current_saw_branch_not_taken, UIntToOH(first_sub, nSub), 0.U(nSub.W))
    val f2_brs    = VecInit(f2_bpd_resp.preds.map(p => p.is_br && p.predicted_pc.valid)).asUInt & f2_mask
    // !ghDiff(s1_ghist, s2_ghist.update(f2_brs, taken, is_br, i, cfi, s2_vpc, call, ret)) for candidate slot i (cfi)
    def ghEq(cfi: Boolean, i: Int): Bool = {
      val p   = f2_bpd_resp.preds(i)
      val oh  = (BigInt(1) << i).U(fetchWidth.W)
      val brT = p.is_br && p.taken
      val nt  = if (cfi) f2_brs & MaskLower(oh) & ~Mux(brT, oh, 0.U(fetchWidth.W)) else f2_brs
      val tk  = if (cfi) Mux(brT, oh, 0.U(fetchWidth.W)) else 0.U(fetchWidth.W)
      val (len0, bits0) = gh.bankHist(nt(bankWidth-1, 0), tk(bankWidth-1, 0), first_nt)
      val (len1, bits1) = gh.bankHist(nt(fetchWidth-1, bankWidth), tk(fetchWidth-1, bankWidth), 0.U(nSub.W))
      val ignore2 = (if (cfi && i < bankWidth) p.taken else false.B) || mayNotBeDualBanked(s2_vpc)
      val oldEq = Mux(ignore2, upperEq(0), Mux1H((0 to nSub).map(k => (len0 === k.U) ->
                    (upperEq(k) && (if (k == 0) true.B else bits0(k-1, 0) === s1o(k-1, 0))))))
      val eq = oldEq && Mux(ignore2, len0, len1) === s1_ghist.new_hist_len &&
                        Mux(ignore2, bits0, bits1) === s1_ghist.new_hist_bits
      val call = enableEarlyRAS.B && p.is_call
      val ret  = enableEarlyRAS.B && p.is_ret
      val ras_idx = if (cfi) Mux(call, WrapInc(gh.ras_idx, nRasEntries), Mux(ret, WrapDec(gh.ras_idx, nRasEntries), gh.ras_idx))
                    else gh.ras_idx
      if (enableEarlyRAS) eq && ras_idx === s1_ghist.ras_idx else eq
    }
    val ret_eq = ras.io.f2_read_addr === s1_vpc
    val ok_slot = (0 until fetchWidth).map { i =>
      Mux(enableEarlyRAS.B && f2_bpd_resp.preds(i).is_ret, ret_eq, f2_targs(i) === s1_vpc) &&
        (if (enableGHistStallRepair) ghEq(true, i) else true.B)
    }
    val ok_none = f2_fallthrough === s1_vpc && (if (enableGHistStallRepair) ghEq(false, 0) else true.B)
    val f2_red_vec = VecInit(f2_redirects).asUInt
    val f2_red_oh  = f2_red_vec & ~((MaskUpper(f2_red_vec) << 1)(fetchWidth-1, 0))
    Mux(f2_do_redirect, Mux1H(f2_red_oh, ok_slot), ok_none)
  } else {
    (s1_vpc === f2_predicted_target) && !f2_correct_f1_ghist
  }

  when ((s2_valid && !icache.io.resp.valid) ||
        (s2_valid && icache.io.resp.valid && !f3_ready_s0)) { // L0RegEntry: f3_ready_s0
    s0_valid := (!s2_tlb_resp.ae.inst && !s2_tlb_resp.pf.inst) || s2_is_replay || s2_tlb_miss
    s0_vpc   := s2_vpc
    if (enableTimingS0NextBank) { s0_nb := s2_nb1_r }
    s0_f1_take := false.B // TimingS0F1Last
    s0_is_replay := s2_valid && icache.io.resp.valid
    // When this is not a replay (it queried the BPDs, we should use f3 resp in the replaying s1)
    s0_s1_use_f3_bpd_resp := !s2_is_replay
    s0_ghist := s2_ghist
    s0_tsrc  := s2_tsrc
    f1_clear := true.B
  } .elsewhen (s2_valid && f3_ready_s0) {
    // TimingGHistNoFixup (timing): with stall repair and the early RAS (ghDiff compares ras_idx), a successor that matches
    // here holds f2_predicted_ghist in every compared field, and current_saw_branch_not_taken is false in both (it is set
    // only by a core redirect, whose first packet is the oldest in the frontend: nothing older is in F2 / F3 with it).
    // The copy changes nothing, so it is dropped (likewise F3's two copies and the L0 enqueue's).
    if (!enableTimingGHistNoFixup) {
      when (s1_valid && s1_vpc === f2_predicted_target && !f2_correct_f1_ghist) {
        // We trust our prediction of what the global history for the next branch should be
        s2_ghist := f2_predicted_ghist
      }
    }
    when ((s1_valid && !f2_succ_ok) || !s1_valid) { // TimingF2CheckEq: f2_succ_ok
      f1_clear := true.B

      s0_valid     := !((s2_tlb_resp.ae.inst || s2_tlb_resp.pf.inst) && !s2_is_replay)
      s0_vpc       := f2_predicted_target
      if (enableTimingS0NextBank) { s0_nb := f2_predicted_nb }
      s0_f1_take   := false.B // TimingS0F1Last
      s0_is_replay := false.B
      s0_ghist     := f2_predicted_ghist
      s2_fsrc      := BSRC_2
      s0_tsrc      := BSRC_2
    }
  }
  s0_replay_bpd_resp := f2_bpd_resp
  s0_replay_resp := s2_tlb_resp
  s0_replay_ppc  := s2_ppc

  // --------------------------------------------------------
  // **** F3 ****
  // --------------------------------------------------------
  val f3_clear = WireInit(false.B)
  // F3RedirectReg (timing): an F3 redirect decided last cycle steers s0 this cycle (set after the F3 redirect block);
  // l0_fix_now: the L0 block's late JALR fix this cycle (it overrides such a redirect)
  val f3RedirectReg = enableF3RedirectReg
  // TimingF3CheckLate (timing): f3r_pot is the registered "the F3 packet left, its successor is to be checked"; f3r_valid
  // (the redirect and its kill of F3 / s2 / s1) is f3r_pot gated by the successor compare, run this cycle on flops.
  // Without the flag f3r_valid is the register itself, set from F3's compare as before.
  val f3r_pot       = RegInit(false.B)
  val f3r_valid     = if (enableTimingF3CheckLate) WireInit(false.B) else f3r_pot
  val l0_fix_now    = WireInit(false.B)
  val f3 = withReset(reset.asBool || f3_clear) {
    Module(new Queue(new FrontendResp, 1, pipe=true, flow=false)) }

  // Queue up the bpd resp as well, incase f4 backpressures f3
  // This is "flow" because the response (enq) arrives in f3, not f2
  val f3_bpd_resp = withReset(reset.asBool || f3_clear) {
    Module(new Queue(new BranchPredictionBundle, 1, pipe=true, flow=true)) }




  val f4_ready = Wire(Bool())
  val f4_enq_ready = Wire(Bool()) // L0RegEntry: F4's enqueue readiness without the L0 hold (F4 is built below)
  f3_ready := f3.io.enq.ready
  f3.io.enq.valid   := (s2_valid && !f2_clear &&
    (icache.io.resp.valid || ((s2_tlb_resp.ae.inst || s2_tlb_resp.pf.inst) && !s2_tlb_miss))
  )
  f3.io.enq.bits.pc := s2_vpc
  f3.io.enq.bits.data  := Mux(s2_xcpt, 0.U, icache.io.resp.bits.data)
  f3.io.enq.bits.ghist := s2_ghist
  f3.io.enq.bits.mask := fetchMask(s2_vpc) & s2_cross_mask // SeamlessFetch: a failed crossing enqueues its first bank only
  f3.io.enq.bits.xcpt := s2_tlb_resp
  f3.io.enq.bits.fsrc := s2_fsrc
  f3.io.enq.bits.tsrc := s2_tsrc
  f3.io.enq.bits.l0   := false.B // L0FetchCache: the L1 path (the L0 path, from s1, is below the F3 block)

  // RAS takes a cycle to read
  val ras_read_idx = RegInit(0.U(log2Ceil(nRasEntries).W))
  ras.io.read_idx := ras_read_idx
  when (f3.io.enq.fire) {
    ras_read_idx := f3.io.enq.bits.ghist.ras_idx
    // TimingRasReadF3: the RAS reads this register in F3 instead (ras.scala)
    if (!enableRasReadF3) { ras.io.read_idx := f3.io.enq.bits.ghist.ras_idx }
  }


  // The BPD resp comes in f3
  f3_bpd_resp.io.enq.valid := f3.io.deq.valid && RegNext(f3.io.enq.ready)
  f3_bpd_resp.io.enq.bits  := bpd.io.resp.f3
  // L0FetchCache: an L0-path packet is in F3 while its lookup is at f2, so its first F3 cycle takes the f2 response
  // (TAGE's f2 decision is its f3 one; BTB / BIM f3 are their f2 registered; meta follows a cycle later). The
  // predictor's f3_fire for it comes in its s3 cycle, the cycle after.
  val f3_first = f3.io.deq.valid && RegNext(f3.io.enq.ready) // the F3 packet's first cycle (its BPD response arrives)
  if (l0FetchOn) {
    val f2view = WireInit(bpd.io.resp.f2)
    f2view.meta := VecInit(Seq.fill(nBanks)(0.U(bpdMaxMetaLength.W)))
    // L0RegEntry: the registered f1 directions instead of TAGE's combinational f2 decision (targets and types are f2's,
    // registered f1 copies), so every field F3 reads for an L0 packet is a flop output; TAGE checks it (l0_mis)
    if (l0RegEntryOn) { for (i <- 0 until fetchWidth) { f2view.preds(i).taken := f1r_taken(i) } }
    when (f3.io.deq.bits.l0) { f3_bpd_resp.io.enq.bits := f2view }
    // F3RedirectReg: not for a packet killed in its first F3 cycle by the registered redirect (the speculative local
    // histories would keep its branch; an L0 packet's fire comes the cycle after, behind !f3_clear)
    bpd.io.f3_fire := (f3_bpd_resp.io.enq.fire && !f3.io.deq.bits.l0 && !f3r_valid) ||
                      RegNext(f3_bpd_resp.io.enq.fire && f3.io.deq.bits.l0 && !f3_clear, false.B)
  } else {
    when (f3_bpd_resp.io.enq.fire && !f3r_valid) {
      bpd.io.f3_fire := true.B
    }
  }

  f3.io.deq.ready := f4_ready
  // TimingL0MisFanout (timing): the response queue dequeues on F4's readiness without the L0 hold (l0_mis). A held L0
  // packet's first-cycle response (f2view) then flows out instead of being stored; it is never read again: from the
  // next cycle F3 takes the full f3 response (refresh, then l0_hold), and the queue is empty when the next packet's
  // first cycle arrives in both cases. Its ~1k-bit write enable and its enqueue fire (bpd f3_fire) lose the TAGE term.
  f3_bpd_resp.io.deq.ready := (if (enableTimingL0MisFanout) f4_enq_ready else f4_ready)

  // The BPD response F3 uses. L0FetchCache: an L0-path packet still in F3 the cycle after its first (it did not leave)
  // takes the full f3 response then (and keeps it while it waits), so it continues exactly as an L1-path packet.
  val f3_bpd = WireInit(f3_bpd_resp.io.deq.bits)


  val f3_imemresp     = f3.io.deq.bits
  val f3_data         = f3_imemresp.data
  val f3_aligned_pc   = bankAlign(f3_imemresp.pc)
  // SeamlessFetch: a packet is single-bank if it starts in the last bank of a page, or if it is a line-crossing access
  // whose second bank was masked off in F2 (the next line missed). This replaces "last bank in block" for the SFB
  // shadow window, the bank mask (a failed crossing's garbage bank must not set prev_half) and the fall-through.
  val f3_single_bank  = mayNotBeDualBanked(f3_aligned_pc) ||
    (isLastBankInBlock(f3_aligned_pc) && !f3_imemresp.mask(fetchWidth-1, bankWidth).orR)
  val f3_bank_mask    = Mux(f3_single_bank, 1.U(2.W), bankMask(f3_imemresp.pc))
  val f3_is_rvc       = Wire(Vec(fetchWidth, Bool()))
  val f3_redirects    = Wire(Vec(fetchWidth, Bool()))
  val f3_targs        = Wire(Vec(fetchWidth, UInt(vaddrBitsExtended.W)))
  val f3_cfi_types    = Wire(Vec(fetchWidth, UInt(CFI_SZ.W)))
  val f3_shadowed_mask = Wire(Vec(fetchWidth, Bool()))
  val f3_fetch_bundle = Wire(new FetchBundle)
  val f3_mask         = Wire(Vec(fetchWidth, Bool()))
  val f3_br_mask      = Wire(Vec(fetchWidth, Bool()))
  val f3_call_mask    = Wire(Vec(fetchWidth, Bool()))
  val f3_ret_mask     = Wire(Vec(fetchWidth, Bool()))
  val f3_npc_plus4_mask = Wire(Vec(fetchWidth, Bool()))
  val f3_btb_mispredicts = Wire(Vec(fetchWidth, Bool()))
  f3_fetch_bundle.mask := f3_mask.asUInt
  f3_fetch_bundle.br_mask := f3_br_mask.asUInt
  f3_fetch_bundle.pc := f3_imemresp.pc
  f3_fetch_bundle.ftq_idx := 0.U // This gets assigned later
  f3_fetch_bundle.xcpt_pf_if := f3_imemresp.xcpt.pf.inst
  f3_fetch_bundle.xcpt_ae_if := f3_imemresp.xcpt.ae.inst
  f3_fetch_bundle.fsrc := f3_imemresp.fsrc
  f3_fetch_bundle.tsrc := f3_imemresp.tsrc
  f3_fetch_bundle.shadowed_mask := f3_shadowed_mask

  // Tracks trailing 16b of previous fetch packet
  val f3_prev_half    = Reg(UInt(16.W))
  // Tracks if last fetchpacket contained a half-inst
  val f3_prev_is_half = RegInit(false.B)

  require(fetchWidth >= 4) // Logic gets kind of annoying with fetchWidth = 2
  def isRVC(inst: UInt) = (inst(1,0) =/= 3.U)
  var redirect_found = false.B
  var bank_prev_is_half = f3_prev_is_half
  var bank_prev_half    = f3_prev_half
  var last_inst = 0.U(16.W)
  // TimingF3MaskFast (timing): f3_mask (each slot: an instruction start inside the packet's mask, before the first
  // taken / unconditional CFI) without the serial slot-by-slot predecode -> redirect chain. A second boundary chain
  // (nr) is built without the redirect term: only the RVC lengths, from flops. A start's CFI (its decoder, for bank 1's
  // first slot the one the nr chain selects) is taken as in f3_redirects, and the first one masks every later slot
  // through a prefix OR. Up to the first such CFI the nr chain equals the stock one; after it both mask: same f3_mask.
  val f3_static_nr = Wire(Vec(fetchWidth, Bool()))
  val f3_cfi_nr    = Wire(Vec(fetchWidth, Bool()))
  f3_static_nr := DontCare
  f3_cfi_nr    := DontCare
  var nr_prev_is_half = f3_prev_is_half
  for (b <- 0 until nBanks) {
    val bank_data  = f3_data((b+1)*bankWidth*16-1, b*bankWidth*16)
    val bank_mask  = Wire(Vec(bankWidth, Bool()))
    val bank_insts = Wire(Vec(bankWidth, UInt(32.W)))
    val nr_mask    = Wire(Vec(bankWidth, Bool()))      // TimingF3MaskFast
    val nr_insts   = Wire(Vec(bankWidth, UInt(32.W)))
    nr_mask  := DontCare
    nr_insts := DontCare

    for (w <- 0 until bankWidth) {
      val i = (b * bankWidth) + w

      val valid = Wire(Bool())
      val bpu = Module(new BreakpointUnit(nBreakpoints))
      bpu.io.status   := io.cpu.status
      bpu.io.bp       := io.cpu.bp
      bpu.io.ea       := DontCare
      bpu.io.mcontext := io.cpu.mcontext
      bpu.io.scontext := io.cpu.scontext

      val brsigs = Wire(new BranchDecodeSignals)
      if (w == 0) {
        val inst0 = Cat(bank_data(15,0), f3_prev_half)
        val inst1 = bank_data(31,0)
        val exp_inst0 = ExpandRVC(inst0)
        val exp_inst1 = ExpandRVC(inst1)
        val pc0 = (f3_aligned_pc + (i << log2Ceil(coreInstBytes)).U - 2.U)
        val pc1 = (f3_aligned_pc + (i << log2Ceil(coreInstBytes)).U)

        val bpd_decoder0 = Module(new BranchDecode)
        bpd_decoder0.io.inst := exp_inst0
        bpd_decoder0.io.pc   := pc0
        val bpd_decoder1 = Module(new BranchDecode)
        bpd_decoder1.io.inst := exp_inst1
        bpd_decoder1.io.pc   := pc1

        when (bank_prev_is_half) {
          bank_insts(w)                := inst0
          f3_fetch_bundle.insts(i)     := inst0
          f3_fetch_bundle.exp_insts(i) := exp_inst0
          bpu.io.pc                    := pc0
          brsigs                       := bpd_decoder0.io.out
          f3_fetch_bundle.edge_inst(b) := true.B
          if (b > 0) {
            val inst0b     = Cat(bank_data(15,0), last_inst)
            val exp_inst0b = ExpandRVC(inst0b)
            val bpd_decoder0b = Module(new BranchDecode)
            bpd_decoder0b.io.inst := exp_inst0b
            bpd_decoder0b.io.pc   := pc0

            when (f3_bank_mask(b-1)) {
              bank_insts(w)                := inst0b
              f3_fetch_bundle.insts(i)     := inst0b
              f3_fetch_bundle.exp_insts(i) := exp_inst0b
              brsigs                       := bpd_decoder0b.io.out
            }
          }
        } .otherwise {
          bank_insts(w)                := inst1
          f3_fetch_bundle.insts(i)     := inst1
          f3_fetch_bundle.exp_insts(i) := exp_inst1
          bpu.io.pc                    := pc1
          brsigs                       := bpd_decoder1.io.out
          f3_fetch_bundle.edge_inst(b) := false.B
        }
        valid := true.B
        if (enableTimingF3MaskFast) {
          // the slot's instruction as the nr chain's half state selects it (bank 1: its own decoder for the
          // half-crossing form, the stock one sits behind bank_prev_is_half)
          val nr_sigs = Wire(new BranchDecodeSignals)
          if (b > 0) {
            val nr_inst0b = Cat(bank_data(15,0), last_inst)
            val nr_dec0b  = Module(new BranchDecode)
            nr_dec0b.io.inst := ExpandRVC(nr_inst0b)
            nr_dec0b.io.pc   := pc0
            nr_insts(w) := Mux(nr_prev_is_half, Mux(f3_bank_mask(b-1), nr_inst0b, inst0), inst1)
            nr_sigs     := Mux(nr_prev_is_half, Mux(f3_bank_mask(b-1), nr_dec0b.io.out, bpd_decoder0.io.out),
                               bpd_decoder1.io.out)
          } else {
            nr_insts(w) := Mux(nr_prev_is_half, inst0, inst1)
            nr_sigs     := Mux(nr_prev_is_half, bpd_decoder0.io.out, bpd_decoder1.io.out)
          }
          nr_mask(w) := f3.io.deq.valid && f3_imemresp.mask(i)
          f3_static_nr(i) := nr_mask(w)
          f3_cfi_nr(i) := nr_mask(w) && (nr_sigs.cfi_type === CFI_JAL || nr_sigs.cfi_type === CFI_JALR ||
            (nr_sigs.cfi_type === CFI_BR && f3_bpd.preds(i).taken && useBPD.B))
        }
      } else {
        val inst = Wire(UInt(32.W))
        val exp_inst = ExpandRVC(inst)
        val pc = f3_aligned_pc + (i << log2Ceil(coreInstBytes)).U
        val bpd_decoder = Module(new BranchDecode)
        bpd_decoder.io.inst := exp_inst
        bpd_decoder.io.pc   := pc

        bank_insts(w)                := inst
        f3_fetch_bundle.insts(i)     := inst
        f3_fetch_bundle.exp_insts(i) := exp_inst
        bpu.io.pc                    := pc
        brsigs                       := bpd_decoder.io.out
        if (w == 1) {
          // Need special case since 0th instruction may carry over the wrap around
          inst  := bank_data(47,16)
          valid := bank_prev_is_half || !(bank_mask(0) && !isRVC(bank_insts(0)))
        } else if (w == bankWidth - 1) {
          inst  := Cat(0.U(16.W), bank_data(bankWidth*16-1,(bankWidth-1)*16))
          valid := !((bank_mask(w-1) && !isRVC(bank_insts(w-1))) ||
            !isRVC(inst))
        } else {
          inst  := bank_data(w*16+32-1,w*16)
          valid := !(bank_mask(w-1) && !isRVC(bank_insts(w-1)))
        }
        if (enableTimingF3MaskFast) {
          // the same validity on the nr chain (no redirect term)
          val nr_valid = if (w == 1) nr_prev_is_half || !(nr_mask(0) && !isRVC(nr_insts(0)))
                         else if (w == bankWidth - 1) !((nr_mask(w-1) && !isRVC(nr_insts(w-1))) || !isRVC(inst))
                         else !(nr_mask(w-1) && !isRVC(nr_insts(w-1)))
          nr_insts(w) := inst
          nr_mask(w)  := f3.io.deq.valid && f3_imemresp.mask(i) && nr_valid
          f3_static_nr(i) := nr_mask(w)
          f3_cfi_nr(i) := nr_mask(w) && (bpd_decoder.io.out.cfi_type === CFI_JAL ||
            bpd_decoder.io.out.cfi_type === CFI_JALR ||
            (bpd_decoder.io.out.cfi_type === CFI_BR && f3_bpd.preds(i).taken && useBPD.B))
        }
      }

      f3_is_rvc(i) := isRVC(bank_insts(w))


      bank_mask(w) := f3.io.deq.valid && f3_imemresp.mask(i) && valid && !redirect_found
      f3_mask  (i) := f3.io.deq.valid && f3_imemresp.mask(i) && valid && !redirect_found
      f3_targs (i) := Mux(brsigs.cfi_type === CFI_JALR,
        f3_bpd.preds(i).predicted_pc.bits,
        brsigs.target)

      // Flush BTB entries for JALs if we mispredict the target
      f3_btb_mispredicts(i) := (brsigs.cfi_type === CFI_JAL && valid &&
        f3_bpd.preds(i).predicted_pc.valid &&
        (f3_bpd.preds(i).predicted_pc.bits =/= brsigs.target)
      )


      f3_npc_plus4_mask(i) := (if (w == 0) {
        !f3_is_rvc(i) && !bank_prev_is_half
      } else {
        !f3_is_rvc(i)
      })
      val offset_from_aligned_pc = (
        (i << 1).U((log2Ceil(icBlockBytes)+1).W) +
        brsigs.sfb_offset.bits -
        Mux(bank_prev_is_half && (w == 0).B, 2.U, 0.U)
      )
      val lower_mask = Wire(UInt((2*fetchWidth).W))
      val upper_mask = Wire(UInt((2*fetchWidth).W))
      lower_mask := UIntToOH(i.U)
      upper_mask := UIntToOH(offset_from_aligned_pc(log2Ceil(fetchBytes)+1,1)) << Mux(f3_single_bank, bankWidth.U, 0.U)

      f3_fetch_bundle.sfbs(i) := (
        f3_mask(i) &&
        brsigs.sfb_offset.valid &&
        // SelectiveSFB: keep the <= 32 B shadow window the design was argued on (32 B fetch would allow 64 B)
        (brsigs.sfb_offset.bits <= sfbMaxOffsetBytes.U) &&
        (offset_from_aligned_pc <= Mux(f3_single_bank, (fetchBytes+bankBytes).U,(2*fetchBytes).U))
      )
      f3_fetch_bundle.sfb_masks(i)       := ~MaskLower(lower_mask) & ~MaskUpper(upper_mask)
      f3_fetch_bundle.shadowable_mask(i) := (!(f3_fetch_bundle.xcpt_pf_if || f3_fetch_bundle.xcpt_ae_if || bpu.io.debug_if || bpu.io.xcpt_if) &&
                                             f3_bank_mask(b) &&
                                             (brsigs.shadowable || !f3_mask(i)))
      f3_fetch_bundle.sfb_dests(i)       := offset_from_aligned_pc

      // Redirect if
      //  1) its a JAL/JALR (unconditional)
      //  2) the BPD believes this is a branch and says we should take it
      f3_redirects(i)    := f3_mask(i) && (
        brsigs.cfi_type === CFI_JAL || brsigs.cfi_type === CFI_JALR ||
        (brsigs.cfi_type === CFI_BR && f3_bpd.preds(i).taken && useBPD.B)
      )

      f3_br_mask(i)   := f3_mask(i) && brsigs.cfi_type === CFI_BR
      f3_cfi_types(i) := brsigs.cfi_type
      f3_call_mask(i) := brsigs.is_call
      f3_ret_mask(i)  := brsigs.is_ret

      f3_fetch_bundle.bp_debug_if_oh(i) := bpu.io.debug_if
      f3_fetch_bundle.bp_xcpt_if_oh (i) := bpu.io.xcpt_if

      redirect_found = redirect_found || f3_redirects(i)
    }
    last_inst = bank_insts(bankWidth-1)(15,0)
    if (enableTimingF3MaskFast) {
      nr_prev_is_half = Mux(f3_bank_mask(b),
        (!(nr_mask(bankWidth-2) && !isRVC(nr_insts(bankWidth-2))) && !isRVC(last_inst)),
        nr_prev_is_half)
    }
    bank_prev_is_half = Mux(f3_bank_mask(b),
      (!(bank_mask(bankWidth-2) && !isRVC(bank_insts(bankWidth-2))) && !isRVC(last_inst)),
      bank_prev_is_half)
    bank_prev_half    = Mux(f3_bank_mask(b),
      last_inst(15,0),
      bank_prev_half)
  }

  // TimingF3MaskFast: the slot mask from the nr chain and the first CFI's prefix (the last connection wins)
  if (enableTimingF3MaskFast) {
    val cfi_before = (MaskUpper(f3_cfi_nr.asUInt) << 1)(fetchWidth-1, 0)
    for (i <- 0 until fetchWidth) { f3_mask(i) := f3_static_nr(i) && !cfi_before(i) }
  }

  f3_fetch_bundle.cfi_type      := f3_cfi_types(f3_fetch_bundle.cfi_idx.bits)
  f3_fetch_bundle.cfi_is_call   := f3_call_mask(f3_fetch_bundle.cfi_idx.bits)
  f3_fetch_bundle.cfi_is_ret    := f3_ret_mask (f3_fetch_bundle.cfi_idx.bits)
  f3_fetch_bundle.cfi_npc_plus4 := f3_npc_plus4_mask(f3_fetch_bundle.cfi_idx.bits)

  f3_fetch_bundle.ghist    := f3.io.deq.bits.ghist
  f3_fetch_bundle.lhist    := f3_bpd.lhist
  f3_fetch_bundle.bpd_meta := f3_bpd.meta
  // L0FetchCache: an L0-path packet in its first F3 cycle has no predictor meta yet
  f3_fetch_bundle.l0_late  := (if (l0FetchOn) f3.io.deq.bits.l0 && f3_first else false.B)

  f3_fetch_bundle.end_half.valid := bank_prev_is_half
  f3_fetch_bundle.end_half.bits  := bank_prev_half

  // F4DecodeBypass: ranks registered into F4 with the packet (a short chain riding f3_mask's own serial chain), so the
  // fetch buffer selects bypass lanes from flops
  f3_fetch_bundle.fbp_rank.foreach { r =>
    var rk = 1.U(coreWidth.W)
    for (i <- 0 until fetchWidth) {
      r(i) := Mux(f3_mask(i), rk, 0.U)
      rk    = Mux(f3_mask(i), (rk << 1)(coreWidth-1, 0), rk)
    }
  }

  when (f3.io.deq.fire) {
    f3_prev_is_half := bank_prev_is_half
    f3_prev_half    := bank_prev_half
    assert(f3_bpd.pc === f3_fetch_bundle.pc)
  }

  when (f3_clear) {
    f3_prev_is_half := false.B
  }

  f3_fetch_bundle.cfi_idx.valid := f3_redirects.reduce(_||_)
  f3_fetch_bundle.cfi_idx.bits  := PriorityEncoder(f3_redirects)

  // L0RegEntry: TAGE's f2 decision (TAGE + SC, every slot) against the registered f1 directions an L0 packet's first F3
  // cycle used, on its conditional branches up to its first taken CFI (f3_br_mask). A mismatch holds the packet in F3
  // for the full f3 response (the L0 block's refresh), so every packet leaves F3 with TAGE's directions. It ends in
  // registers only: the F3 / F4 queue controls, the RAS push, F3's prev-half state and the BTB-correction queue.
  if (l0RegEntryOn) {
    if (enableTimingL0MisFanout) {
      // TimingL0MisFanout (timing): the same check, formed in the predictor per bank before its f2 bank swap. The
      // packet terms (an L0 packet's first F3 cycle: flops) gate the branch mask (F3 predecode), so only !f3_clear
      // follows the compare.
      bpd.io.l0_chk_taken.get := f1r_taken.asUInt
      bpd.io.l0_chk_mask.get  := Mux(f3.io.deq.valid && f3.io.deq.bits.l0 && f3_first, f3_br_mask.asUInt, 0.U)
      l0_mis := bpd.io.l0_chk_mis.get && !f3_clear
    } else {
      l0_mis := f3.io.deq.valid && f3.io.deq.bits.l0 && f3_first && !f3_clear &&
        ((VecInit(bpd.io.resp.f2.preds.map(_.taken)).asUInt ^ f1r_taken.asUInt) & f3_br_mask.asUInt).orR
    }
  }

  f3_fetch_bundle.ras_top := ras.io.read_addr
  f3_fetch_bundle.ras_ckpt := ras.io.read_ckpt // Tage8RasCkpt
  // Redirect earlier stages only if the later stage
  // can consume this packet

  val f3_predicted_target = Mux(f3_redirects.reduce(_||_),
    Mux(f3_fetch_bundle.cfi_is_ret && useBPD.B && useRAS.B,
      ras.io.read_addr,
      f3_targs(PriorityEncoder(f3_redirects))
    ),
    bankAlign(f3_fetch_bundle.pc) + Mux(f3_single_bank, bankBytes.U, fetchBytes.U) // SeamlessFetch (was nextFetch)
  )

  f3_fetch_bundle.next_pc       := f3_predicted_target
  val f3_predicted_ghist = f3_fetch_bundle.ghist.update(
    f3_fetch_bundle.br_mask,
    f3_fetch_bundle.cfi_idx.valid,
    f3_fetch_bundle.br_mask(f3_fetch_bundle.cfi_idx.bits),
    f3_fetch_bundle.cfi_idx.bits,
    f3_fetch_bundle.cfi_idx.valid,
    f3_fetch_bundle.pc,
    f3_fetch_bundle.cfi_is_call,
    f3_fetch_bundle.cfi_is_ret
  )


  ras.io.write_valid := false.B
  ras.io.write_addr  := (if (enableTimingRasPushOH) { // TimingRasPushOH: as the f1 push, from the F3 packet's flops
    Mux1H(firstOH(f3_redirects.asUInt), rasPushAddrs(f3_aligned_pc, f3_npc_plus4_mask))
  } else {
    f3_aligned_pc + (f3_fetch_bundle.cfi_idx.bits << 1) + Mux(f3_fetch_bundle.cfi_npc_plus4, 4.U, 2.U)
  })
  ras.io.write_idx   := WrapInc(f3_fetch_bundle.ghist.ras_idx, nRasEntries)


  val f3_correct_f1_ghist = ghDiff(s1_ghist, f3_predicted_ghist) && enableGHistStallRepair.B // EarlyPredict: ghDiff
  val f3_correct_f2_ghist = ghDiff(s2_ghist, f3_predicted_ghist) && enableGHistStallRepair.B

  // TimingRasPushNoHold (timing): the call push follows F4's readiness without the L0 hold, as f3_redirect_ok below.
  // TAGE's check of an L0 packet's first F3 cycle (l0_mis) reached every RAS / early-RAS entry through this push. A
  // held packet pushes again from its f3 prediction next cycle (the same entry and address if its call is still its
  // first CFI); a push that its f3 prediction drops sits above the top and is overwritten by the next push.
  val f3_push_ready = if (enableTimingRasPushNoHold && l0RegEntryOn) f4_enq_ready else f4_ready
  when (f3.io.deq.valid && f3_push_ready) {
    when (f3_fetch_bundle.cfi_is_call && f3_fetch_bundle.cfi_idx.valid) {
      ras.io.write_valid := true.B
    }
  }
  when (f3.io.deq.valid && f4_ready) {
    when (f3_redirects.reduce(_||_)) {
      f3_prev_is_half := false.B
    }
  }
  // L0RegEntry: the F3 redirect into s0 does not wait for TAGE's check of an L0 packet's first cycle. A held packet
  // (l0_mis) redirects again next cycle on its f3 prediction, which overrides this one; s2 is empty then.
  val f3_redirect_ok = if (l0RegEntryOn) f3.io.deq.valid && f4_enq_ready else f3.io.deq.valid && f4_ready
  val f3_redirect_now = WireInit(false.B) // F3RedirectReg: this cycle's F3 redirect decision (registered below)
  // TimingF3CheckLate: nothing of this runs in F3; the check and the BSRC_3 mark move to the cycle after (below)
  if (!enableTimingF3CheckLate) {
  when (f3_redirect_ok) {
    when (s2_valid && s2_vpc === f3_predicted_target && !f3_correct_f2_ghist) {
      if (!enableTimingGHistNoFixup) { f3.io.enq.bits.ghist := f3_predicted_ghist } // TimingGHistNoFixup (F2 block)
    } .elsewhen (!s2_valid && s1_valid && s1_vpc === f3_predicted_target && !f3_correct_f1_ghist) {
      if (!enableTimingGHistNoFixup) { s2_ghist := f3_predicted_ghist }             // TimingGHistNoFixup (F2 block)
    } .elsewhen (( s2_valid &&  (s2_vpc =/= f3_predicted_target || f3_correct_f2_ghist)) ||
          (!s2_valid &&  s1_valid && (s1_vpc =/= f3_predicted_target || f3_correct_f1_ghist)) ||
          (!s2_valid && !s1_valid)) {
      if (f3RedirectReg) {
        f3_redirect_now := true.B
      } else {
        f2_clear := true.B
        f1_clear := true.B

        s0_valid     := !(f3_fetch_bundle.xcpt_pf_if || f3_fetch_bundle.xcpt_ae_if)
        s0_vpc       := f3_predicted_target
        if (enableTimingS0NextBank) { s0_nb := nb40(f3_predicted_target) }
        s0_f1_take   := false.B // TimingS0F1Last
        s0_is_replay := false.B
        s0_ghist     := f3_predicted_ghist
        s0_tsrc      := BSRC_3
      }

      f3_fetch_bundle.fsrc := BSRC_3
    }
  }
  }

  // F3RedirectReg (timing): the decision is registered when the redirecting packet leaves F3 (an L0 packet held by
  // l0_mis decides again next cycle) and steers s0 the cycle after. The packet that moved into F3 behind it, s2 and s1
  // die, as with the L0 block's late JALR fix, which (like a core redirect / sfence) overrides it. The F3 predecode,
  // first-taken, global-history update and compare chain no longer reaches the s0 next-PC select.
  if (f3RedirectReg) {
    val f3r_s0_valid = RegNext(!(f3_fetch_bundle.xcpt_pf_if || f3_fetch_bundle.xcpt_ae_if))
    val f3r_target   = RegNext(f3_predicted_target)
    val f3r_ghist    = RegNext(f3_predicted_ghist)
    if (enableTimingF3CheckLate) {
      // TimingF3CheckLate: the packet's leaving and the successor operands F3 compared (s2 / s1 valid, vpc, history) are
      // registered with its predicted target and history, and the same compare runs now on flops. The redirect, its
      // kills and every other f3r_valid consumer act in the same cycle as before; only the compare is behind the
      // register. (TimingGHistNoFixup's argument makes the two "successor matches" branches no-ops.)
      f3r_pot := f3_redirect_ok && f3.io.deq.fire && !f3_clear
      val r_s2_valid = RegNext(s2_valid)
      val r_s2_vpc   = RegNext(s2_vpc)
      val r_s2_ghist = RegNext(s2_ghist)
      val r_s1_valid = RegNext(s1_valid)
      val r_s1_vpc   = RegNext(s1_vpc)
      val r_s1_ghist = RegNext(s1_ghist)
      val r_fix_f2   = ghDiff(r_s2_ghist, f3r_ghist) && enableGHistStallRepair.B
      val r_fix_f1   = ghDiff(r_s1_ghist, f3r_ghist) && enableGHistStallRepair.B
      f3r_valid := f3r_pot && (
        ( r_s2_valid && (r_s2_vpc =/= f3r_target || r_fix_f2)) ||
        (!r_s2_valid &&  r_s1_valid && (r_s1_vpc =/= f3r_target || r_fix_f1)) ||
        (!r_s2_valid && !r_s1_valid))
    } else {
      f3r_pot := f3_redirect_now && f3.io.deq.fire && !f3_clear
    }
    when (f3r_valid) {
      s0_valid     := f3r_s0_valid
      s0_vpc       := f3r_target
      if (enableTimingS0NextBank) { s0_nb := nb40(f3r_target) }
      s0_f1_take   := false.B // TimingS0F1Last
      s0_is_replay := false.B
      s0_ghist     := f3r_ghist
      s0_tsrc      := BSRC_3
      f1_clear     := true.B
      f2_clear     := true.B
      f3_clear     := true.B
      ras.io.write_valid := false.B // the dying F3 packet's call push
    }
  }

  // When f3 finds a btb mispredict, queue up a bpd correction update
  val f4_btb_corrections = Module(new Queue(new BranchPredictionUpdate, 2))
  // L0FetchCache: not for an L0-path packet leaving in its first F3 cycle (no meta yet; its commit update still trains)
  // TimingL0MisFanout (timing): F3's dequeue without the L0 hold: l0_mis holds only an L0 packet in its first F3 cycle
  // (l0_late), which never enqueues here
  f4_btb_corrections.io.enq.valid := (if (enableTimingL0MisFanout) f3.io.deq.valid && f4_enq_ready else f3.io.deq.fire) &&
                                     f3_btb_mispredicts.reduce(_||_) && enableBTBFastRepair.B &&
                                     !f3_fetch_bundle.l0_late
  f4_btb_corrections.io.enq.bits  := DontCare
  f4_btb_corrections.io.enq.bits.is_mispredict_update := false.B
  f4_btb_corrections.io.enq.bits.is_repair_update     := false.B
  f4_btb_corrections.io.enq.bits.cfi_is_jalr          := false.B
  f4_btb_corrections.io.enq.bits.cfi_is_ret           := false.B
  f4_btb_corrections.io.enq.bits.btb_mispredicts      := f3_btb_mispredicts.asUInt
  f4_btb_corrections.io.enq.bits.pc                   := f3_fetch_bundle.pc
  f4_btb_corrections.io.enq.bits.ghist                := f3_fetch_bundle.ghist
  f4_btb_corrections.io.enq.bits.lhist                := f3_fetch_bundle.lhist
  f4_btb_corrections.io.enq.bits.meta                 := f3_fetch_bundle.bpd_meta
  f4_btb_corrections.io.enq.bits.cfi_is_call          := false.B // EarlyPredict (cfi_is_ret is cleared above)
  f4_btb_corrections.io.enq.bits.cfi_npc_plus4        := false.B


  // -------------------------------------------------------
  // **** F4 ****
  // -------------------------------------------------------
  val f4_clear = WireInit(false.B)
  // Continue fetch-buffer enqueue forwarding through an empty F4 queue.
  // SelectiveSFB: F4 stays flow-through with SFB on. Only a packet whose SFB shadow reaches the next
  // packet is held (f4_delay), so it is stored and compared with its real successor next cycle.
  val f4 = withReset(reset.asBool || f4_clear) {
    Module(new Queue(new FetchBundle, 1, pipe=true,
      flow=enableFetchBufferForwarding))}

  val fb  = Module(new FetchBuffer)
  val ftq = Module(new FetchTargetQueue)

  // When we mispredict, we need to repair

  // Deal with sfbs
  // SelectiveSFB: the F3 packet is F4's successor only when F4 holds a stored packet. An empty,
  // flowing F4 presents the F3 packet itself on deq, so no successor is visible then.
  // L0RegEntry (timing): the successor is read from flops only. Through f4_delay it reaches the fetch buffer's write and
  // F4's / F3's ready, which l0_mis (TAGE's f2 decision), the core's redirect / sfence (execute-stage branch resolution)
  // and the L0 late JALR fix (an f3 ITTAGE compare) reached through f4.io.enq.valid / f3_clear:
  //  - an L0 packet in its first F3 cycle, the only cycle the hold can act in, counts as absent: an SFB whose shadow
  //    reaches it waits a cycle (f4_delay) and is converted the next. Whenever this is true l0_mis is false;
  //  - a core redirect or sfence clears F4, the fetch buffer and (redirect) the FTQ in the same cycle, so F4's SFB
  //    choice then has no effect (an FTQ / FB enqueue in that cycle is overridden, as before when f4_delay was false);
  //  - the late JALR fix leaves F4 holding that L0 packet, whose taken JALR rules out an SFB reaching the next packet;
  //  - F3RedirectReg's kill (f3r_valid, a flop) leaves F4 holding the redirecting packet: the dying F3 packet is not its
  //    successor.
  val f4_next_valid = (if (l0RegEntryOn) f3.io.deq.valid && !f3r_valid && !(f3.io.deq.bits.l0 && f3_first)
                       else f4.io.enq.valid) && (if (enableFetchBufferForwarding) f4.io.count =/= 0.U else true.B)
  val f4_shadowable_masks = VecInit((0 until fetchWidth) map { i =>
     f4.io.deq.bits.shadowable_mask.asUInt |
    ~f4.io.deq.bits.sfb_masks(i)(fetchWidth-1,0)
  })
  val f3_shadowable_masks = VecInit((0 until fetchWidth) map { i =>
    Mux(f4_next_valid, f4.io.enq.bits.shadowable_mask.asUInt, 0.U) |
    ~f4.io.deq.bits.sfb_masks(i)(2*fetchWidth-1,fetchWidth)
  })
  val f4_sfbs = VecInit((0 until fetchWidth) map { i =>
    enableSFBOpt.B &&
    ((~f4_shadowable_masks(i) === 0.U) &&
     (~f3_shadowable_masks(i) === 0.U) &&
     f4.io.deq.bits.sfbs(i) &&
     !(f4.io.deq.bits.cfi_idx.valid && f4.io.deq.bits.cfi_idx.bits === i.U) &&
      Mux(f4.io.deq.bits.sfb_dests(i) === 0.U,
        !bank_prev_is_half,
      Mux(f4.io.deq.bits.sfb_dests(i) === fetchBytes.U,
        !f4.io.deq.bits.end_half.valid,
        true.B)
      )

     )
  })
  val f4_sfb_valid = f4_sfbs.reduce(_||_) && f4.io.deq.valid
  val f4_sfb_idx   = PriorityEncoder(f4_sfbs)
  // TimingF3MaskFast: the first SFB as a one-hot (prefix OR) and its shadow mask by an AND-OR select (same choice;
  // both are read only with f4_sfb_valid)
  val f4_sfb_oh    = if (enableTimingF3MaskFast) { val v = f4_sfbs.asUInt; v & ~((MaskUpper(v) << 1)(fetchWidth-1, 0)) }
                     else UIntToOH(f4_sfb_idx, fetchWidth)
  val f4_sfb_mask  = if (enableTimingF3MaskFast) Mux1H(f4_sfb_oh, f4.io.deq.bits.sfb_masks)
                     else f4.io.deq.bits.sfb_masks(f4_sfb_idx)
  // TimingSfbLate (timing): the same SFB choice with F3's terms last. F3's end-half state (bank_prev_is_half, the end of
  // F3's predecode chain; a candidate whose destination offset is 0 needs it low) and its successor terms (shadowable
  // mask, f4_next_valid; a candidate whose shadow reaches the next packet needs them) entered every candidate's term in
  // front of the first-SFB prefix select and the 32-bit mask select. A branch is never shadowable, so a candidate that
  // passes its in-packet shadow check has no candidate inside its shadow: one whose shadow reaches the next packet is
  // the last candidate, and the only reaching one. The first SFB is then the first non-reaching candidate (F4 terms
  // only), else that reaching one if F3's terms allow it; both are formed for each end-half value, which selects last.
  // The outputs are asserted equal to the stock select's.
  val sfbl_oh = WireInit(0.U(fetchWidth.W))     // the chosen SFB, one-hot (fb sfbs)
  val sfbl_m  = WireInit(0.U((2*fetchWidth).W)) // its shadow (low half: this packet, high half: the next one)
  if (enableTimingSfbLate) {
    val q     = f4.io.deq.bits
    // every term of f4_sfbs but F3's: the in-packet shadow check, not F4's taken CFI, the destination-offset-32 rule
    val cand  = VecInit((0 until fetchWidth).map { i =>
      enableSFBOpt.B && (~f4_shadowable_masks(i) === 0.U) && q.sfbs(i) &&
      !(q.cfi_idx.valid && q.cfi_idx.bits === i.U) && (q.sfb_dests(i) =/= fetchBytes.U || !q.end_half.valid)
    }).asUInt
    val d0    = VecInit((0 until fetchWidth).map(i => q.sfb_dests(i) === 0.U)).asUInt
    val reach = VecInit((0 until fetchWidth).map(i => q.sfb_masks(i)(2*fetchWidth-1, fetchWidth).orR)).asUInt
    def selM(oh: UInt): UInt = (0 until fetchWidth).map(i => Mux(oh(i), q.sfb_masks(i), 0.U)).reduce(_|_)
    val f3sm  = f4.io.enq.bits.shadowable_mask.asUInt
    // for F3's end-half state eh: (one-hot choice, its shadow)
    def choice(eh: Boolean): (UInt, UInt) = {
      val c   = if (eh) cand & ~d0 else cand
      val n   = c & ~reach                // no F3 term
      val r   = c & reach                 // at most one bit
      val nOH = firstOH(n)
      val rM  = selM(r)
      val rOk = f4_next_valid && ((rM(2*fetchWidth-1, fetchWidth) & ~f3sm) === 0.U)
      (Mux(n.orR, nOH, Mux(rOk, r, 0.U)), Mux(n.orR, selM(nOH), Mux(rOk, rM, 0.U)))
    }
    val (oh0, m0) = choice(false)
    val (oh1, m1) = choice(true)
    sfbl_oh := Mux(bank_prev_is_half, oh1, oh0) & Fill(fetchWidth, f4.io.deq.valid)
    sfbl_m  := Mux(bank_prev_is_half, m1, m0) & Fill(2*fetchWidth, f4.io.deq.valid)
    assert(sfbl_oh === Mux(f4_sfb_valid, f4_sfb_oh, 0.U) && sfbl_m === Mux(f4_sfb_valid, f4_sfb_mask, 0.U),
      "[frontend] TimingSfbLate: the SFB choice differs from F4's stock select")
  }
  // If we have a SFB, wait for next fetch to be available in f3.
  // SelectiveSFB / WideFetch32: hold only when SFB is enabled (upstream held every packet with a short
  // forward branch even with SFB off), and only for a candidate that needs the next packet: in-packet
  // shadow all shadowable, shadow mask reaching the next packet, no predicted-taken CFI. Every other
  // packet, including those with in-packet SFBs, flows through and is converted in the same cycle.
  val f4_wait_next = VecInit((0 until fetchWidth).map(i =>
    f4.io.deq.bits.sfbs(i) && (~f4_shadowable_masks(i) === 0.U) &&
    f4.io.deq.bits.sfb_masks(i)(2*fetchWidth-1, fetchWidth).orR))
  val f4_delay     = (
    enableSFBOpt.B &&
    f4_wait_next.asUInt.orR &&
    !f4.io.deq.bits.cfi_idx.valid &&
    !f4_next_valid &&
    !f4.io.deq.bits.xcpt_pf_if &&
    !f4.io.deq.bits.xcpt_ae_if
  )
  if (enableTimingSfbLate) { // TimingSfbLate
    f3_shadowed_mask := sfbl_m(2*fetchWidth-1, fetchWidth).asBools
  } else {
  when (f4_sfb_valid) {
    f3_shadowed_mask := f4_sfb_mask(2*fetchWidth-1,fetchWidth).asBools
  } .otherwise {
    f3_shadowed_mask := VecInit(0.U(fetchWidth.W).asBools)
  }
  }

  // L0RegEntry: an L0 packet whose f1 directions TAGE contradicts waits in F3 one cycle (l0_mis)
  f4_enq_ready := f4.io.enq.ready
  f4_ready := f4.io.enq.ready && !l0_mis
  f4.io.enq.valid := f3.io.deq.valid && !f3_clear && !l0_mis
  f3_ready_s0 := (if (l0RegEntryOn) f3.io.count === 0.U || f4.io.enq.ready else f3_ready)
  f4.io.enq.bits  := f3_fetch_bundle
  f4.io.deq.ready := fb.io.enq.ready && ftq.io.enq.ready && !f4_delay

  fb.io.enq.valid := f4.io.deq.valid && ftq.io.enq.ready && !f4_delay
  fb.io.enq.bits  := f4.io.deq.bits
  fb.io.enq.bits.ftq_idx := ftq.io.enq_idx
  fb.io.enq.bits.sfbs    := (if (enableTimingSfbLate) sfbl_oh // TimingSfbLate
                             else Mux(f4_sfb_valid, f4_sfb_oh, 0.U(fetchWidth.W))).asBools
  fb.io.enq.bits.shadowed_mask := (
    (if (enableTimingSfbLate) sfbl_m(fetchWidth-1, 0)
     else Mux(f4_sfb_valid, f4_sfb_mask(fetchWidth-1,0), 0.U(fetchWidth.W))) |
    f4.io.deq.bits.shadowed_mask.asUInt
  ).asBools

  if (enableFBDecodeBypass) {
    val q = f4.io.deq.bits
    // F4DecodeBypass: a packet whose SFB conversion reads F3 (a candidate whose shadow reaches the next packet, or whose
    // destination offset is 0, which reads F3's bank_prev_is_half) is not bypassed: it takes the stored path a cycle
    // later, as today
    val f4_bypass_ok = !(0 until fetchWidth).map(i =>
      q.sfbs(i) && (q.sfb_masks(i)(2*fetchWidth-1, fetchWidth).orR || q.sfb_dests(i) === 0.U)).reduce(_||_)
    // F4's SFB conversion from F4's own fields only: equals f4_sfbs whenever f4_bypass_ok
    val f4_sfbs_local = VecInit((0 until fetchWidth).map(i =>
      enableSFBOpt.B && (~f4_shadowable_masks(i) === 0.U) && q.sfbs(i) &&
      !(q.cfi_idx.valid && q.cfi_idx.bits === i.U) &&
      Mux(q.sfb_dests(i) === fetchBytes.U, !q.end_half.valid, true.B)))
    val f4_sfb_local_valid = f4_sfbs_local.asUInt.orR
    val f4_sfb_local_idx   = PriorityEncoder(f4_sfbs_local)
    val f4_sfb_local_mask  = q.sfb_masks(f4_sfb_local_idx)
    // A bypassable packet never waits for its successor (f4_bypass_ok excludes every f4_wait_next candidate, so
    // f4_delay is low), so its enqueue valid is F4's valid and the FTQ's ready: flops only, without f4_delay's
    // f4_next_valid term (TimingF3CheckLate's combinational f3r_valid)
    fb.io.bypass_en.get       := f4_bypass_ok && f4.io.deq.valid && ftq.io.enq.ready
    fb.io.bypass_sfbs.get     := Mux(f4_sfb_local_valid, UIntToOH(f4_sfb_local_idx, fetchWidth), 0.U)
    fb.io.bypass_shadowed.get := Mux(f4_sfb_local_valid, f4_sfb_local_mask(fetchWidth-1, 0), 0.U) |
                                 q.shadowed_mask.asUInt
    when (f4.io.deq.valid && f4_bypass_ok && !f4_delay) {
      assert(f4_sfbs_local.asUInt === f4_sfbs.asUInt, "F4DecodeBypass: packet-local SFB conversion differs from F4's")
    }
    assert(!fb.io.bypass_en.get || fb.io.enq.valid, "F4DecodeBypass: a bypassable packet is not being enqueued")
  }


  ftq.io.enq.valid          := f4.io.deq.valid && fb.io.enq.ready && !f4_delay
  ftq.io.enq.bits           := f4.io.deq.bits

  // TimingF3CheckLate: the F3 redirect's BSRC_3 mark (fsrc feeds the debug_fsrc TMA classes) reaches the redirecting
  // packet in F4: it entered F4 when it left F3, f3r_valid comes the cycle after, and F4 takes nothing behind it then
  // (f3r_valid clears F3); the mark holds while the packet waits in F4
  if (enableTimingF3CheckLate) {
    val f4_fsrc3 = RegInit(false.B)
    when (f4_clear || f4.io.deq.fire) {
      f4_fsrc3 := false.B
    } .elsewhen (f3r_valid) {
      f4_fsrc3 := true.B
    }
    when (f3r_valid || f4_fsrc3) {
      fb.io.enq.bits.fsrc  := BSRC_3
      ftq.io.enq.bits.fsrc := BSRC_3
    }
  }

  // -------------------------------------------------------
  // **** L0FetchCache ****
  // -------------------------------------------------------
  // L0 mode starts at every frontend restart (every cycle that clears s1: a core redirect / flush, an sfence, an f2 or
  // f3 redirect, an s2 replay, the late ITTAGE redirect below) and lasts until the first valid s1 access that does not
  // take the L0 path; it and all later accesses take the L1 path until the next restart. An L0 hit enters F3 from s1,
  // only while s2 is empty, so packets reach F3 in order. Its first F3 cycle uses the predictor's f2 response; the
  // cycle after, the f3 response either replaces it (the packet is still in F3) or is checked against it (the packet
  // went on): the meta is written into its FTQ entry (or patched in F4), and a non-return JALR whose f3 (ITTAGE) target
  // differs redirects fetch. Loop-predictor flips are not applied to such a packet (counted only).
  ftq.io.enq_meta_late.valid := false.B
  ftq.io.enq_meta_late.bits  := DontCare
  if (l0FetchOn) {
    val l0c     = l0.get
    val l0_mode = RegInit(false.B)

    // ---- lookup: data read at s0, tags compared at s1 (an L0 hit needs no TLB response, but defers to a TLB fault)
    l0c.io.s0_valid  := s0_valid
    l0c.io.s0_vaddr  := s0_vpc
    l0c.io.s0_nb     := s0_nb // TimingS0NextBank (read only with the flag)
    l0c.io.s1_single := mayNotBeDualBanked(s1_vpc)
    l0c.io.s1_prv    := io.ptw.status.prv
    val s1_tlb_xcpt = !s1_tlb_miss && (s1_tlb_resp.ae.inst || s1_tlb_resp.pf.inst)
    // L0 satp fix: an L0 hit also needs an ITLB hit. Otherwise, right after a satp write that turns translation on
    // (Linux relocate_enable_mmu: sfence.vma; csrw satp, relying on the next fetch to page-fault into the virtual
    // stvec), the just-flushed ITLB misses, s1_tlb_xcpt is false, and the L0 served the line filled in Bare mode at
    // VA == PA: the core committed instructions from an unmapped page instead of taking the fetch page fault, so Linux
    // set stvec to a physical address and looped on faults ("Pipeline has hung"). s1_tlb_miss already feeds this term.
    val s1_l0_lookup = l0_mode && s1_valid && !f1_clear && !s1_is_replay && !s1_is_sfence && !s1_tlb_miss &&
                       !s1_tlb_xcpt && l0c.io.hit
    s1_l0_hit    := s1_l0_lookup && f3.io.enq.ready
    s1_l0_hit_s0 := (if (enableL0RegEntry) s1_l0_lookup else s1_l0_hit) // L0RegEntry
    assert(!(s1_l0_hit && s2_valid), "[frontend] L0FetchCache: an L0 hit while s2 holds an access")
    when (f1_clear) {
      l0_mode := true.B
    } .elsewhen (s1_valid && !s1_l0_hit) {
      l0_mode := false.B
    }

    // ---- the L0 packet enters F3 from s1. Its global history is F3's predicted history when the packet leaving F3
    // now names it as its successor in s1 (the F3 block's "next packet in s1" case), else its own s1 history.
    val f3_next_in_s1 = f3.io.deq.valid && f4_ready && !s2_valid && s1_valid &&
                        s1_vpc === f3_predicted_target && !f3_correct_f1_ghist
    // TimingL0MisFanout (timing): the L0 packet's enqueue data is selected by l0_mode (a flop), not by s1_l0_hit, whose
    // F3-ready term carried TAGE's l0_mis (through F4's / F3's ready) into the 461-bit F3 data select. In L0 mode s2 is
    // empty (s2 fills only from an s1 access that missed the L0, which also ends L0 mode; the assert above), so the L1
    // path cannot enqueue, and out of it s1_l0_hit is low: every enqueued packet carries the same data. The valid is
    // the lookup: the queue's enqueue fire already ANDs its ready (s1_l0_hit = lookup && ready).
    if (enableTimingL0MisFanout) {
      when (s1_l0_lookup) { f3.io.enq.valid := true.B }
      assert(!l0_mode || !s2_valid, "[frontend] TimingL0MisFanout: L0 mode while s2 holds an access")
    }
    when (if (enableTimingL0MisFanout) l0_mode else s1_l0_hit) {
      if (!enableTimingL0MisFanout) { f3.io.enq.valid := true.B }
      f3.io.enq.bits.pc    := s1_vpc
      f3.io.enq.bits.data  := l0c.io.data
      f3.io.enq.bits.ghist := (if (enableTimingGHistNoFixup) s1_ghist // TimingGHistNoFixup (F2 block)
                               else Mux(f3_next_in_s1, f3_predicted_ghist, s1_ghist))
      f3.io.enq.bits.mask  := fetchMask(s1_vpc)
      f3.io.enq.bits.xcpt  := 0.U.asTypeOf(f3.io.enq.bits.xcpt)
      f3.io.enq.bits.fsrc  := BSRC_1
      f3.io.enq.bits.tsrc  := s1_tsrc
      f3.io.enq.bits.l0    := true.B
    }

    // ---- the cycle after an L0 packet's first F3 cycle (state captured in that cycle)
    val chk        = RegNext(f3_fetch_bundle.l0_late && !f3_clear, false.B)
    val chk_left   = RegNext(f3.io.deq.fire)                          // it went on to F4 in its first cycle
    val chk_inftq  = RegNext(f4.io.count === 0.U && ftq.io.enq.fire)  // ... and through the empty F4 into the FTQ
    val chk_idx    = RegNext(ftq.io.enq_idx)
    val chk_slot   = RegNext(f3_fetch_bundle.cfi_idx.bits)
    val chk_jalr   = RegNext(f3_fetch_bundle.cfi_idx.valid && f3_fetch_bundle.cfi_type === CFI_JALR &&
                             !f3_fetch_bundle.cfi_is_ret)
    val chk_target = RegNext(f3_targs(f3_fetch_bundle.cfi_idx.bits))
    val chk_ghist  = RegNext(f3_predicted_ghist)
    val chk_brs    = RegNext(f3_fetch_bundle.br_mask)
    val chk_taken  = RegNext(VecInit(f3_bpd.preds.map(_.taken)).asUInt)
    val f3r        = bpd.io.resp.f3

    // (1) still in F3: it takes the full f3 response now and keeps it while it waits (it then leaves as an L1-path
    //     packet would: meta with it, its own F3 redirects on the f3 prediction)
    val l0_hold_valid = RegInit(false.B)
    val l0_hold       = Reg(new BranchPredictionBundle)
    val refresh       = chk && !chk_left
    when (refresh) {
      f3_bpd := f3r
    } .elsewhen (l0_hold_valid) {
      f3_bpd := l0_hold
    }
    when (f3_clear || f3.io.deq.fire) {
      l0_hold_valid := false.B
    } .elsewhen (refresh) {
      l0_hold_valid := true.B
      if (!enableTimingL0MisFanout) { l0_hold := f3r }
    }
    // TimingL0MisFanout (timing): the held response is written on every refresh (it is read only while l0_hold_valid),
    // so its enable is the refresh flops, not F3's dequeue (F4's ready and l0_mis)
    if (enableTimingL0MisFanout) { when (refresh) { l0_hold := f3r } }

    // (2) it went on in its first cycle. Meta: written into its FTQ entry now (FTQ enq_meta_late), or, while it still
    //     waits in F4, given to the FTQ when it moves on (this cycle from the response, later from a register).
    val left = chk && chk_left
    ftq.io.enq_meta_late.valid     := left && chk_inftq
    ftq.io.enq_meta_late.bits.idx  := chk_idx
    ftq.io.enq_meta_late.bits.meta := f3r.meta
    val f4_meta_now = left && !chk_inftq
    val f4_meta     = RegEnable(f3r.meta, f4_meta_now)
    when (f4.io.deq.bits.l0_late && f4.io.count =/= 0.U) {
      ftq.io.enq.bits.bpd_meta := Mux(f4_meta_now, f3r.meta, f4_meta)
    }
    ftq.io.enq.bits.l0_late := f4.io.deq.bits.l0_late && f4.io.count === 0.U
    //     A non-return JALR whose f3 (ITTAGE) target differs from the f2 one it used: fetch restarts at the f3 target
    //     with the history it predicted. The packet stays (a JALR target is checked against the next FTQ entry's PC);
    //     the younger packets in F3, s2 and s1 die (none is in F4 or the FTQ yet).
    val new_tgt = f3r.preds(chk_slot).predicted_pc
    val l0_fix  = left && chk_jalr && new_tgt.valid && new_tgt.bits =/= chk_target
    l0_fix_now := l0_fix
    when (l0_fix) {
      s0_valid     := true.B
      s0_vpc       := new_tgt.bits
      if (enableTimingS0NextBank) { s0_nb := nb40(new_tgt.bits) }
      s0_f1_take   := false.B // TimingS0F1Last
      s0_ghist     := chk_ghist
      s0_tsrc      := BSRC_3
      s0_is_replay := false.B
      f1_clear     := true.B
      f2_clear     := true.B
      f3_clear     := true.B
      ras.io.write_valid := false.B // a dying F3 packet's call push
    }
    // (3) its f3 branch directions (loop predictor) are not applied
    val loop_diff = left && ((VecInit(f3r.preds.map(_.taken)).asUInt ^ chk_taken) & chk_brs).orR

    // ---- fills: every L1I response the frontend accepts (both banks unless single-bank or a failed line crossing);
    // fence.i, sfence.vma and any satp change (mode / ASID / root: the L0 is virtually tagged, its lines were filled
    // under the old translation) flush it
    l0c.io.fill.valid           := s2_valid && icache.io.resp.valid && !s2_xcpt && !f2_clear
    l0c.io.fill.bits.vaddr      := s2_vpc
    l0c.io.fill.bits.data       := icache.io.resp.bits.data
    l0c.io.fill.bits.bank_valid := VecInit(true.B, !mayNotBeDualBanked(s2_vpc) && !s2_cross_failed)
    l0c.io.fill.bits.prv        := RegNext(io.ptw.status.prv)
    val l0_ptbr_q               = RegNext(io.ptw.ptbr.asUInt)
    val l0_satp_change          = io.ptw.ptbr.asUInt =/= l0_ptbr_q
    l0c.io.flush                := io.cpu.flush_icache || io.cpu.sfence.valid || l0_satp_change

    // ---- debug counters (not TMA counters): L0-path packets, s1 accesses in L0 mode, late ITTAGE redirects,
    // unapplied f3 direction changes
    val l0_dbg_pkts = RegInit(0.U(32.W))
    val l0_dbg_mode = RegInit(0.U(32.W))
    val l0_dbg_fix  = RegInit(0.U(32.W))
    val l0_dbg_loop = RegInit(0.U(32.W))
    // TimingL0MisFanout (timing): the two counters behind l0_mis count a cycle later, from registers
    when (if (enableTimingL0MisFanout) RegNext(s1_l0_hit, false.B) else s1_l0_hit) { l0_dbg_pkts := l0_dbg_pkts + 1.U }
    when (l0_mode && s1_valid && !f1_clear) { l0_dbg_mode := l0_dbg_mode + 1.U }
    when (l0_fix)                           { l0_dbg_fix  := l0_dbg_fix  + 1.U }
    when (loop_diff)                        { l0_dbg_loop := l0_dbg_loop + 1.U }
    // L0RegEntry: L0 packets held in F3 by TAGE's check (not a TMA counter)
    val l0_dbg_hold = RegInit(0.U(32.W))
    when (if (enableTimingL0MisFanout) RegNext(l0_mis, false.B) else l0_mis) { l0_dbg_hold := l0_dbg_hold + 1.U }
    dontTouch(l0_dbg_hold)
    dontTouch(l0_dbg_pkts)
    dontTouch(l0_dbg_mode)
    dontTouch(l0_dbg_fix)
    dontTouch(l0_dbg_loop)
  }

  val bpd_update_arbiter = Module(new Arbiter(new BranchPredictionUpdate, 2))
  bpd_update_arbiter.io.in(0).valid := ftq.io.bpdupdate.valid
  bpd_update_arbiter.io.in(0).bits  := ftq.io.bpdupdate.bits
  assert(bpd_update_arbiter.io.in(0).ready)
  bpd_update_arbiter.io.in(1) <> f4_btb_corrections.io.deq
  bpd.io.update := bpd_update_arbiter.io.out
  bpd_update_arbiter.io.out.ready := true.B

  // Tage8RasCkpt: on every FTQ redirect (mispredict or flush) restore the redirected entry's top and checkpointed
  // entries below it, and a mispredicted call's own push, through the RAS repair port (priority over the f3 push).
  // With numRasCkptEntries = 1 this is the parent's top-only repair.
  ras.io.repair_valid      := ftq.io.ras_update && enableRasTopRepair.B
  ras.io.repair_idx        := ftq.io.ras_update_idx
  ras.io.repair_addrs(0)   := ftq.io.ras_update_pc
  for (k <- 1 until numRasCkptEntries) {
    ras.io.repair_addrs(k) := ftq.io.ras_update_ckpt(k-1)
  }
  ras.io.repair_call_valid := ftq.io.ras_update_call && (numRasCkptEntries > 1).B
  ras.io.repair_call_addr  := ftq.io.ras_update_call_addr


  // -------------------------------------------------------
  // **** To Core (F5) ****
  // -------------------------------------------------------

  io.cpu.fetchpacket <> fb.io.deq
  io.cpu.get_pc <> ftq.io.get_ftq_pc
  ftq.io.deq := io.cpu.commit
  ftq.io.brupdate := io.cpu.brupdate

  ftq.io.redirect.valid   := io.cpu.redirect_val
  ftq.io.redirect.bits    := io.cpu.redirect_ftq_idx
  ftq.io.redirect_pc      := io.cpu.redirect_pc // TageSC: cut an entry at a ROB flush's refetch point
  fb.io.clear := false.B

  // F3RedirectReg: the packet a registered F3 redirect kills is younger than the redirecting one, so the trailing
  // half-instruction the redirecting packet left stays (the target may be its fall-through): not the dying packet's,
  // and not cleared by f3_clear. A late JALR fix or sfence clears it (via f3_clear), a core redirect below.
  if (f3RedirectReg) {
    when (f3r_valid && !l0_fix_now && !io.cpu.sfence.valid) {
      f3_prev_is_half := f3_prev_is_half
      f3_prev_half    := f3_prev_half
    }
  }

  // TimingS0F1Last: f1's next PC behind every other frontend source (the sfence / core redirect below still win)
  if (enableTimingS0F1Last) {
    when (s0_f1_take) {
      s0_vpc := f1_predicted_target
      if (enableTimingS0NextBank) { s0_nb := f1_predicted_nb }
    }
  }

  when (io.cpu.sfence.valid) {
    fb.io.clear := true.B
    f4_clear    := true.B
    f3_clear    := true.B
    f2_clear    := true.B
    f1_clear    := true.B

    s0_valid     := false.B
    s0_vpc       := io.cpu.sfence.bits.addr
    if (enableTimingS0NextBank) { s0_nb := nb40(io.cpu.sfence.bits.addr) }
    s0_is_replay := false.B
    s0_is_sfence := true.B

  }.elsewhen (io.cpu.redirect_flush) {
    fb.io.clear := true.B
    f4_clear    := true.B
    f3_clear    := true.B
    f2_clear    := true.B
    f1_clear    := true.B

    f3_prev_is_half := false.B

    s0_valid     := io.cpu.redirect_val
    s0_vpc       := io.cpu.redirect_pc
    if (enableTimingS0NextBank) { s0_nb := nb40(io.cpu.redirect_pc) }
    s0_ghist     := io.cpu.redirect_ghist
    s0_tsrc      := BSRC_C
    s0_is_replay := false.B

    ftq.io.redirect.valid := io.cpu.redirect_val
    ftq.io.redirect.bits  := io.cpu.redirect_ftq_idx
  }

  ftq.io.debug_ftq_idx := io.cpu.debug_ftq_idx
  io.cpu.debug_fetch_pc := ftq.io.debug_fetch_pc


  override def toString: String =
    (BoomCoreStringPrefix("====Overall Frontend Params====") + "\n"
    + icache.toString + bpd.toString)
}
