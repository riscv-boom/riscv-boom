//******************************************************************************
// Copyright (c) 2017 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// ICache
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.ifu

import chisel3._
import chisel3.util._
import chisel3.util.random._

import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tile._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.util._
import freechips.rocketchip.util.property._
import freechips.rocketchip.rocket.{HasL1ICacheParameters, ICacheParams, ICacheErrors, ICacheReq}




import boom.v5.common._
import boom.v5.util.{BoomCoreStringPrefix}

/**
 * ICache module
 *
 * @param icacheParams parameters for the icache
 * @param hartId the id of the hardware thread in the cache
 * @param enableBlackBox use a blackbox icache
 */
class ICache(
  val icacheParams: ICacheParams,
  val staticIdForMetadataUseOnly: Int)(implicit p: Parameters)
  extends LazyModule
{
  lazy val module = new ICacheModule(this)
  // ICacheStreamFill: fill buffer i is TileLink source i
  private val sfCoreParams = p(freechips.rocketchip.tile.TileKey).core.asInstanceOf[BoomCoreParams]
  private val sfOn         = sfCoreParams.icacheStreamFillOn(icacheParams)
  val masterNode = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(
    sourceId = if (sfOn) IdRange(0, sfCoreParams.icacheFillBufs)
               else IdRange(0, 1 + icacheParams.prefetch.toInt), // 0=refill, 1=hint
    name = s"Core ${staticIdForMetadataUseOnly} ICache")))))

  val size = icacheParams.nSets * icacheParams.nWays * icacheParams.blockBytes
  private val wordBytes = icacheParams.fetchBytes
}

/**
 * IO Signals leaving the ICache
 *
 * @param outer top level ICache class
 */
class ICacheResp(val outer: ICache) extends Bundle
{
  val data = UInt((outer.icacheParams.fetchBytes*8).W)
  val replay = Bool()
  val ae = Bool()
  val cross_ok = Bool() // SeamlessFetch: a line-crossing access's next line hit (the second bank's data is valid)
}

/**
 * IO Signals for interacting with the ICache
 *
 * @param outer top level ICache class
 */
class ICacheBundle(val outer: ICache) extends BoomBundle()(outer.p)
  with HasBoomFrontendParameters
{
  val req = Flipped(Decoupled(new ICacheReq))
  val req_nb = Input(UInt(vaddrBitsExtended.W)) // TimingS0NextBank: nextBank(req.bits.addr), precomputed (read with the flag)
  val s1_paddr = Input(UInt(paddrBits.W)) // delayed one cycle w.r.t. req

  val s1_kill = Input(Bool()) // delayed one cycle w.r.t. req
  val s2_kill = Input(Bool()) // delayed two cycles; prevents I$ miss emission

  val resp = Valid(new ICacheResp(outer))
  val invalidate = Input(Bool())

  val perf = Output(new Bundle {
    val acquire = Bool()
    val lookups = Bool() // Resolved I-cache lookup outcomes (io.resp.valid || s2_miss); miss-rate denominator
  })
}

/**
 * Get a tile-specific property without breaking deduplication
 */
object GetPropertyByHartId
{
  def apply[T <: Data](tiles: Seq[RocketTileParams], f: RocketTileParams => Option[T], hartId: UInt): T = {
    PriorityMux(tiles.collect { case t if f(t).isDefined => (t.tileId.U === hartId) -> f(t).get })
  }
}


/**
 * Main ICache module
 *
 * @param outer top level ICache class
 */
class ICacheModule(outer: ICache) extends LazyModuleImp(outer)
  with HasBoomFrontendParameters
{
  val enableICacheDelay = tileParams.core.asInstanceOf[BoomCoreParams].enableICacheDelay
  val enableTimingICacheCrossReg = tileParams.core.asInstanceOf[BoomCoreParams].enableTimingICacheCrossReg
  // ICache64K8wPLRU: tree-PLRU replacement (else LFSR random)
  val enableICachePLRU = tileParams.core.asInstanceOf[BoomCoreParams].enableICachePLRU && nWays > 1
  // ICacheStreamFill: refill engine with nFB fill buffers (TileLink sources), way-masked fill writes, a next-line
  // stream prefetch and early restart from the beats being received. Off: the parent's single blocking refill.
  val bcp          = tileParams.core.asInstanceOf[BoomCoreParams]
  val streamFill   = bcp.icacheStreamFillOn(outer.icacheParams)
  val nFB          = if (streamFill) bcp.icacheFillBufs else 1
  val nextLinePF   = streamFill && bcp.enableICacheNextLinePF && lineCross
  val earlyRestart = streamFill && bcp.enableICacheEarlyRestart
  // ICacheFillBypass: the tag arrays are also read in a fill's completion cycle (1R1W: a lookup of the row being written
  // takes the new tag in the written way), so io.req.ready stays high and no s0 fetch is dropped; the early restart
  // matches the restart buffer at s2 and (dBypass) also takes the D beat arriving in that cycle. Needs earlyRestart.
  val fillBypass   = earlyRestart && bcp.enableICacheFillBypass
  val dBypass      = fillBypass && bcp.enableICacheFillDBypass
  val pfCandLife   = 4 // ICacheStreamFill: cycles a next-line candidate may wait for the A channel
  val io = IO(new ICacheBundle(outer))
  val (tl_out, edge_out) = outer.masterNode.out(0)

  require(isPow2(nSets) && isPow2(nWays))
  require(usingVM)
  // ICache64K8wPLRU: the set index may use one virtual bit above the page offset (VIPT). The tag,
  // data and valid arrays are all indexed with the virtual index, and tags hold every physical bit
  // >= pgUntagBits, so hits are exact. Two virtual aliases of one physical line can occupy two sets;
  // both copies are identical and read-only (the L1I is not coherent; fence.i clears every valid bit).
  require(untagBits <= pgIdxBits + 1)

  // How many bits do we intend to fetch at most every cycle?
  val wordBits = outer.icacheParams.fetchBytes*8
  // Each of these cases require some special-case handling.
  require (tl_out.d.bits.data.getWidth == wordBits || (2*tl_out.d.bits.data.getWidth == wordBits && nBanks == 2))
  // If TL refill is half the wordBits size and we have two banks, then the
  // refill writes to only one bank per cycle (instead of across two banks every
  // cycle).
  val refillsToOneBank = (2*tl_out.d.bits.data.getWidth == wordBits)
  // ICacheStreamFill: a D beat is one row of both banks (rowBits = wordBits) and writes only its victim way; the data
  // arrays are read in s0 (no enableICacheDelay); with nFB <= nWays a set always has a way no other fill targets.
  require(!streamFill || (nBanks == 2 && !refillsToOneBank && tl_out.d.bits.data.getWidth == rowBits &&
    !enableICacheDelay && nFB <= nWays), "ICacheStreamFill: unsupported L1I geometry")



  val s0_valid = io.req.fire
  val s0_vaddr = io.req.bits.addr

  val s1_valid = RegNext(s0_valid)
  // Virtual set index of the s1 access (the tag and data arrays are read with s0_vaddr)
  val s1_vidx = RegNext(s0_vaddr(untagBits-1, blockOffBits))
  val s1_tag_hit = Wire(Vec(nWays, Bool()))
  val s1_hit = s1_tag_hit.reduce(_||_)
  val s2_valid = RegNext(s1_valid && !io.s1_kill)

  // ICacheStreamFill: the refill beat (at most one TileLink D beat per cycle) as the tag, valid-bit and data arrays and
  // the PLRU see it: its line's virtual set, tag and victim way, and whether its fill was invalidated by io.invalidate
  // (fence.i). Driven at the end of the module by the parent's single refill (refill_inv = its `invalidated`) or, with
  // streamFill, by the beat's fill buffer.
  val refill_idx = Wire(UInt(idxBits.W))
  val refill_tag = Wire(UInt(tagBits.W))
  val repl_way   = Wire(UInt(log2Up(nWays).W))
  val refill_inv = Wire(Bool())
  val refill_lru = Wire(Bool()) // ICacheStreamFill: the fill touches the PLRU at completion (not a next-line prefetch)
  val refill_one_beat = tl_out.d.fire && edge_out.hasData(tl_out.d.bits)

  val (_, _, d_done, refill_cnt) = edge_out.count(tl_out.d)
  val refill_done = refill_one_beat && d_done
  tl_out.d.ready := true.B
  // LowLatencyMissPath: no `require (edge_out.manager.minLatency > 0)`. With the flow tile crossing a zero-latency
  // manager is reachable (the TLBusTracer control registers sit directly on the sbus), so a grant beat may arrive in
  // the Get's own cycle; the refill logic handles that (repl_way below is the victim itself in that cycle). Fetches
  // only reach the L2 (minLatency 2) and the boot ROM / debug module (behind the registered sbus->cbus crossing).
  // ICacheStreamFill: such a beat takes its fill buffer's allocation values (d_same below).

  // ICacheStreamFill: s1_way_busy(i): a fill beat wrote way i's data arrays in this lookup's s0 cycle, so that way was
  // not read. A hit on a busy way is a busy hit (no response and no Get; the frontend replays), and a line crossing
  // into a busy way reports no cross_ok. (A fill clears its way's valid bit at its first beat, so a busy hit is always
  // in another set than the fill's.)
  val s1_way_busy = if (streamFill) Some(RegNext(VecInit((0 until nWays).map(i =>
    refill_one_beat && !refill_inv && repl_way === i.U)))) else None
  val s1_hit_ok = s1_way_busy.map(b => (s1_tag_hit.asUInt & ~b.asUInt).orR).getOrElse(s1_hit)
  val s2_hit = RegNext(s1_hit_ok)

  val vb_array = RegInit(0.U((nSets*nWays).W))
  val icache_plru = if (enableICachePLRU) Some(new SetAssocLRU(nSets, nWays, "plru")) else None

  // SeamlessFetch (line-crossing fetch): an access in the last 16 B bank of a line, not in the last line of its page,
  // also probes the next line (set + 1, same physical page so the same tag). The data arrays already read the next
  // line's first bank for it (b0Row); the tag array is split by set parity so that sets s and s+1, which always fall
  // in different halves, are both read in s0 with single-ported arrays (same total size).
  val s0_set   = s0_vaddr(untagBits-1, blockOffBits)
  val s0_cross = lineCross.B && isLastBankInBlock(s0_vaddr) && !isLastBankInPage(s0_vaddr)
  val tag_rdata      = Wire(Vec(nWays, UInt(tagBits.W)))
  val tag_rdata_next = Wire(Vec(nWays, UInt(tagBits.W)))
  // ICacheStreamFill: an invalidated fill writes no tag (s0 is blocked in every completion cycle all the same; with
  // ICacheFillBypass it is not, and a completion-cycle lookup of the written row reads the new tag, below)
  val tag_wen = if (streamFill) refill_done && !refill_inv else refill_done
  if (lineCross) {
    require(nSets % 2 == 0, "SeamlessFetch: the I-cache tag array is split by set parity")
    val tag_even = SyncReadMem(nSets/2, Vec(nWays, UInt(tagBits.W)))
    val tag_odd  = SyncReadMem(nSets/2, Vec(nWays, UInt(tagBits.W)))
    val tag_ren  = (if (fillBypass) true.B else !refill_done) && s0_valid // ICacheFillBypass: read in completion cycles too
    val even_rd  = tag_even.read((s0_set +% 1.U) >> 1, tag_ren)  // s even: set s; s odd: set s+1
    val odd_rd   = tag_odd.read(s0_set >> 1, tag_ren)            // s even: set s+1; s odd: set s
    val s1_odd   = RegNext(s0_set(0))
    // ICacheFillBypass: a lookup that read the row a completing fill wrote in the same cycle (a way-masked write of the
    // victim way) takes the new tag in that way (write-first); the other ways of the row were not written
    val (even_q, odd_q) = if (fillBypass) {
      val wr_way  = RegNext(repl_way)
      val wr_tag  = RegNext(refill_tag)
      val wr_even = RegNext(tag_wen && !refill_idx(0) && (refill_idx >> 1) === ((s0_set +% 1.U) >> 1), false.B)
      val wr_odd  = RegNext(tag_wen &&  refill_idx(0) && (refill_idx >> 1) === (s0_set >> 1), false.B)
      (VecInit((0 until nWays).map(i => Mux(wr_even && wr_way === i.U, wr_tag, even_rd(i)))),
       VecInit((0 until nWays).map(i => Mux(wr_odd  && wr_way === i.U, wr_tag, odd_rd(i)))))
    } else (even_rd, odd_rd)
    tag_rdata      := Mux(s1_odd, odd_q, even_q)
    tag_rdata_next := Mux(s1_odd, even_q, odd_q)
    when (tag_wen) {
      when (refill_idx(0)) {
        tag_odd.write(refill_idx >> 1, VecInit(Seq.fill(nWays)(refill_tag)), Seq.tabulate(nWays)(repl_way === _.U))
      } .otherwise {
        tag_even.write(refill_idx >> 1, VecInit(Seq.fill(nWays)(refill_tag)), Seq.tabulate(nWays)(repl_way === _.U))
      }
    }
  } else {
    val tag_array = SyncReadMem(nSets, Vec(nWays, UInt(tagBits.W)))
    val tag_rd    = tag_array.read(s0_vaddr(untagBits-1, blockOffBits), (if (fillBypass) true.B else !refill_done) && s0_valid)
    // ICacheFillBypass: write-first read of the way a completing fill writes in the lookup's s0 cycle (as above)
    tag_rdata := (if (fillBypass) {
      val wr_way = RegNext(repl_way)
      val wr_tag = RegNext(refill_tag)
      val wr_hit = RegNext(tag_wen && refill_idx === s0_vaddr(untagBits-1, blockOffBits), false.B)
      VecInit((0 until nWays).map(i => Mux(wr_hit && wr_way === i.U, wr_tag, tag_rd(i))))
    } else tag_rd)
    tag_rdata_next := DontCare
    when (tag_wen) {
      tag_array.write(refill_idx, VecInit(Seq.fill(nWays)(refill_tag)), Seq.tabulate(nWays)(repl_way === _.U))
    }
  }

  // ICacheStreamFill: an invalidated fill writes no valid bit (a first beat clears the victim's, the last sets it)
  val vb_wen = if (streamFill) refill_one_beat && !refill_inv else refill_one_beat
  when (vb_wen) {
    vb_array := vb_array.bitSet(Cat(repl_way, refill_idx), refill_done && !refill_inv)
  }

  // ICacheStreamFill: the parent's `invalidated := true.B` moved into its refill block below (same connect order)
  when (io.invalidate) {
    vb_array := 0.U
  }

  val s2_dout   = Wire(Vec(nWays, UInt(wordBits.W)))
  val s1_bankid = Wire(Bool())

  for (i <- 0 until nWays) {
    val s1_idx = s1_vidx
    val s1_tag = io.s1_paddr(tagBits+pgUntagBits-1,pgUntagBits)
    val s1_vb = vb_array(Cat(i.U, s1_idx))
    val tag = tag_rdata(i)
    s1_tag_hit(i) := s1_vb && tag === s1_tag
  }
  assert(PopCount(s1_tag_hit) <= 1.U || !s1_valid)

  // SeamlessFetch: next-line (set s+1) hit vector of a line-crossing access, compared with the same physical tag
  val s1_cross        = RegNext(s0_cross, false.B)
  val s1_next_idx     = RegNext(s0_set +% 1.U)
  val s1_ptag         = io.s1_paddr(tagBits+pgUntagBits-1,pgUntagBits)
  val s1_next_tag_hit = VecInit((0 until nWays).map(i =>
    s1_cross && vb_array(Cat(i.U, s1_next_idx)) && tag_rdata_next(i) === s1_ptag))
  // ICacheStreamFill: the next line's bank 0 was not read from a busy way
  val s1_next_hit_ok  = s1_way_busy.map(b => VecInit((0 until nWays).map(i => s1_next_tag_hit(i) && !b(i))))
                          .getOrElse(s1_next_tag_hit)

  val ramDepth = if (refillsToOneBank && nBanks == 2) {
    nSets * refillCycles / 2
  } else {
    nSets * refillCycles
  }

  val dataArrays = if (nBanks == 1) {
    // Use unbanked icache for narrow accesses.
    (0 until nWays).map { x =>
      DescribedSRAM(
        name = s"dataArrayWay_${x}",
        desc = "ICache Data Array",
        size = ramDepth,
        data = UInt((wordBits).W)
      )
    }
  } else {
    // Use two banks, interleaved.
    (0 until nWays).map { x =>
      DescribedSRAM(
        name = s"dataArrayB0Way_${x}",
        desc = "ICache Data Array",
        size = ramDepth,
        data = UInt((wordBits/nBanks).W)
      )} ++
    (0 until nWays).map { x =>
      DescribedSRAM(
        name = s"dataArrayB1Way_${x}",
        desc = "ICache Data Array",
        size = ramDepth,
        data = UInt((wordBits/nBanks).W)
      )}
  }
  if (nBanks == 1) {
    // Use unbanked icache for narrow accesses.
    s1_bankid := 0.U
    for ((dataArray, i) <- dataArrays.zipWithIndex) {
      def row(addr: UInt) = addr(untagBits-1, blockOffBits-log2Ceil(refillCycles))
      val s0_ren = s0_valid

      val wen = (refill_one_beat && !refill_inv) && repl_way === i.U

      val mem_idx = Mux(refill_one_beat, (refill_idx << log2Ceil(refillCycles)) | refill_cnt,
                    row(s0_vaddr))
      when (wen) {
        dataArray.write(mem_idx, tl_out.d.bits.data)
      }
      if (enableICacheDelay)
        s2_dout(i) := dataArray.read(RegNext(mem_idx), RegNext(!wen && s0_ren))
      else
        s2_dout(i) := RegNext(dataArray.read(mem_idx, !wen && s0_ren))
    }
  } else {
    // Use two banks, interleaved.
    val dataArraysB0 = dataArrays.take(nWays)
    val dataArraysB1 = dataArrays.drop(nWays)
    require (nBanks == 2)

    // Bank0 row's id wraps around if Bank1 is the starting bank.
    def b0Row(addr: UInt) =
      if (refillsToOneBank) {
        addr(untagBits-1, blockOffBits-log2Ceil(refillCycles)+1) + bank(addr)
      } else {
        addr(untagBits-1, blockOffBits-log2Ceil(refillCycles)) + bank(addr)
      }
    // Bank1 row's id stays the same regardless of which Bank has the fetch address.
    def b1Row(addr: UInt) =
      if (refillsToOneBank) {
        addr(untagBits-1, blockOffBits-log2Ceil(refillCycles)+1)
      } else {
        addr(untagBits-1, blockOffBits-log2Ceil(refillCycles))
      }
    // TimingS0NextBank (timing): bank 0's row of a fetch that starts in bank 1 (b0Row's increment) is the row of the
    // frontend's precomputed nextBank address (a row is one fetch), so no incrementer follows the s0 select
    val rowLsb = if (refillsToOneBank) blockOffBits-log2Ceil(refillCycles)+1 else blockOffBits-log2Ceil(refillCycles)
    require(!bcp.enableTimingS0NextBank || rowLsb == log2Ceil(fetchBytes), "TimingS0NextBank: an I-cache row must be one fetch")
    val s0_b0row = if (bcp.enableTimingS0NextBank) Mux(bank(s0_vaddr) === 1.U, b1Row(io.req_nb), b1Row(s0_vaddr))
                   else b0Row(s0_vaddr)

    s1_bankid := RegNext(bank(s0_vaddr))

    for (i <- 0 until nWays) {
      val s0_ren = s0_valid
      val wen = (refill_one_beat && !refill_inv)&& repl_way === i.U
      // ICacheStreamFill: only the way being written takes the refill row; the others keep s0's row (s0 reads them)
      val refill_row_sel = if (streamFill) wen else refill_one_beat

      var mem_idx0: UInt = null
      var mem_idx1: UInt = null

      if (refillsToOneBank) {
        // write a refill beat across only one beat.
        mem_idx0 =
          Mux(refill_one_beat, (refill_idx << (log2Ceil(refillCycles)-1)) | (refill_cnt >> 1.U),
          s0_b0row)
        mem_idx1 =
          Mux(refill_one_beat, (refill_idx << (log2Ceil(refillCycles)-1)) | (refill_cnt >> 1.U),
          b1Row(s0_vaddr))

        when (wen && refill_cnt(0) === 0.U) {
          dataArraysB0(i).write(mem_idx0, tl_out.d.bits.data)
        }
        when (wen && refill_cnt(0) === 1.U) {
          dataArraysB1(i).write(mem_idx1, tl_out.d.bits.data)
        }
      } else {
        // write a refill beat across both banks.
        mem_idx0 =
          Mux(refill_row_sel, (refill_idx << log2Ceil(refillCycles)) | refill_cnt,
          s0_b0row)
        mem_idx1 =
          Mux(refill_row_sel, (refill_idx << log2Ceil(refillCycles)) | refill_cnt,
          b1Row(s0_vaddr))

        when (wen) {
          val data = tl_out.d.bits.data
          dataArraysB0(i).write(mem_idx0, data(wordBits/2-1, 0))
          dataArraysB1(i).write(mem_idx1, data(wordBits-1, wordBits/2))
        }
      }
      if (enableICacheDelay) {
        s2_dout(i) := Cat(dataArraysB1(i).read(RegNext(mem_idx1), RegNext(!wen && s0_ren)),
                          dataArraysB0(i).read(RegNext(mem_idx0), RegNext(!wen && s0_ren)))
      } else {
        s2_dout(i) := RegNext(Cat(dataArraysB1(i).read(mem_idx1, !wen && s0_ren),
                                  dataArraysB0(i).read(mem_idx0, !wen && s0_ren)))
      }
    }
  }
  val s2_tag_hit = RegNext(s1_tag_hit)
  val s2_hit_way = OHToUInt(s2_tag_hit)
  // SeamlessFetch: the next line hit; bank 0 (the next line's first bank) then takes that line's way
  val s2_next_tag_hit = RegNext(s1_next_hit_ok)
  // TimingICacheCrossReg: the next-line hit reduction is independent of S2 data and control. Move it before
  // the existing S1->S2 boundary, keeping the same crossing / busy-way decision in the same cycle.
  val s1_cross_ok = s1_cross && s1_valid && s1_next_hit_ok.asUInt.orR
  val s2_cross_ok = if (enableTimingICacheCrossReg) RegNext(s1_cross_ok, false.B)
                    else RegNext(s1_cross && s1_valid, false.B) && s2_next_tag_hit.asUInt.orR
  val s2_resp_cross_ok = if (enableTimingICacheCrossReg) RegNext(s1_hit_ok && s1_cross_ok, false.B)
                         else s2_hit && s2_cross_ok

  // ICache64K8wPLRU: touch the PLRU on every s2 hit and on refill_done (the new line becomes MRU);
  // both can fall in one cycle. ICacheStreamFill: a next-line prefetch fill does not (LRU insertion).
  icache_plru.foreach { plru =>
    val hit_touch  = Wire(Valid(UInt(log2Ceil(nWays).W)))
    hit_touch.valid  := s2_valid && s2_hit
    hit_touch.bits   := s2_hit_way
    val fill_touch = Wire(Valid(UInt(log2Ceil(nWays).W)))
    fill_touch.valid := refill_done && !refill_inv && refill_lru
    fill_touch.bits  := repl_way
    // SeamlessFetch: a successful crossing also touches the next line's way
    val next_touch = Wire(Valid(UInt(log2Ceil(nWays).W)))
    next_touch.valid := s2_valid && s2_hit && s2_cross_ok
    next_touch.bits  := OHToUInt(s2_next_tag_hit)
    plru.access(Seq(RegNext(s1_vidx), refill_idx, RegNext(s1_next_idx)), Seq(hit_touch, fill_touch, next_touch))
  }
  val s2_bankid = RegNext(s1_bankid)
  val s2_way_mux = Mux1H(s2_tag_hit, s2_dout)

  val s2_unbanked_data = s2_way_mux
  val sz = s2_way_mux.getWidth
  // SeamlessFetch: separate way selects per bank; a successful crossing reads bank 0 (the next line's first bank)
  // from the way that holds the next line. Otherwise both banks use the line's own way, as before.
  val s2_b0_sel     = if (enableTimingICacheCrossReg) RegNext(Mux(s1_cross_ok, s1_next_hit_ok, s1_tag_hit))
                       else Mux(s2_cross_ok, s2_next_tag_hit, s2_tag_hit)
  val s2_bank0_data = Mux1H(s2_b0_sel, s2_dout.map(_(sz/2-1,0)))
  val s2_bank1_data = Mux1H(s2_tag_hit, s2_dout.map(_(sz-1,sz/2)))

  val s2_data =
    if (nBanks == 2) {
      Mux(s2_bankid,
        Cat(s2_bank0_data, s2_bank1_data),
        Cat(s2_bank1_data, s2_bank0_data))
    } else {
      s2_unbanked_data
    }

  io.resp.bits.ae := DontCare
  io.resp.bits.replay := DontCare
  tl_out.b.ready := true.B
  tl_out.c.valid := false.B
  tl_out.e.valid := false.B

  if (streamFill) {
    // ICacheStreamFill: the refill engine. Fill buffer b (TileLink source b) holds its line's physical address,
    // virtual set, victim way (fixed at the Get) and kind (demand or next-line prefetch). A message's D beats are
    // contiguous, so edge_out.count still numbers them. io.invalidate marks every in-flight fill invalidated (it then
    // writes no data, tags or valid bits); a buffer allocated in that cycle is not, as with the parent's `invalidated`.
    val lineBits = paddrBits - blockOffBits
    def lineOf(paddr: UInt) = paddr >> blockOffBits
    val fb_valid = RegInit(VecInit(Seq.fill(nFB)(false.B)))
    val fb_pf    = Reg(Vec(nFB, Bool()))
    val fb_inv   = Reg(Vec(nFB, Bool()))
    val fb_line  = Reg(Vec(nFB, UInt(lineBits.W)))
    val fb_vidx  = Reg(Vec(nFB, UInt(idxBits.W)))
    val fb_way   = Reg(Vec(nFB, UInt(log2Up(nWays).W)))
    val fb_free  = VecInit(fb_valid.map(!_))
    val alloc_fb = PriorityEncoder(fb_free)
    def fbHolds(line: UInt) = (0 until nFB).map(b => fb_valid(b) && fb_line(b) === line).reduce(_||_)

    // The line of this cycle's D beat (driven below) and the last completed fill
    val refill_line    = Wire(UInt(lineBits.W))
    val last_done      = RegNext(refill_done, false.B)
    val last_done_line = RegEnable(refill_line, refill_done)

    // s2: a lookup that hits no way misses unless it was a busy hit, the restart buffer answers it, or a fill holds its
    // line. That check also covers a fill completed in the lookup's s1 cycle (s1 read its valid bit before it was set);
    // s0 is blocked in every completion cycle (ICacheFillBypass: not blocked; a completion-cycle lookup reads the new tag
    // through the write-first override and its valid bit at s1), so all later lookups read the new tag and valid bit.
    val s2_line    = RegNext(lineOf(io.s1_paddr))
    val s2_vidx    = RegNext(s1_vidx)
    val s2_busy    = RegNext((s1_tag_hit.asUInt & s1_way_busy.get.asUInt).orR)
    val s2_pending = fbHolds(s2_line) || (last_done && last_done_line === s2_line)

    // Early restart: the restart buffer keeps the beats of the last non-invalidated fill received. A lookup that
    // matches its line at s1 (not in a cycle that starts a new fill there) and whose beats are in at s2 is answered
    // with bytes [a, a + fetchBytes) of the line (a = its bank offset), laid out as s2_data (low bits = low address).
    // ICacheFillBypass: s2_fwd_reg is s2_fwd without the D-beat term; it alone gates the demand Get (s2_miss), so the A
    // channel never depends on D combinationally (a D-bypassed line is held by a fill buffer: s2_pending blocks it anyway)
    val (s2_fwd, s2_fwd_reg, fwd_data) = if (earlyRestart) {
      val rb_valid = RegInit(false.B)
      val rb_line  = Reg(UInt(lineBits.W))
      val rb_data  = Reg(Vec(refillCycles, UInt(wordBits.W)))
      val rb_bv    = Reg(Vec(refillCycles, Bool()))
      val rb_first = refill_one_beat && !refill_inv && refill_cnt === 0.U
      when (refill_one_beat && !refill_inv) {
        for (b <- 0 until refillCycles) {
          when (refill_cnt === b.U) {
            rb_data(b) := tl_out.d.bits.data
            rb_bv(b)   := true.B
          } .elsewhen (rb_first) {
            rb_bv(b)   := false.B
          }
        }
        when (rb_first) {
          rb_valid := true.B
          rb_line  := refill_line
        }
      }
      when (io.invalidate) { rb_valid := false.B }

      val s2_chunk  = RegNext(RegNext(s0_vaddr(blockOffBits-1, log2Ceil(bankBytes))))
      // a fetch from bank c reads banks c and c+1 of the line (c+1 only within it): beats c/nBanks and (c+1)/nBanks
      def chunkIn(bv: Seq[Bool]): Bool = VecInit((0 until numChunks).map { c =>
        ((c / nBanks) +: (if (c + 1 < numChunks) Seq((c + 1) / nBanks) else Nil)).distinct.map(bv(_)).reduce(_&&_)
      })(s2_chunk)
      def fwdOf(beats: Seq[UInt]): UInt = {
        val rb_bytes = Cat(0.U((bankBytes*8).W), VecInit(beats).asUInt) // zero past the line's end (a forward has no cross_ok)
        VecInit((0 until numChunks).map(c => rb_bytes(c*bankBytes*8 + wordBits - 1, c*bankBytes*8)))(s2_chunk)
      }
      if (fillBypass) {
        // ICacheFillBypass: the match is made at s2 against the registered buffer (read before any reallocation in this
        // cycle, so no first-beat exclusion). dBypass: a needed beat may also be the D beat arriving now for a valid,
        // not-invalidated fill buffer holding s2's line (register-only compares; a beat in its Get's own cycle, d_same,
        // has fb_valid = 0 and is not bypassed). A line's beats are contiguous on D, so beat 1 arriving implies beat 0
        // is in the buffer.
        val s2_rb_line = rb_valid && rb_line === s2_line
        val fb_is_s2   = VecInit((0 until nFB).map(b => fb_valid(b) && !fb_inv(b) && fb_line(b) === s2_line)).asUInt
        val d_for_s2   = (if (dBypass) refill_one_beat && (UIntToOH(tl_out.d.bits.source, nFB) & fb_is_s2).orR
                          else false.B)
        val avail_reg  = (0 until refillCycles).map(b => s2_rb_line && rb_bv(b))
        val avail      = (0 until refillCycles).map(b => avail_reg(b) || (d_for_s2 && refill_cnt === b.U))
        val src_data   = (0 until refillCycles).map(b =>
          if (dBypass) Mux(d_for_s2 && refill_cnt === b.U, tl_out.d.bits.data, rb_data(b)) else rb_data(b))
        (s2_valid && !s2_hit && chunkIn(avail), s2_valid && !s2_hit && chunkIn(avail_reg), fwdOf(src_data))
      } else {
        val s2_rb_hit = RegNext(rb_valid && rb_line === lineOf(io.s1_paddr) && !rb_first, false.B)
        val f = s2_valid && !s2_hit && s2_rb_hit && chunkIn(rb_bv)
        (f, f, fwdOf(rb_data))
      }
    } else (false.B, false.B, s2_data)

    val s2_miss = s2_valid && !s2_hit && !s2_busy && !s2_fwd_reg && !s2_pending
    // Demand has priority on A; with no free buffer nothing is sent (the frontend replays)
    val dem_req = s2_miss && !io.s2_kill && fb_free.asUInt.orR

    // Next-line prefetch candidate (nextLinePF): sent while there is no demand Get and >= 2 buffers are free (one stays
    // for demand), to legal cacheable memory only (supportsAcquireB: the L2)
    val cand_valid = RegInit(false.B)
    val cand_line  = Reg(UInt(lineBits.W))
    val cand_vidx  = Reg(UInt(idxBits.W))
    val cand_age   = Reg(UInt(log2Up(pfCandLife).W))

    val a_line = if (nextLinePF) Mux(dem_req, s2_line, cand_line) else s2_line
    val a_vidx = if (nextLinePF) Mux(dem_req, s2_vidx, cand_vidx) else s2_vidx
    val a_addr = Cat(a_line, 0.U(blockOffBits.W))
    val (a_legal, a_get) = edge_out.Get(fromSource = alloc_fb, toAddress = a_addr, lgSize = lgCacheBlockBytes.U)
    val pf_req = (if (nextLinePF) cand_valid && !dem_req && PopCount(fb_free) >= 2.U && a_legal &&
                                  edge_out.manager.supportsAcquireBFast(a_addr, lgCacheBlockBytes.U) else false.B)

    // Victim, fixed at the Get: an invalid way no in-flight fill of the set targets (a fill clears its way's valid
    // bit at its first beat, so it must count as targeted), else the PLRU way unless targeted, else the first
    // untargeted way
    val a_set_vb = VecInit((0 until nWays).map(w => vb_array(Cat(w.U(log2Up(nWays).W), a_vidx)))).asUInt
    val a_tgt    = (0 until nFB).map(b =>
      Mux(fb_valid(b) && fb_vidx(b) === a_vidx, UIntToOH(fb_way(b), nWays), 0.U(nWays.W))).reduce(_|_)
    val a_pref   = icache_plru match {
      case Some(plru) => plru.way(a_vidx)
      case None       => LFSR(16, tl_out.a.fire)(log2Up(nWays)-1, 0)
    }
    val a_free   = ~a_set_vb & ~a_tgt
    val a_way    = Mux(a_free.orR, PriorityEncoder(a_free), Mux(!a_tgt(a_pref), a_pref, PriorityEncoder(~a_tgt)))

    tl_out.a.valid := dem_req || pf_req
    tl_out.a.bits  := a_get
    val a_fire   = tl_out.a.fire
    val dem_fire = a_fire && dem_req

    // D beat of fill buffer d_fb. A beat in its Get's own cycle (a zero-latency manager, see LowLatencyMissPath; a
    // prefetch Get only reaches the L2) takes the allocation's values, as the parent's repl_way does.
    val d_fb   = tl_out.d.bits.source
    val d_same = a_fire && alloc_fb === d_fb
    // A positive negotiated A-to-D latency means every D beat already has registered fill metadata.
    // Keep the same-cycle bypass for zero-latency links; avoid A-fire / demand selection in refill addresses otherwise.
    val d_from_alloc = if (enableTimingICacheCrossReg && edge_out.manager.minLatency > 0) false.B else d_same
    refill_line := Mux(d_from_alloc, a_line, fb_line(d_fb))
    refill_idx  := Mux(d_from_alloc, a_vidx, fb_vidx(d_fb))
    repl_way    := Mux(d_from_alloc, a_way,  fb_way(d_fb))
    refill_inv  := !d_from_alloc && fb_inv(d_fb)
    refill_lru  := Mux(d_from_alloc, dem_req, !fb_pf(d_fb))
    if (enableTimingICacheCrossReg && edge_out.manager.minLatency > 0) {
      assert(!refill_one_beat || fb_valid(d_fb), "TimingICacheCrossReg: D beat preceded registered allocation")
    }
    // the physical page number, as the parent's refill_paddr(tagBits+pgUntagBits-1, pgUntagBits)
    refill_tag  := refill_line(tagBits+pgUntagBits-blockOffBits-1, pgUntagBits-blockOffBits)
    assert(!refill_one_beat || fb_valid(d_fb) || d_same, "ICacheStreamFill: D beat for a free fill buffer")

    when (io.invalidate) { fb_inv.foreach(_ := true.B) }
    when (a_fire) {
      fb_valid(alloc_fb) := true.B
      fb_pf(alloc_fb)    := !dem_req
      fb_inv(alloc_fb)   := false.B
      fb_line(alloc_fb)  := a_line
      fb_vidx(alloc_fb)  := a_vidx
      fb_way(alloc_fb)   := a_way
    }
    when (refill_done) { fb_valid(d_fb) := false.B }
    assert(!a_fire || !fbHolds(a_line), "ICacheStreamFill: a second fill of a line in flight")

    val resp_valid = s2_valid && (s2_hit || s2_fwd)
    io.req.ready := (if (fillBypass) true.B else !refill_done) // ICacheFillBypass: no lookup is dropped at completion
    io.resp.valid := resp_valid
    io.resp.bits.data := (if (earlyRestart) Mux(s2_hit, s2_data, fwd_data) else s2_data)
    io.resp.bits.cross_ok := s2_resp_cross_ok // a forward has the line's own bytes only
    io.perf.acquire := dem_fire
    io.perf.lookups := io.resp.valid || s2_miss

    // Next-line stream. A demand Get for line X, or a response for the stream's next line X (X = s2_line), makes X+1
    // the candidate if it is in X's 4 KiB page, absent from the set, in no buffer and not filled this or the previous
    // cycle. Absence is the parent's next-line compare without the s1_cross gate (the parity-split tag arrays read
    // set X+1 with set X); it used the previous cycle's valid bits and the tags of the cycle before, in which s0 was
    // not blocked, so any fill completed earlier shows in both. Afterwards the candidate is dropped when a buffer takes
    // its line, a fill of it completes, after pfCandLife cycles unsent, or on io.invalidate, so no line is ever filled
    // into two ways of a set.
    if (nextLinePF) {
      val s1_next_present = (0 until nWays).map(i =>
        vb_array(Cat(i.U, s1_next_idx)) && tag_rdata_next(i) === s1_ptag).reduce(_||_)
      val s2_next_present = RegNext(s1_next_present)
      def inPage(line: UInt) = line(pgIdxBits-blockOffBits-1, 0) =/= ((1 << (pgIdxBits-blockOffBits)) - 1).U
      val st_valid = RegInit(false.B)
      val st_line  = Reg(UInt(lineBits.W)) // the stream's next line
      val st_hit   = resp_valid && !io.s2_kill && st_valid && s2_line === st_line
      val nl_trig  = dem_fire || st_hit
      val nl_line  = s2_line + 1.U
      val nl_cand  = nl_trig && inPage(s2_line) && !s2_next_present && !fbHolds(nl_line) &&
                     !(a_fire && a_line === nl_line) && !(refill_done && refill_line === nl_line) &&
                     !(last_done && last_done_line === nl_line)
      when (nl_trig) {
        st_valid := inPage(s2_line)
        st_line  := nl_line
      }
      when (cand_valid) {
        cand_age := cand_age + 1.U
        when (cand_age === (pfCandLife-1).U || (a_fire && a_line === cand_line) ||
              (refill_done && refill_line === cand_line)) {
          cand_valid := false.B
        }
      }
      when (nl_cand) {
        cand_valid := true.B
        cand_line  := nl_line
        cand_vidx  := s2_vidx + 1.U // inside a page the set index has no carry into its virtual bit
        cand_age   := 0.U
      }
      when (io.invalidate) {
        cand_valid := false.B
        st_valid   := false.B
      }
    }
  } else {
    // The parent's refill path: one blocking refill (TileLink source 0); s0 is blocked in every refill beat cycle
    val invalidated = Reg(Bool())
    val refill_valid = RegInit(false.B)
    val refill_fire = tl_out.a.fire
    val s2_miss = s2_valid && !s2_hit && !RegNext(refill_valid)
    val refill_paddr = RegEnable(io.s1_paddr, s1_valid && !(refill_valid || s2_miss))
    val refill_vidx  = RegEnable(s1_vidx,     s1_valid && !(refill_valid || s2_miss))
    refill_tag := refill_paddr(tagBits+pgUntagBits-1,pgUntagBits)
    refill_idx := refill_vidx
    refill_inv := invalidated
    refill_lru := true.B

    io.req.ready := !refill_one_beat

    val repl_way_next = icache_plru match {
      case Some(plru) =>
        // Victim: an invalid way of the set if there is one, else the PLRU way.
        val set_vb = VecInit((0 until nWays).map(w => vb_array(Cat(w.U(log2Ceil(nWays).W), refill_idx)))).asUInt
        Mux(set_vb.andR, plru.way(refill_idx), PriorityEncoder(~set_vb))
      case None => if (isDM) 0.U else LFSR(16, refill_fire)(log2Ceil(nWays)-1,0)
    }
    // The victim is fixed when the Get fires and held for the refill beats, the tag write and the valid bit; in the
    // Get's own cycle (a same-cycle first grant beat, see above) it is used directly.
    repl_way := Mux(refill_fire, repl_way_next, RegEnable(repl_way_next, refill_fire))

    io.resp.bits.cross_ok := s2_cross_ok // SeamlessFetch
    io.resp.bits.data := s2_data
    io.resp.valid := s2_valid && s2_hit

    tl_out.a.valid := s2_miss && !refill_valid && !io.s2_kill
    tl_out.a.bits := edge_out.Get(
      fromSource = 0.U,
      toAddress = (refill_paddr >> blockOffBits) << blockOffBits,
      lgSize = lgCacheBlockBytes.U)._2

    io.perf.acquire := tl_out.a.fire
    io.perf.lookups := io.resp.valid || s2_miss

    when (io.invalidate) { invalidated := true.B } // before the line below, as in the parent
    when (!refill_valid) { invalidated := false.B }
    when (refill_fire) { refill_valid := true.B }
    when (refill_done) { refill_valid := false.B }
  }

  override def toString: String = BoomCoreStringPrefix(
    "==L1-ICache==",
    "Fetch bytes   : " + cacheParams.fetchBytes,
    "Block bytes   : " + (1 << blockOffBits),
    "Row bytes     : " + rowBytes,
    "Word bits     : " + wordBits,
    "Sets          : " + nSets,
    "Ways          : " + nWays,
    "Replacement   : " + (if (enableICachePLRU) "tree-PLRU" else "random"),
    "Refill cycles : " + refillCycles + (if (streamFill) ", " + nFB + " fill buffers (ICacheStreamFill" +
      (if (nextLinePF) ", next-line prefetch" else "") + (if (earlyRestart) ", early restart" else "") +
      (if (fillBypass) ", fill bypass" + (if (dBypass) " + D" else "") else "") + ")" else ""),
    "RAMs          : (" +  wordBits/nBanks + " x " + nSets*refillCycles + ") using " + nBanks + " banks",
    "" + (if (nBanks == 2) "Dual-banked" else "Single-banked"),
    "I-TLB ways    : " + cacheParams.nTLBWays + "\n")
}


