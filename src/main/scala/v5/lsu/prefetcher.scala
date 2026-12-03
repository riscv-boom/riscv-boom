//******************************************************************************
// See LICENSE.Berkeley for license details.
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.lsu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.tile._
import freechips.rocketchip.util._
import freechips.rocketchip.rocket._

import boom.v5.common._
import boom.v5.exu.BrResolutionInfo
import boom.v5.util.{IsKilledByBranch, GetNewBrMask, BranchKillableQueue, IsOlder, UpdateBrMask}



abstract class DataPrefetcher(implicit edge: TLEdgeOut, p: Parameters) extends BoomModule()(p)
{
  val io = IO(new Bundle {
    val mshr_avail = Input(Bool())
    val req_val    = Input(Bool())
    val req_addr   = Input(UInt(coreMaxAddrBits.W))
    val req_coh    = Input(new ClientMetadata)

    val prefetch   = Decoupled(new BoomDCacheReq)
  })
}

/**
  * Does not prefetch
  */
class NullPrefetcher(implicit edge: TLEdgeOut, p: Parameters) extends DataPrefetcher
{
  io.prefetch.valid := false.B
  io.prefetch.bits  := DontCare
}

/**
  * Next line prefetcher. Grabs the next line on a cache miss
  */
class NLPrefetcher(implicit edge: TLEdgeOut, p: Parameters) extends DataPrefetcher
{
  val req_valid = RegInit(false.B)
  val req_addr  = Reg(UInt(coreMaxAddrBits.W))
  val req_cmd   = Reg(UInt(M_SZ.W))

  val mshr_req_addr = io.req_addr + cacheBlockBytes.U
  val cacheable = edge.manager.supportsAcquireBSafe(mshr_req_addr, lgCacheBlockBytes.U)
  when (io.req_val && cacheable) {
    req_valid := true.B
    req_addr  := mshr_req_addr
    req_cmd   := Mux(ClientStates.hasWritePermission(io.req_coh.state), M_PFW, M_PFR)
  } .elsewhen (io.prefetch.fire) {
    req_valid := false.B
  }

  io.prefetch.valid            := req_valid && io.mshr_avail
  io.prefetch.bits             := DontCare
  io.prefetch.bits.addr        := req_addr
  io.prefetch.bits.uop         := NullMicroOp
  io.prefetch.bits.uop.mem_cmd := req_cmd
  io.prefetch.bits.data        := DontCare
}

/**
  * L1DStreamFill (struct design, dcache_dtlb): a confirmed-stream engine in front of the parent's next-line slot.
  *
  * Training (sio.train, one physical line per cycle, registered once more here): a demand load that missed the L1D,
  * or that hit a line still marked prefetched (a P-hit, which keeps a stream going once its lines stop missing).
  * Stream table (n entries, fully associative by 4 KiB physical page, pseudo-LRU with invalid entries first), the rules
  * of barf.StreamAheadPrefetcher with o the event's line offset in its page:
  *   1. confirmed, same page, |o - head| <= window: if o is ahead of head in dir, head := o, conf + 1 (saturating at 3),
  *      next := max(next, o + dir) in the stream direction;
  *   2. confirmed, the adjacent page in dir with crossing distance <= window: move there (page, head := o,
  *      next := o + dir), conf kept;
  *   3. unconfirmed, same page, 1 <= |o - head| <= window: dir := sign, conf := 1, head := o, next := o + dir;
  *   4. no match: allocate {page, head = o, dir = none, conf = 0}.
  * Distance: aggressive conf 2 -> nearDistance, conf 3 -> maxDistance; conservative conf 3 -> maxDistance / 2. Eligible:
  * next inside the page and (next - head) * dir <= distance. The most recently trained eligible entry (else the lowest
  * index) loads the one-entry fill register, advancing its next; a non-cacheable line is skipped. The fill register is
  * presented on io.prefetch ahead of the next-line slot (M_PFR, sio.prefetch_fill) while at least minFreeMshrs MSHRs
  * are free, and is dropped and blocked while sio.clear (fence) is high. Accuracy throttle: when used + unused reaches
  * epoch, conservative if 4 * used < total, aggressive if 16 * used >= 7 * total. Reset: aggressive.
  * StreamFillPort: the fill register leaves on sio.fill (the D-cache's private tag probe and the MSHR file's
  * lowest-priority input) under the same gate, and io.prefetch carries only the next-line slot.
  */
class L1DStreamFillPrefetcher(nMSHRs: Int)(implicit edge: TLEdgeOut, p: Parameters) extends DataPrefetcher
{
  val lineBits     = lgCacheBlockBytes
  val offBits      = 12 - lineBits              // line offset within a 4 KiB page
  val nLines       = 1 << offBits
  val nxBits       = offBits + 2                // signed next line: -1 .. nLines
  val lineAddrBits = coreMaxAddrBits - lineBits
  val pageBits     = lineAddrBits - offBits
  val n            = l1dStreamEntries
  val window       = l1dStreamWindow
  val nearDist     = l1dStreamNearDistance
  val maxDist      = l1dStreamMaxDistance
  val consDist     = (maxDist / 2) max nearDist
  require(offBits >= 3 && window < nLines && maxDist < nLines)
  require(l1dStreamMinFreeMshrs >= 1 && l1dStreamMinFreeMshrs < nMSHRs, "L1DStreamFill: minFreeMshrs < nMSHRs")

  val sio = IO(new Bundle {
    val train         = Flipped(Valid(UInt(lineAddrBits.W))) // physical line address
    val free_mshrs    = Input(UInt(log2Ceil(nMSHRs + 1).W))  // MSHRs that can take a primary miss (registered)
    val clear         = Input(Bool())                        // fence: drop and block fills
    val used          = Input(UInt(3.W))                     // P-hits and demand merges into a prefetch MSHR
    val unused        = Input(Bool())                        // a marked line evicted or invalidated
    val prefetch_fill = Output(Bool())                       // io.prefetch presents the stream fill
    // StreamFillPort: the confirmed-stream fill (physical line) for the D-cache's private tag probe
    val fill          = if (enableStreamFillPort) Some(Decoupled(UInt(lineAddrBits.W))) else None
  })

  //-------------------------------------------------------------------------------------------------------------
  // The parent's next-line slot (NLPrefetcher), unchanged
  val nl_valid = RegInit(false.B)
  val nl_addr  = Reg(UInt(coreMaxAddrBits.W))
  val nl_cmd   = Reg(UInt(M_SZ.W))
  val nl_fire  = WireInit(false.B)
  val nl_req_addr  = io.req_addr + cacheBlockBytes.U
  val nl_cacheable = edge.manager.supportsAcquireBSafe(nl_req_addr, lgCacheBlockBytes.U)
  when (io.req_val && nl_cacheable) {
    nl_valid := true.B
    nl_addr  := nl_req_addr
    nl_cmd   := Mux(ClientStates.hasWritePermission(io.req_coh.state), M_PFW, M_PFR)
  } .elsewhen (nl_fire) {
    nl_valid := false.B
  }

  //-------------------------------------------------------------------------------------------------------------
  // Stream table
  val valid = RegInit(VecInit(Seq.fill(n)(false.B)))
  val page  = Reg(Vec(n, UInt(pageBits.W)))
  val head  = Reg(Vec(n, UInt(offBits.W)))
  val dirV  = RegInit(VecInit(Seq.fill(n)(false.B))) // dir != none (confirmed)
  val dirN  = Reg(Vec(n, Bool()))                     // dir == -1
  val conf  = RegInit(VecInit(Seq.fill(n)(0.U(2.W))))
  val next  = Reg(Vec(n, SInt(nxBits.W)))
  val plru  = new PseudoLRU(n)
  val lastTrained = RegInit(0.U(log2Ceil(n).W))

  val aggressive = RegInit(true.B)
  val usedCnt    = RegInit(0.U(8.W))
  val unusedCnt  = RegInit(0.U(8.W))

  def dirS(i: Int): SInt = Mux(dirN(i), (-1).S(2.W), 1.S(2.W))
  def headS(i: Int): SInt = head(i).zext

  //-------------------------------------------------------------------------------------------------------------
  // Issue: the one-entry fill register, loaded from the current table state
  val dist = (0 until n).map { i =>
    Mux(aggressive,
      Mux(conf(i) === 3.U, maxDist.U, Mux(conf(i) === 2.U, nearDist.U, 0.U)),
      Mux(conf(i) === 3.U, consDist.U, 0.U))
  }
  val ahead_n  = (0 until n).map(i => Mux(dirN(i), headS(i) - next(i), next(i) - headS(i)))
  val eligible = VecInit((0 until n).map { i =>
    valid(i) && dirV(i) && next(i) >= 0.S && next(i) < nLines.S(nxBits.W) &&
    dist(i) =/= 0.U && ahead_n(i) <= dist(i).zext
  })
  val fire_oh   = Mux(eligible(lastTrained), UIntToOH(lastTrained, n), PriorityEncoderOH(eligible.asUInt))
  val fire_oh_b = fire_oh.asBools
  val fill_addr_n = Cat(Mux1H(fire_oh_b, page), Mux1H(fire_oh_b, next.map(x => x(offBits - 1, 0))), 0.U(lineBits.W))
  val fill_cacheable = edge.manager.supportsAcquireBSafe(fill_addr_n, lgCacheBlockBytes.U)

  val fill_valid = RegInit(false.B)
  val fill_addr  = Reg(UInt(coreMaxAddrBits.W))
  val fill_fire  = WireInit(false.B)
  val issue = eligible.asUInt.orR && !fill_valid && !sio.clear
  when (sio.clear || fill_fire) { fill_valid := false.B }
  when (issue) {
    fill_valid := fill_cacheable
    fill_addr  := fill_addr_n
  }
  val fired  = (0 until n).map(i => issue && fire_oh_b(i))
  val nextAF = (0 until n).map(i => Mux(fired(i), next(i) + dirS(i), next(i)))

  // Output: the fill first, else the next-line slot
  val fill_ok = fill_valid && sio.free_mshrs >= l1dStreamMinFreeMshrs.U && !sio.clear
  sio.fill match {
    case Some(sf) =>
      // StreamFillPort: the fill leaves on sio.fill (same gate: free MSHRs, no fence) for the D-cache's tag probe;
      // io.prefetch (metaReadArb.in(5)) carries only the next-line slot
      sf.valid                     := fill_ok
      sf.bits                      := fill_addr >> lineBits
      io.prefetch.valid            := nl_valid && io.mshr_avail
      io.prefetch.bits             := DontCare
      io.prefetch.bits.addr        := nl_addr
      io.prefetch.bits.uop         := NullMicroOp
      io.prefetch.bits.uop.mem_cmd := nl_cmd
      io.prefetch.bits.data        := DontCare
      sio.prefetch_fill            := false.B
      fill_fire := sf.fire
      nl_fire   := io.prefetch.fire
    case None =>
      io.prefetch.valid            := fill_ok || (nl_valid && io.mshr_avail)
      io.prefetch.bits             := DontCare
      io.prefetch.bits.addr        := Mux(fill_ok, fill_addr, nl_addr)
      io.prefetch.bits.uop         := NullMicroOp
      io.prefetch.bits.uop.mem_cmd := Mux(fill_ok, M_PFR, nl_cmd)
      io.prefetch.bits.data        := DontCare
      sio.prefetch_fill            := fill_ok
      fill_fire := io.prefetch.fire && fill_ok
      nl_fire   := io.prefetch.fire && !fill_ok
  }

  //-------------------------------------------------------------------------------------------------------------
  // Training on a registered copy of the event
  val s_valid  = RegNext(sio.train.valid, false.B)
  val s_line   = RegEnable(sio.train.bits, sio.train.valid)
  val s_page   = s_line >> offBits
  val s_off    = s_line(offBits - 1, 0)
  val s_pageM1 = s_page - 1.U  // page of an ascending stream that continues into s_page
  val s_pageP1 = s_page + 1.U  // page of a descending stream that continues into s_page

  val absDiff = (0 until n).map(i => Mux(s_off >= head(i), s_off - head(i), head(i) - s_off))
  val moved   = (0 until n).map(i => Mux(dirN(i), s_off < head(i), s_off > head(i))) // ahead of head in dir
  val r1 = (0 until n).map(i => s_valid && valid(i) && dirV(i) && page(i) === s_page && absDiff(i) <= window.U)
  val r2 = (0 until n).map { i =>
    val ascDist  = (nLines.U - head(i)) +& s_off
    val descDist = head(i) +& (nLines.U - s_off)
    s_valid && valid(i) && dirV(i) && Mux(dirN(i),
      page(i) === s_pageP1 && descDist <= window.U,
      page(i) === s_pageM1 && ascDist  <= window.U)
  }
  val r3 = (0 until n).map(i => s_valid && valid(i) && !dirV(i) && page(i) === s_page &&
                                absDiff(i) =/= 0.U && absDiff(i) <= window.U)
  val hits    = VecInit((0 until n).map(i => r1(i) || r2(i) || r3(i)))
  val any_hit = hits.asUInt.orR
  val hit_oh  = PriorityEncoderOH(hits.asUInt).asBools
  val alloc   = s_valid && !any_hit
  val invalid = VecInit(valid.map(!_)).asUInt
  val victim  = Mux(invalid.orR, PriorityEncoder(invalid), plru.way)
  val vic_oh  = UIntToOH(victim, n).asBools

  def satInc(c: UInt): UInt = Mux(c === 3.U, 3.U, c + 1.U)
  def maxS(a: SInt, b: SInt): SInt = Mux(a > b, a, b)
  def minS(a: SInt, b: SInt): SInt = Mux(a < b, a, b)

  for (i <- 0 until n) {
    val o_dir = s_off.zext +& dirS(i)  // o + dir
    next(i) := nextAF(i)
    when (hit_oh(i) && r1(i)) {
      when (moved(i)) {
        head(i) := s_off
        conf(i) := satInc(conf(i))
        next(i) := Mux(dirN(i), minS(nextAF(i), o_dir), maxS(nextAF(i), o_dir))
      }
    } .elsewhen (hit_oh(i) && r2(i)) {
      page(i) := s_page
      head(i) := s_off
      next(i) := o_dir
    } .elsewhen (hit_oh(i) && r3(i)) {
      val neg = s_off < head(i)
      dirV(i) := true.B
      dirN(i) := neg
      conf(i) := 1.U
      head(i) := s_off
      next(i) := s_off.zext +& Mux(neg, (-1).S(2.W), 1.S(2.W))
    }
    when (alloc && vic_oh(i)) {
      valid(i) := true.B
      page(i)  := s_page
      head(i)  := s_off
      dirV(i)  := false.B
      conf(i)  := 0.U
      next(i)  := s_off.zext
    }
  }

  val trained = Mux1H(hit_oh, (0 until n).map(i => (r1(i) && moved(i)) || r2(i) || r3(i)))
  when (any_hit && trained) { lastTrained := OHToUInt(hit_oh) }
  when (any_hit) {
    plru.access(OHToUInt(hit_oh))
  } .elsewhen (alloc) {
    plru.access(victim)
  }

  //-------------------------------------------------------------------------------------------------------------
  // Accuracy throttle (P-hits and late demand merges are used; marked lines cleared unread are unused)
  val used_n   = usedCnt +& sio.used
  val unused_n = unusedCnt +& sio.unused.asUInt
  val total_n  = used_n +& unused_n
  when (total_n >= l1dStreamEpoch.U) {
    when ((used_n << 2) < total_n) {
      aggressive := false.B
    } .elsewhen ((used_n << 4) >= total_n * 7.U) {
      aggressive := true.B
    }
    usedCnt   := 0.U
    unusedCnt := 0.U
  } .otherwise {
    usedCnt   := used_n(7, 0)
    unusedCnt := unused_n(7, 0)
  }
}
