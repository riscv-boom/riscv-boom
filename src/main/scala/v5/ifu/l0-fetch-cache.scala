//******************************************************************************
// Copyright (c) 2017 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// L0 Fetch Cache (L0FetchCache, struct design, fetch)
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.ifu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.util.{SetAssocLRU}

import boom.v5.common._
import boom.v5.util.{BoomCoreStringPrefix}

/**
 * A small virtually tagged instruction store, looked up in parallel with the L1I. Two arrays hold the even and the odd
 * 16 B banks (bank address b = vaddr >> log2(bankBytes): array b(0), row (b >> 1) mod sets, tag the bits above plus the
 * privilege mode), so a fetch's bank(pc) and bank(pc)+1 are always in different arrays and each array is read once per
 * cycle. Data is read at s0 (SRAM, one write port), tags and valid bits are flops compared at s1: hit when bank(pc)
 * hits and (unless the packet is single-bank) bank(pc)+1 does; data has bank(pc) in the low half, as ICacheResp.data.
 * A lookup whose s0 read an array row that a fill wrote in the same cycle does not hit in that array. Fills come from
 * L1I responses: each valid bank goes into its array (nothing is written when the bank is present; else an invalid way
 * or the LRU way). True LRU per set, touched by hits and fills. flush (fence.i / sfence.vma) clears every valid bit and
 * blocks fills for two more cycles (responses of accesses made before the flush).
 */
class L0FetchCache(implicit p: Parameters) extends BoomModule()(p)
  with HasBoomFrontendParameters
{
  // Named l0* because HasBoomFrontendParameters (HasL1ICacheParameters) already defines the I-cache's nSets, nWays,
  // idxBits, tagBits and wayBits
  val l0Sets    = l0FetchSets
  val l0Ways    = l0FetchWays
  require(nBanks == 2 && isPow2(l0Sets) && l0Ways >= 2, "L0FetchCache: two banks per packet, power-of-two sets")
  val bankOff   = log2Ceil(bankBytes)
  val l0IdxBits = log2Ceil(l0Sets)
  val l0TagBits = vaddrBitsExtended - bankOff - 1 - l0IdxBits
  val bankBits  = bankBytes * 8
  val l0WayBits = log2Ceil(l0Ways)

  val io = IO(new Bundle {
    val s0_valid  = Input(Bool())
    val s0_vaddr  = Input(UInt(vaddrBitsExtended.W))
    val s0_nb     = Input(UInt(vaddrBitsExtended.W))  // TimingS0NextBank: nextBank(s0_vaddr), precomputed (read with the flag)
    val s1_single = Input(Bool())                     // the s1 packet needs only bank(pc) (mayNotBeDualBanked)
    val s1_prv    = Input(UInt(2.W))
    val hit       = Output(Bool())
    val data      = Output(UInt((2*bankBits).W))
    val fill      = Input(Valid(new Bundle {
      val vaddr      = UInt(vaddrBitsExtended.W)
      val data       = UInt((2*bankBits).W)           // bank(vaddr) in the low half
      val bank_valid = Vec(2, Bool())                 // bank(vaddr), bank(vaddr)+1
      val prv        = UInt(2.W)
    }))
    val flush     = Input(Bool())
  })

  def bankAddr(va: UInt): UInt = va >> bankOff
  def rowOf(b: UInt): UInt     = (b >> 1)(l0IdxBits-1, 0)
  def tagOf(b: UInt, prv: UInt): UInt = Cat((b >> (1 + l0IdxBits))(l0TagBits-1, 0), prv)

  val tags  = Seq.fill(2)(Reg(Vec(l0Sets, Vec(l0Ways, UInt((l0TagBits+2).W)))))
  val vbits = Seq.fill(2)(RegInit(VecInit(Seq.fill(l0Sets)(VecInit(Seq.fill(l0Ways)(false.B))))))
  val datas = Seq.fill(2)(SyncReadMem(l0Sets, Vec(l0Ways, UInt(bankBits.W))))
  val lru   = Seq.fill(2)(new SetAssocLRU(l0Sets, l0Ways, "lru"))

  // ---- s0: array a reads the bank of {b0, b0+1} with parity a
  val s0_b  = bankAddr(io.s0_vaddr)
  // TimingS0NextBank (timing): b + 1 is b with bit 0 set when b is even (no carry), else the frontend's precomputed
  // nextBank of the fetch address, so no incrementer follows the frontend's s0 select into the s1 bank registers
  val s0_b1 = if (enableTimingS0NextBank) Mux(s0_b(0), bankAddr(io.s0_nb), s0_b | 1.U) else s0_b + 1.U
  val s0_rb = (0 until 2).map(a => Mux(s0_b(0) === a.U, s0_b, s0_b1))
  val s1_rdata = (0 until 2).map(a => datas(a).read(rowOf(s0_rb(a)), io.s0_valid))

  // ---- fills: array a takes the bank of {f_b, f_b+1} with parity a
  val flush_hold = RegNext(io.flush, false.B) || RegNext(RegNext(io.flush, false.B), false.B)
  val fill_ok    = io.fill.valid && !io.flush && !flush_hold
  val f_b        = bankAddr(io.fill.bits.vaddr)
  val f_b1       = f_b + 1.U
  val f_isb0     = (0 until 2).map(a => f_b(0) === a.U)
  val f_bank     = (0 until 2).map(a => Mux(f_isb0(a), f_b, f_b1))
  val f_row      = f_bank.map(rowOf(_))
  val f_tag      = f_bank.map(b => tagOf(b, io.fill.bits.prv))
  val f_data     = (0 until 2).map(a => Mux(f_isb0(a), io.fill.bits.data(bankBits-1, 0),
                                                       io.fill.bits.data(2*bankBits-1, bankBits)))
  val f_en       = (0 until 2).map(a => fill_ok && Mux(f_isb0(a), io.fill.bits.bank_valid(0), io.fill.bits.bank_valid(1)))
  val f_present  = (0 until 2).map(a => VecInit((0 until l0Ways).map(w =>
                     vbits(a)(f_row(a))(w) && tags(a)(f_row(a))(w) === f_tag(a))))
  val f_way      = (0 until 2).map { a =>
    val inv = ~vbits(a)(f_row(a)).asUInt
    Mux(f_present(a).asUInt.orR, OHToUInt(f_present(a)),
      Mux(inv.orR, PriorityEncoder(inv), lru(a).way(f_row(a))))
  }
  val f_wr       = (0 until 2).map(a => f_en(a) && !f_present(a).asUInt.orR)
  for (a <- 0 until 2) {
    when (f_wr(a)) {
      datas(a).write(f_row(a), VecInit(Seq.fill(l0Ways)(f_data(a))), (0 until l0Ways).map(w => f_way(a) === w.U))
      tags(a)(f_row(a))(f_way(a))  := f_tag(a)
      vbits(a)(f_row(a))(f_way(a)) := true.B
    }
  }
  when (io.flush) {
    vbits.foreach(_.foreach(_.foreach(_ := false.B)))
  }

  // ---- s1: compare (flop tags and valid bits; a row written in the s0 cycle does not hit in that array)
  val s1_valid = RegNext(io.s0_valid, false.B)
  val s1_b     = RegNext(s0_b)
  val s1_rb    = s0_rb.map(b => RegNext(b))
  val s1_coll  = (0 until 2).map(a => RegNext(f_wr(a) && f_row(a) === rowOf(s0_rb(a)), false.B))
  val s1_hitw  = (0 until 2).map { a =>
    val row = rowOf(s1_rb(a))
    val tag = tagOf(s1_rb(a), io.s1_prv)
    VecInit((0 until l0Ways).map(w => vbits(a)(row)(w) && tags(a)(row)(w) === tag && !s1_coll(a)))
  }
  val s1_hitA  = s1_hitw.map(_.asUInt.orR)
  val s1_b0a   = s1_b(0)                                    // the array holding bank(pc)
  val hit_b0   = Mux(s1_b0a, s1_hitA(1), s1_hitA(0))
  val hit_b1   = Mux(s1_b0a, s1_hitA(0), s1_hitA(1))
  io.hit      := s1_valid && hit_b0 && (hit_b1 || io.s1_single)
  val s1_d     = (0 until 2).map(a => Mux1H(s1_hitw(a), s1_rdata(a)))
  io.data     := Mux(s1_b0a, Cat(s1_d(0), s1_d(1)), Cat(s1_d(1), s1_d(0)))

  // ---- LRU: touched by the arrays a hit used and by fills (a present bank counts as an access)
  for (a <- 0 until 2) {
    val used       = Mux(s1_b0a === a.U, true.B, !io.s1_single)
    val hit_touch  = Wire(Valid(UInt(l0WayBits.W)))
    hit_touch.valid := io.hit && used
    hit_touch.bits  := OHToUInt(s1_hitw(a))
    val fill_touch = Wire(Valid(UInt(l0WayBits.W)))
    fill_touch.valid := f_en(a)
    fill_touch.bits  := f_way(a)
    lru(a).access(Seq(rowOf(s1_rb(a)), f_row(a)), Seq(hit_touch, fill_touch))
  }

  override def toString: String = BoomCoreStringPrefix(
    "==L0 Fetch Cache==",
    "Arrays        : 2 (even / odd " + bankBytes + " B banks)",
    "Sets x ways   : " + l0Sets + " x " + l0Ways + " (true LRU)",
    "Capacity      : " + (2 * l0Sets * l0Ways * bankBytes) + " B\n")
}
