//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// FastMulDiv-R4 integer divider
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// rocket-chip's MulDiv (rocket/Multiplier.scala), copied so BOOM's DivUnit can add a
// zero-quotient early-out; rocket's MulDiv itself is left untouched (Rocket and the
// perf-counter device use it). BOOM instantiates it with mulUnroll = 0 (the pipelined
// multiplier handles MULs), divUnroll = fastDivUnroll (2 = radix-4) and divEarlyOut.
// The ISA results are bit-identical to rocket's; only the cycle count changes.

package boom.v5.exu

import chisel3._
import chisel3.util.{Cat, log2Up, log2Ceil, log2Floor, Log2, Decoupled, Enum, Fill, Valid, Pipe, Mux1H}
import freechips.rocketchip.rocket.{MulDivParams, MultiplierIO, MultiplierReq, DecodeLogic, X, N, Y, DW_32}
import freechips.rocketchip.rocket.ALU._
import freechips.rocketchip.util._

class BoomMulDiv(cfg: MulDivParams, width: Int, zeroQuotientEarlyOut: Boolean = true, nXpr: Int = 32,
                 radix4Digits: Boolean = false, radix4Select: Boolean = false,
                 noBubble: Boolean = false) extends Module {
  private def minDivLatency = (cfg.divUnroll > 0).option(if (cfg.divEarlyOut) 3 else 1 + w/cfg.divUnroll)
  private def minMulLatency = (cfg.mulUnroll > 0).option(if (cfg.mulEarlyOut) 2 else w/cfg.mulUnroll)
  def minLatency: Int = (minDivLatency ++ minMulLatency).min

  val io = IO(new MultiplierIO(width, log2Up(nXpr)))
  // MulDivChain (noBubble): the engine holds no divide (the parent's req.ready); io.req.ready also accepts the next
  // divide in the cycle a response leaves
  val idle = IO(Output(Bool()))
  val w = io.req.bits.in1.getWidth
  val mulw = if (cfg.mulUnroll == 0) w else (w + cfg.mulUnroll - 1) / cfg.mulUnroll * cfg.mulUnroll
  val fastMulW = if (cfg.mulUnroll == 0) false else w/2 > cfg.mulUnroll && w % (2*cfg.mulUnroll) == 0

  val s_ready :: s_neg_inputs :: s_mul :: s_div :: s_dummy :: s_neg_output :: s_done_mul :: s_done_div :: Nil = Enum(8)
  val state = RegInit(s_ready)

  val req = Reg(chiselTypeOf(io.req.bits))
  val count = Reg(UInt(log2Ceil(
    ((cfg.divUnroll != 0).option(w/cfg.divUnroll + 1).toSeq ++
     (cfg.mulUnroll != 0).option(mulw/cfg.mulUnroll)).reduce(_ max _)).W))
  val neg_out = Reg(Bool())
  val isHi = Reg(Bool())
  val resHi = Reg(Bool())
  val divisor = Reg(Bits((w+1).W)) // div only needs w bits
  val remainder = Reg(Bits((2*mulw+2).W)) // div only needs 2*w+1 bits
  // TimingDivR4: 3 * divisor(w-1,0), loaded with the divisor, so each pair of restoring steps is one radix-4 digit
  val r4 = radix4Digits && cfg.divUnroll >= 2
  val divisor3 = Reg(UInt((w+2).W))
  // MulDivChain (noBubble): the divide took the early-out alignment, which also did the always-zero first restoring step,
  // so it ends a cycle early without the 1-bit tail
  val skipTail = RegInit(false.B)
  // MulDivChain (noBubble): the request's and s_neg_inputs' 3 x divisor adders in separate instances. In one module Genus
  // merged them behind an operand select, and with back-to-back acceptance that select is req.fire, which follows the
  // write port's ready (the pipelined units' branch-killed response valids): a 66-bit add then sat after it. Kept apart,
  // req.fire only picks the registered divisor3's input.
  val reqTimes3 = if (noBubble && r4) Some(Module(new BoomDivTimes3(w))) else None
  val negTimes3 = if (noBubble && r4) Some(Module(new BoomDivTimes3(w))) else None

  val mulDecode = List(
    FN_MUL    -> List(Y, N, X, X),
    FN_MULH   -> List(Y, Y, Y, Y),
    FN_MULHU  -> List(Y, Y, N, N),
    FN_MULHSU -> List(Y, Y, Y, N))
  val divDecode = List(
    FN_DIV    -> List(N, N, Y, Y),
    FN_REM    -> List(N, Y, Y, Y),
    FN_DIVU   -> List(N, N, N, N),
    FN_REMU   -> List(N, Y, N, N))
  val cmdMul :: cmdHi :: lhsSigned :: rhsSigned :: Nil =
    DecodeLogic(io.req.bits.fn, List(X, X, X, X),
      (if (cfg.divUnroll != 0) divDecode else Nil) ++ (if (cfg.mulUnroll != 0) mulDecode else Nil)).map(_.asBool)

  require(w == 32 || w == 64)
  require(!radix4Select || (w == 64 && cfg.divUnroll == 4 && radix4Digits),
    "TimingDivR4Select requires the 64-bit four-bit-per-cycle radix-4 divider")
  def halfWidth(req: MultiplierReq) = (w > 32).B && req.dw === DW_32

  def sext(x: Bits, halfW: Bool, signed: Bool) = {
    val sign = signed && Mux(halfW, x(w/2-1), x(w-1))
    val hi = Mux(halfW, Fill(w/2, sign), x(w-1,w/2))
    (Cat(hi, x(w/2-1,0)), sign)
  }
  val (lhs_in, lhs_sign) = sext(io.req.bits.in1, halfWidth(io.req.bits), lhsSigned)
  val (rhs_in, rhs_sign) = sext(io.req.bits.in2, halfWidth(io.req.bits), rhsSigned)

  val subtractor = remainder(2*w,w) - divisor
  reqTimes3.foreach(_.io.x := rhs_in)              // MulDivChain (noBubble): the request's divisor (TimingDivR4)
  negTimes3.foreach(_.io.x := subtractor(w-1,0))   // MulDivChain (noBubble): s_neg_inputs' negated divisor
  val result = Mux(resHi, remainder(2*w, w+1), remainder(w-1, 0))
  val negated_remainder = -result

  if (cfg.divUnroll != 0) when (state === s_neg_inputs) {
    when (remainder(w-1)) { remainder := negated_remainder }
    when (divisor(w-1)) {
      divisor := subtractor
      if (r4) { divisor3 := (if (noBubble) negTimes3.get.io.y else subtractor(w-1,0) +& (subtractor(w-1,0) << 1)) } // TimingDivR4
    }
    state := s_div
  }
  if (cfg.divUnroll != 0) when (state === s_neg_output) {
    remainder := negated_remainder
    state := s_done_div
    resHi := false.B
  }
  if (cfg.mulUnroll != 0) when (state === s_mul) {
    val mulReg = Cat(remainder(2*mulw+1,w+1),remainder(w-1,0))
    val mplierSign = remainder(w)
    val mplier = mulReg(mulw-1,0)
    val accum = mulReg(2*mulw,mulw).asSInt
    val mpcand = divisor.asSInt
    val prod = Cat(mplierSign, mplier(cfg.mulUnroll-1, 0)).asSInt * mpcand + accum
    val nextMulReg = Cat(prod, mplier(mulw-1, cfg.mulUnroll))
    val nextMplierSign = count === (mulw/cfg.mulUnroll-2).U && neg_out

    val eOutMask = ((BigInt(-1) << mulw).S >> (count * cfg.mulUnroll.U)(log2Up(mulw)-1,0))(mulw-1,0)
    val eOut = (cfg.mulEarlyOut).B && count =/= (mulw/cfg.mulUnroll-1).U && count =/= 0.U &&
      !isHi && (mplier & ~eOutMask) === 0.U
    val eOutRes = (mulReg >> (mulw.U - count * cfg.mulUnroll.U)(log2Up(mulw)-1,0))
    val nextMulReg1 = Cat(nextMulReg(2*mulw,mulw), Mux(eOut, eOutRes, nextMulReg)(mulw-1,0))
    remainder := Cat(nextMulReg1 >> w, nextMplierSign, nextMulReg1(w-1,0))

    count := count + 1.U
    when (eOut || count === (mulw/cfg.mulUnroll-1).U) {
      state := s_done_mul
      resHi := isHi
    }
  }
  if (cfg.divUnroll != 0) {
    def restoringStep(rem: UInt, first: Boolean): UInt = {
      // the special case for iteration 0 is to save HW, not for correctness
      val difference = if (first) subtractor else rem(2*w,w) - divisor(w-1,0)
      val less = difference(w)
      Cat(Mux(less, rem(2*w-1,w), difference(w-1,0)), rem(w-1,0), !less)
    }
    // TimingDivR4: two restoring steps as one radix-4 digit. With X = {rem(2w,w), rem(w-1)} (< 4d whenever d > 0), the
    // steps' quotient bits are q = floor(X / d) and the partial remainder X - q*d: three subtractions side by side and
    // a one-hot select (the signs are a thermometer code), instead of a subtraction behind a subtraction. Same state,
    // bit for bit, including d = 0 (every step keeps X: q = 3, remainder X(w-1,0)).
    def radix4Digit(rem: UInt, selectDigit: Boolean): UInt = {
      val x  = Cat(0.U(1.W), rem(2*w, w-1))                 // w+3 bits
      val s1 = x - divisor(w-1,0)
      val s2 = x - Cat(divisor(w-1,0), 0.U(1.W))
      val s3 = x - divisor3
      val n1 = s1(w+2)
      val n2 = s2(w+2)
      val n3 = s3(w+2)
      // TimingDivR4Select: n1 <= n2 <= n3 (also for d = 0). Select the partial
      // remainder and quotient low bit together, using the same two-level muxes.
      // The middle threshold chooses the pair; each pair uses one remaining threshold.
      // Keep the first digit's parent selection ahead of the next subtraction; apply the
      // balanced selector to the final digit immediately before the remainder registers.
      val digitData = if (selectDigit)
        Mux(n2, Mux(n1, Cat(x(w-1,0), false.B), Cat(s1(w-1,0), true.B)),
                Mux(n3, Cat(s2(w-1,0), false.B), Cat(s3(w-1,0), true.B)))
      else Cat(Mux1H(Seq(n1 -> x(w-1,0), (!n1 && n2) -> s1(w-1,0), (!n2 && n3) -> s2(w-1,0), !n3 -> s3(w-1,0))),
               (!n1 && n2) || !n3)
      Cat(digitData(w,1), rem(w-2,0), !n2, digitData(0))
    }
    val unrolls: Seq[UInt] = if (!r4) {
      ((0 until cfg.divUnroll) scanLeft remainder) { case (rem, i) => restoringStep(rem, i == 0) }.tail
    } else {
      // unrolls(i) is the state after i+1 steps: odd i from a radix-4 digit, even i one restoring step further
      (0 until cfg.divUnroll).foldLeft(Seq[UInt]()) { case (acc, i) =>
        acc :+ (if (i == 0) restoringStep(remainder, true)
                else if (i % 2 == 1) radix4Digit(if (i == 1) remainder else acc(i-2), radix4Select && i > 1)
                else restoringStep(acc(i-1), false))
      }
    }

    when (state === s_div) {
      remainder := unrolls.last
      // MulDivChain (noBubble): after an early-out alignment (skipTail) the divide's 64 real steps end with count
      // w/divUnroll - 1 (4 steps, no tail); otherwise as the parent (the count-0 digit cycle's first step is rocket's
      // always-zero step 0, and the 1-bit tail ends it at count w/divUnroll)
      val lastCount = if (noBubble) Mux(skipTail, (w/cfg.divUnroll - 1).U, (w/cfg.divUnroll).U) else (w/cfg.divUnroll).U
      when (count === lastCount) {
        state := Mux(neg_out, s_neg_output, s_done_div)
        resHi := isHi
        if (w % cfg.divUnroll < cfg.divUnroll - 1) {
          if (noBubble) { when (!skipTail) { remainder := unrolls(w % cfg.divUnroll) } }
          else remainder := unrolls(w % cfg.divUnroll)
        }
      }
      count := count + 1.U

      val divby0 = count === 0.U && !subtractor(w)
      if (cfg.divEarlyOut) {
        val align = 1 << log2Floor(cfg.divUnroll max cfg.divEarlyOutGranularity)
        val alignMask = ~((align-1).U(log2Ceil(w).W))
        val divisorMSB = Log2(divisor(w-1,0), w) & alignMask
        val dividendMSB = Log2(remainder(w-1,0), w) | ~alignMask
        val eOutPos = ~(dividendMSB - divisorMSB)
        val eOut = count === 0.U && !divby0 && eOutPos >= align.U
        when (eOut) {
          // MulDivChain (noBubble): one more wired bit -- rocket's step 0, whose quotient bit is 0 for a non-zero divisor
          // (it lands in remainder bit w, never read nor compared). eOutPos is at most the quotient's leading-zero count
          // (dividend MSB rounded up, divisor MSB rounded down), so shifting step 0 plus eOutPos real zero steps is exact.
          remainder := (if (noBubble) (remainder(w-1,0) << eOutPos) << 1 else remainder(w-1,0) << eOutPos)
          count := eOutPos >> log2Floor(cfg.divUnroll)
          if (noBubble) { skipTail := true.B }
        }
      }
      if (zeroQuotientEarlyOut) {
        // FastMulDiv-R4 zero-quotient exit: |dividend| < |divisor| means quotient 0 and remainder =
        // dividend (rocket's early-out position wraps in this case and skips almost nothing).
        // s_neg_inputs has already made both operands non-negative; s_neg_output restores the sign of a
        // REM result (a zero quotient needs none). These connections come last, so they win.
        val zeroQ = count === 0.U && !divby0 &&
                    (Log2(remainder(w-1,0), w) < Log2(divisor(w-1,0), w))
        when (zeroQ) {
          remainder := Cat(remainder(w-1,0), 0.U((w+1).W))
          state := Mux(neg_out && isHi, s_neg_output, s_done_div)
          resHi := isHi
        }
      }
      when (divby0 && !isHi) { neg_out := false.B }
    }
  }
  when (io.resp.fire || io.kill) {
    state := s_ready
  }
  when (io.req.fire) {
    if (noBubble) { skipTail := false.B }
    state := Mux(cmdMul, s_mul, Mux(lhs_sign || rhs_sign, s_neg_inputs, s_div))
    isHi := cmdHi
    resHi := false.B
    count := (if (fastMulW) Mux[UInt](cmdMul && halfWidth(io.req.bits), (w/cfg.mulUnroll/2).U, 0.U) else 0.U)
    neg_out := Mux(cmdHi, lhs_sign, lhs_sign =/= rhs_sign)
    divisor := Cat(rhs_sign, rhs_in)
    if (r4) { divisor3 := (if (noBubble) reqTimes3.get.io.y else rhs_in +& (rhs_in << 1)) } // TimingDivR4 (a negative divisor reloads it in s_neg_inputs)
    remainder := lhs_in
    req := io.req.bits
  }

  val outMul = (state & (s_done_mul ^ s_done_div)) === (s_done_mul & ~s_done_div)
  val loOut = Mux(fastMulW.B && halfWidth(req) && outMul, result(w-1,w/2), result(w/2-1,0))
  val hiOut = Mux(halfWidth(req), Fill(w/2, loOut(w/2-1)), result(w-1,w/2))
  io.resp.bits.tag := req.tag

  io.resp.bits.data := Cat(hiOut, loOut)
  io.resp.bits.full_data := Cat(remainder(2*w, w+1), remainder(w-1, 0))
  io.resp.valid := (state === s_done_mul || state === s_done_div)
  // MulDivChain (noBubble): a waiting divide enters in the cycle the response leaves (the resp.fire / req.fire blocks
  // above: req.fire's state wins; the response reads req / resHi / remainder before they load)
  io.req.ready := state === s_ready || (noBubble.B && state === s_done_div && io.resp.ready)
  idle := state === s_ready
}

/** MulDivChain (noBubble): 3 x a w-bit value, w+2 bits (TimingDivR4's divisor3), as its own instance so that synthesis,
 *  which keeps the hierarchy, cannot share it with the other 3 x adder behind a late select. */
class BoomDivTimes3(w: Int) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(w.W))
    val y = Output(UInt((w+2).W))
  })
  io.y := io.x +& (io.x << 1)
}
