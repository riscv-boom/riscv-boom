//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// FastMulDiv-R4 pipelined multiplier
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// rocket-chip's PipelinedMultiplier (rocket/Multiplier.scala) without its input register.
// BOOM's exe_reg already registers the operands, so rocket's input Pipe was a dead latch cycle.
// The product is computed from the execute-cycle (E) operands and leaves after `latency` output
// registers (the multiply logic retimes across them), so the total latency still equals the
// PipelinedMulUnit's numStages and its valid/uop pipeline stays aligned.

package boom.v5.exu

import chisel3._
import chisel3.util.{Cat, Pipe, Valid, log2Ceil}
import freechips.rocketchip.rocket.{MultiplierReq, MultiplierResp, DecodeLogic, X, N, Y, DW_32}
import freechips.rocketchip.rocket.ALU._
import freechips.rocketchip.util._

class BoomPipelinedMultiplier(width: Int, latency: Int, nXpr: Int = 32) extends Module {
  require(latency >= 1)
  val io = IO(new Bundle {
    val req = Flipped(Valid(new MultiplierReq(width, log2Ceil(nXpr))))
    val resp = Valid(new MultiplierResp(width, log2Ceil(nXpr)))
    // MulDivChain (mulUse2): the product in E+1, from the first of the `latency` output registers (the multiply is
    // computed in E from exe_reg's operands), for the register-read bypass of a dependent issued 2 cycles after the MUL
    val e1_data = Output(UInt(width.W))
  })

  val in = io.req

  val decode = List(
    FN_MUL    -> List(N, X, X),
    FN_MULH   -> List(Y, Y, Y),
    FN_MULHU  -> List(Y, N, N),
    FN_MULHSU -> List(Y, Y, N))
  val cmdHi :: lhsSigned :: rhsSigned :: Nil =
    DecodeLogic(in.bits.fn, List(X, X, X), decode).map(_.asBool)
  val cmdHalf = (width > 32).B && in.bits.dw === DW_32

  val lhs = Cat(lhsSigned && in.bits.in1(width-1), in.bits.in1).asSInt
  val rhs = Cat(rhsSigned && in.bits.in2(width-1), in.bits.in2).asSInt
  val prod = lhs * rhs
  val muxed = Mux(cmdHi, prod(2*width-1, width), Mux(cmdHalf, prod(width/2-1, 0).sextTo(width), prod(width-1, 0)))

  val resp = Pipe(in, latency)
  io.resp.valid := resp.valid
  io.resp.bits.tag := resp.bits.tag
  // the same `latency` registers as Pipe(in.valid, muxed, latency), with the first one's output tapped (e1_data)
  val data1 = Pipe(in.valid, muxed, 1)
  io.e1_data := data1.bits
  io.resp.bits.data := Pipe(data1, latency - 1).bits
  io.resp.bits.full_data := Pipe(in.valid, prod, latency).bits.asUInt
}
