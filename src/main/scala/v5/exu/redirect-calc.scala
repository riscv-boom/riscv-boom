//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

package boom.v5.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v5.common._
import boom.v5.ifu.{FTQBundle, GlobalHistory}

/**
 * TimingRedirectSplit (timing): one mispredict-redirect candidate's (target, global history), formed by `calc`
 * (core.scala's mispredictRedirectLogic) inside its own module instance. In BoomCore, synthesis shared the 135-bit
 * history shifters and the target adders of the two E-cycle candidates, the b1 candidate and the stock b2 redirect
 * behind their selects, so the E-cycle select (the ALU compare) ran through two to three shared shifters / a shared
 * adder into the frontend's ghist registers and the FTQ. With hierarchy kept, each instance computes from its own
 * registered inputs and only the final select follows the compare. Same logic, so the same redirects.
 */
class RedirectCalc(calc: (BrResolutionInfo, UInt, FTQBundle, GlobalHistory) => (UInt, GlobalHistory))
  (implicit p: Parameters) extends BoomModule
{
  val io = IO(new Bundle {
    val b       = Input(new BrResolutionInfo)
    val f_pc    = Input(UInt(vaddrBitsExtended.W))
    val f_entry = Input(new FTQBundle)
    val f_ghist = Input(new GlobalHistory)
    val target  = Output(UInt(vaddrBitsExtended.W))
    val ghist   = Output(new GlobalHistory)
  })

  val (target, ghist) = calc(io.b, io.f_pc, io.f_entry, io.f_ghist)
  io.target := target
  io.ghist  := ghist
}
