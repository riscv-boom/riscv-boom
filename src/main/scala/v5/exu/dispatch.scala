//******************************************************************************
// Copyright (c) 2012 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// BOOM Instruction Dispatcher
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------


package boom.v5.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v5.common._
import boom.v5.util._

class DispatchIO(implicit p: Parameters) extends BoomBundle
{
  // incoming microops from rename2
  val ren_uops = Vec(coreWidth, Flipped(DecoupledIO(new MicroOp)))

  // outgoing microops to issue queues
  // N issues each accept up to dispatchWidth uops
  // dispatchWidth may vary between issue queues
  val dis_uops = MixedVec(issueParams.map(ip=>Vec(ip.dispatchWidth, DecoupledIO(new MicroOp))))

  // DispatchPack (RankAdmit): the pre-hazard rename-2 valids, so readiness never depends on dis_fire
  // (BasicDispatcher and CompactingDispatcher ignore them)
  val ren_candidate_valids = Input(Vec(coreWidth, Bool()))
}

abstract class Dispatcher(implicit p: Parameters) extends BoomModule
{
  val io = IO(new DispatchIO)
}

/**
 * This Dispatcher assumes worst case, all dispatched uops go to 1 issue queue
 * This is equivalent to BOOMv2 behavior
 */
class BasicDispatcher(implicit p: Parameters) extends Dispatcher
{
  issueParams.map(ip=>require(ip.dispatchWidth == coreWidth))

  val ren_readys = io.dis_uops.map(d=>VecInit(d.map(_.ready)).asUInt).reduce(_&_)

  for (w <- 0 until coreWidth) {
    io.ren_uops(w).ready := ren_readys(w)
  }

  for {i <- 0 until issueParams.size
       w <- 0 until coreWidth} {
    val issueParam = issueParams(i)
    val dis        = io.dis_uops(i)

    dis(w).valid := io.ren_uops(w).valid && ((io.ren_uops(w).bits.iq_type & issueParam.iqType.U) =/= 0.U)
    dis(w).bits  := io.ren_uops(w).bits
  }
}

/** DispatchPack (RankAdmit): lane w is admitted when every issue queue it uses has more free entries than the
 *  number of valid earlier lanes of the group that use that queue. Port w = lane w (as BasicDispatcher):
 *  IssueUnitCollapsing shifts a valid port past invalid lower ports, so port w needs rank+1 free entries, not w+1.
 *  Dispatch stays an in-order prefix (dis_stalls), so the earlier valid lanes of a firing lane all fire with it.
 *  Uops issued in their dispatch cycle (FastIssue), exceptions and fences still take a rank, as they take a credit
 *  today. Port w can be valid while its own ready(w) is low: only ready(rank) is required. */
class RankAdmitDispatcher(implicit p: Parameters) extends Dispatcher
{
  issueParams.foreach(ip => require(ip.dispatchWidth == coreWidth))

  val lane_ok = issueParams.zipWithIndex.map { case (ip, q) =>
    val uses  = io.ren_uops.map(u => (u.bits.iq_type & ip.iqType.U) =/= 0.U)
    val cands = (0 until coreWidth).map(w => io.ren_candidate_valids(w) && uses(w))
    val port_ready = VecInit(io.dis_uops(q).map(_.ready)) // RegNext(num_available > k) per port k
    VecInit((0 until coreWidth).map { w =>
      val rank = if (w == 0) 0.U else PopCount(cands.take(w))
      !uses(w) || port_ready(rank)
    })
  }

  for (w <- 0 until coreWidth) {
    io.ren_uops(w).ready := lane_ok.map(_(w)).reduce(_ && _)
  }

  for {q <- issueParams.indices
       w <- 0 until coreWidth} {
    io.dis_uops(q)(w).valid := io.ren_uops(w).valid && ((io.ren_uops(w).bits.iq_type & issueParams(q).iqType.U) =/= 0.U)
    io.dis_uops(q)(w).bits  := io.ren_uops(w).bits
  }
}

/**
 *  Tries to dispatch as many uops as it can to issue queues,
 *  which may accept fewer than coreWidth per cycle.
 *  When dispatchWidth == coreWidth, its behavior differs
 *  from the BasicDispatcher in that it will only stall dispatch when
 *  an issue queue required by a uop is full.
 */
class CompactingDispatcher(implicit p: Parameters) extends Dispatcher
{
  issueParams.map(ip => require(ip.dispatchWidth >= ip.issueWidth))

  val ren_readys = Wire(Vec(issueParams.size, Vec(coreWidth, Bool())))

  for (((ip, dis), rdy) <- issueParams zip io.dis_uops zip ren_readys) {
    val ren = Wire(Vec(coreWidth, Decoupled(new MicroOp)))
    ren <> io.ren_uops

    val uses_iq = ren map (u => (u.bits.iq_type & ip.iqType.U).orR)

    // Only request an issue slot if the uop needs to enter that queue.
    (ren zip io.ren_uops zip uses_iq) foreach {case ((u,v),q) =>
      u.valid := v.valid && q}

    val compactor = Module(new Compactor(coreWidth, ip.dispatchWidth, new MicroOp))
    compactor.io.in  <> ren
    dis <> compactor.io.out

    // The queue is considered ready if the uop doesn't use it.
    rdy := ren zip uses_iq map {case (u,q) => u.ready || !q}
  }

  (ren_readys.reduce((r,i) =>
      VecInit(r zip i map {case (r,i) =>
        r && i})) zip io.ren_uops) foreach {case (r,u) =>
          u.ready := r}
}
