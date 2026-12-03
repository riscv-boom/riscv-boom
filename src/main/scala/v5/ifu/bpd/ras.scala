//******************************************************************************
// Copyright (c) 2017 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

package boom.v5.ifu

import chisel3._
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
import boom.v5.exu.{CommitExceptionSignals, BranchDecode, BrUpdateInfo}
import boom.v5.util._

// EarlyPredict: a speculative push of a call's return address into the early RAS copy
class BoomRASWrite(implicit p: Parameters) extends BoomBundle()(p)
{
  val idx  = UInt(log2Ceil(nRasEntries).W)
  val addr = UInt(vaddrBitsExtended.W)
}

class BoomRAS(implicit p: Parameters) extends BoomModule()(p)
{
  // Tage8RasCkpt: K = numRasCkptEntries entries (the top and K-1 below it) are read with the top at f3, checkpointed
  // per FTQ entry, and all restored on a redirect; a mispredicted call also rewrites its own push (repair_idx + 1).
  // K = 1 is the parent's top-only repair.
  val K = numRasCkptEntries
  val io = IO(new Bundle {
    val read_idx   = Input(UInt(log2Ceil(nRasEntries).W))
    val read_addr  = Output(UInt(vaddrBitsExtended.W))
    val read_ckpt  = Output(Vec((K-1) max 1, UInt(vaddrBitsExtended.W))) // ras[read_idx - k] in entry k-1, k = 1..K-1

    val write_valid = Input(Bool())
    val write_idx   = Input(UInt(log2Ceil(nRasEntries).W))
    val write_addr  = Input(UInt(vaddrBitsExtended.W))

    // Tage8RasCkpt: redirect repair (has priority over the f3 push port above)
    val repair_valid      = Input(Bool())
    val repair_idx        = Input(UInt(log2Ceil(nRasEntries).W))
    val repair_addrs      = Input(Vec(K, UInt(vaddrBitsExtended.W))) // entry k -> ras[repair_idx - k]
    val repair_call_valid = Input(Bool())
    val repair_call_addr  = Input(UInt(vaddrBitsExtended.W))         // -> ras[repair_idx + 1]

    // EarlyPredict (enableEarlyRAS): the f1/f2 return predictions read an early copy of the RAS (combinational
    // reads); f1/f2 call pushes (spec_write) write only that copy, never the f3 RAS below.
    val f1_read_idx  = Input(UInt(log2Ceil(nRasEntries).W))
    val f1_read_addr = Output(UInt(vaddrBitsExtended.W))
    val f2_read_idx  = Input(UInt(log2Ceil(nRasEntries).W))
    val f2_read_addr = Output(UInt(vaddrBitsExtended.W))
    val spec_write   = Input(Vec(2, Valid(new BoomRASWrite)))
  })
  val ras = Reg(Vec(nRasEntries, UInt(vaddrBitsExtended.W)))

  // RAS index arithmetic wraps mod nRasEntries
  def idxSub(i: UInt, k: Int): UInt = {
    val kk = k % nRasEntries
    if (kk == 0) i else Mux(i >= kk.U, i - kk.U, i + (nRasEntries - kk).U)(log2Ceil(nRasEntries)-1, 0)
  }

  // Every write of this cycle (push, or the repair's K + 1 writes), for the registered read's same-cycle bypass
  val push_valid = io.write_valid && !io.repair_valid
  val writes: Seq[(Bool, UInt, UInt)] =
    Seq((push_valid, io.write_idx, io.write_addr)) ++
    (0 until K).map(k => (io.repair_valid, idxSub(io.repair_idx, k), io.repair_addrs(k))) ++
    Seq((io.repair_valid && io.repair_call_valid, WrapInc(io.repair_idx, nRasEntries), io.repair_call_addr))
  def readBypassed(ri: UInt): UInt = {
    val hits = writes.map { case (v, i, _) => v && i === ri }
    Mux(RegNext(hits.reduce(_||_)), RegNext(PriorityMux(hits, writes.map(_._3))), RegNext(ras(ri)))
  }

  io.read_ckpt := DontCare
  if (enableRasReadF3) {
    // TimingRasReadF3: io.read_idx is the F3 packet's registered read index (frontend.scala), read combinationally in
    // F3. The array then holds every write up to last cycle, which is what the registered read of last cycle's index
    // plus its same-cycle write bypass returned; the F3-enqueue mux (late through L0RegEntry's l0_mis) leaves the read.
    io.read_addr := ras(io.read_idx)
    for (k <- 1 until K) {
      io.read_ckpt(k-1) := ras(idxSub(io.read_idx, k))
    }
  } else {
    io.read_addr := readBypassed(io.read_idx)
    for (k <- 1 until K) {
      io.read_ckpt(k-1) := readBypassed(idxSub(io.read_idx, k))
    }
  }

  if (enableEarlyRAS) {
    // EarlyPredict: every f3 RAS write is mirrored into the early copy, last, so it has priority over the f1
    // (spec_write(0)) and f2 (spec_write(1)) pushes of the same cycle. Merge with Tage8RasCkpt: the f3 writes are
    // `writes` above (the f3 push, or a redirect repair's K checkpointed entries and the mispredicted call's push).
    val early_ras = Reg(Vec(nRasEntries, UInt(vaddrBitsExtended.W)))
    io.f1_read_addr := early_ras(io.f1_read_idx)
    io.f2_read_addr := early_ras(io.f2_read_idx)
    if (enableTimingRasPushLast) {
      // TimingRasPushLast (timing): the f1 push (spec_write(0), whose valid follows the late f1 call prediction) is each
      // entry's last select. The writes that win over it (the f3 writes, the last one first, then the f2 push) give the
      // entry an early hit and data; the f1 push takes the entry only when none of them does. Same priority as below.
      val sw0 = io.spec_write(0)
      val sw1 = io.spec_write(1)
      for (e <- 0 until nRasEntries) {
        val oth     = writes.reverse.map { case (v, i, a) => (v && i === e.U, a) } :+
                      ((sw1.valid && sw1.bits.idx === e.U, sw1.bits.addr))
        val othHit  = oth.map(_._1).reduce(_||_)
        val othData = PriorityMux(oth.map(_._1), oth.map(_._2))
        when (sw0.valid && sw0.bits.idx === e.U && !othHit) {
          early_ras(e) := sw0.bits.addr
        } .elsewhen (othHit) {
          early_ras(e) := othData
        }
      }
    } else {
      for (i <- 0 until 2) {
        when (io.spec_write(i).valid) {
          early_ras(io.spec_write(i).bits.idx) := io.spec_write(i).bits.addr
        }
      }
      for ((v, i, a) <- writes) {
        when (v) {
          early_ras(i) := a
        }
      }
    }
  } else {
    io.f1_read_addr := DontCare
    io.f2_read_addr := DontCare
  }

  when (push_valid) {
    ras(io.write_idx) := io.write_addr
  }
  when (io.repair_valid) {
    for (k <- 0 until K) {
      ras(idxSub(io.repair_idx, k)) := io.repair_addrs(k)
    }
    when (io.repair_call_valid) {
      ras(WrapInc(io.repair_idx, nRasEntries)) := io.repair_call_addr
    }
  }
}
