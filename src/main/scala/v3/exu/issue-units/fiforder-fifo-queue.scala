package boom.v3.exu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v3.common._
import boom.v3.util.{IsKilledByBranch, UpdateBrMask}

class FIFOrderFifoIO(
  val depth: Int,
  val numWakeupPorts: Int,
  val dispatchWidth: Int)
  (implicit p: Parameters) extends BoomBundle
{
  val enq_uops       = Input(Vec(dispatchWidth, Valid(new MicroOp())))
  val wakeup_ports   = Input(Vec(numWakeupPorts, Valid(new IqWakeup(pregSz))))
  val brupdate       = Input(new BrUpdateInfo())
  val flush_pipeline = Input(Bool())

  // Head-of-line issue interface (index 0)
  val head_valid     = Output(Bool())
  val head_ready     = Output(Bool())
  val head_uop       = Output(new MicroOp())
  val head_grant     = Input(Bool())

  // Registered dispatch readiness for up to dispatchWidth simultaneous enqueues
  val dis_ready      = Output(Vec(dispatchWidth, Bool()))
  val empty          = Output(Bool())
}

/**
 * Collapsing FIFO queue for FIFOrder scheduling.
 * Enforces strict head-of-line (index 0) issue while compacting mid-queue
 * branch-squashed entries so dead bubbles never block the head.
 * Supports 3-source FP operands (prs1, prs2, prs3 gated by frs3_en).
 */
class FIFOrderFifoQueue(
  val depth: Int,
  val numWakeupPorts: Int,
  val dispatchWidth: Int)
  (implicit p: Parameters)
  extends BoomModule
{
  val io = IO(new FIFOrderFifoIO(depth, numWakeupPorts, dispatchWidth))

  if (depth == 0) {
    io.head_valid := false.B
    io.head_ready := false.B
    io.head_uop   := NullMicroOp
    io.dis_ready.foreach(_ := false.B)
    io.empty      := true.B
  } else {
    val valids = RegInit(VecInit(Seq.fill(depth)(false.B)))
    val uops   = RegInit(VecInit(Seq.fill(depth)(NullMicroOp)))
    val p1s    = RegInit(VecInit(Seq.fill(depth)(false.B)))
    val p2s    = RegInit(VecInit(Seq.fill(depth)(false.B)))
    val p3s    = RegInit(VecInit(Seq.fill(depth)(false.B)))

    
    // 1. Wakeup and Branch Squash Evaluation for Existing Entries

    val surviving_valid = Wire(Vec(depth, Bool()))
    val updated_uops    = Wire(Vec(depth, new MicroOp()))
    val updated_p1      = Wire(Vec(depth, Bool()))
    val updated_p2      = Wire(Vec(depth, Bool()))
    val updated_p3      = Wire(Vec(depth, Bool()))

    for (i <- 0 until depth) {
      val killed  = IsKilledByBranch(io.brupdate, io.flush_pipeline, uops(i))
      val granted = (i == 0).B && io.head_grant

      surviving_valid(i) := valids(i) && !killed && !granted

      var w_p1 = p1s(i)
      var w_p2 = p2s(i)
      var w_p3 = p3s(i)
      for (w <- 0 until numWakeupPorts) {
        when (io.wakeup_ports(w).valid && (io.wakeup_ports(w).bits.pdst === uops(i).prs1)) {
          w_p1 = true.B
        }
        when (io.wakeup_ports(w).valid && (io.wakeup_ports(w).bits.pdst === uops(i).prs2)) {
          w_p2 = true.B
        }
        when (io.wakeup_ports(w).valid && (io.wakeup_ports(w).bits.pdst === uops(i).prs3)) {
          w_p3 = true.B
        }
      }

      updated_p1(i)   := w_p1
      updated_p2(i)   := w_p2
      updated_p3(i)   := w_p3
      updated_uops(i) := UpdateBrMask(io.brupdate, uops(i))
      updated_uops(i).prs1_busy := !w_p1
      updated_uops(i).prs2_busy := !w_p2
      updated_uops(i).prs3_busy := !w_p3
    }

    // 2. Wakeup & Branch Check on Incoming Dispatched Uops

    val enq_valid = Wire(Vec(dispatchWidth, Bool()))
    val enq_uop   = Wire(Vec(dispatchWidth, new MicroOp()))
    val enq_p1    = Wire(Vec(dispatchWidth, Bool()))
    val enq_p2    = Wire(Vec(dispatchWidth, Bool()))
    val enq_p3    = Wire(Vec(dispatchWidth, Bool()))

    for (w <- 0 until dispatchWidth) {
      val killed = IsKilledByBranch(io.brupdate, io.flush_pipeline, io.enq_uops(w).bits)
      enq_valid(w) := io.enq_uops(w).valid && !killed

      // Note: core.scala/rename already masks prs3_busy with frs3_en,
      // and we explicitly enforce !frs3_en => ready here for safety.
      var p1 = !io.enq_uops(w).bits.prs1_busy
      var p2 = !io.enq_uops(w).bits.prs2_busy
      var p3 = !io.enq_uops(w).bits.prs3_busy || !io.enq_uops(w).bits.frs3_en

      for (wp <- 0 until numWakeupPorts) {
        when (io.wakeup_ports(wp).valid && (io.wakeup_ports(wp).bits.pdst === io.enq_uops(w).bits.prs1)) {
          p1 = true.B
        }
        when (io.wakeup_ports(wp).valid && (io.wakeup_ports(wp).bits.pdst === io.enq_uops(w).bits.prs2)) {
          p2 = true.B
        }
        when (io.wakeup_ports(wp).valid && (io.wakeup_ports(wp).bits.pdst === io.enq_uops(w).bits.prs3)) {
          p3 = true.B
        }
      }

      enq_p1(w)  := p1
      enq_p2(w)  := p2
      enq_p3(w)  := p3
      enq_uop(w) := UpdateBrMask(io.brupdate, io.enq_uops(w).bits)
      enq_uop(w).prs1_busy := !p1
      enq_uop(w).prs2_busy := !p2
      enq_uop(w).prs3_busy := !p3
    }

    // 3. Collapsing Shift & Tail Append (Preserves Strict FIFO Order)

    val totalSlots = depth + dispatchWidth
    val comb_valid = VecInit(surviving_valid ++ enq_valid)
    val comb_uop   = VecInit(updated_uops ++ enq_uop)
    val comb_p1    = VecInit(updated_p1 ++ enq_p1)
    val comb_p2    = VecInit(updated_p2 ++ enq_p2)
    val comb_p3    = VecInit(updated_p3 ++ enq_p3)

    // Count how many preceding slots are vacant so surviving + new uops pack toward index 0
    val vacants = comb_valid.map(!_)
    val shamts_oh = Array.fill(totalSlots)(Wire(UInt(totalSlots.W)))
    shamts_oh(0) := 0.U
    for (i <- 1 until totalSlots) {
      shamts_oh(i) := Mux(vacants(i - 1),
        Mux(shamts_oh(i - 1) === 0.U, 1.U, shamts_oh(i - 1) << 1.U),
        shamts_oh(i - 1))
    }

    val next_valids = WireInit(VecInit(Seq.fill(depth)(false.B)))
    val next_uops   = WireInit(VecInit(Seq.fill(depth)(NullMicroOp)))
    val next_p1s    = WireInit(VecInit(Seq.fill(depth)(false.B)))
    val next_p2s    = WireInit(VecInit(Seq.fill(depth)(false.B)))
    val next_p3s    = WireInit(VecInit(Seq.fill(depth)(false.B)))

    for (i <- 0 until depth) {
      when (shamts_oh(i) === 0.U) {
        next_valids(i) := comb_valid(i)
        next_uops(i)   := comb_uop(i)
        next_p1s(i)    := comb_p1(i)
        next_p2s(i)    := comb_p2(i)
        next_p3s(i)    := comb_p3(i)
      }
      for (j <- 1 until totalSlots - i) {
        when (shamts_oh(i + j) === (1.U << (j - 1))) {
          next_valids(i) := comb_valid(i + j)
          next_uops(i)   := comb_uop(i + j)
          next_p1s(i)    := comb_p1(i + j)
          next_p2s(i)    := comb_p2(i + j)
          next_p3s(i)    := comb_p3(i + j)
        }
      }
    }

    when (io.flush_pipeline) {
      for (i <- 0 until depth) {
        valids(i) := false.B
        uops(i)   := NullMicroOp
        p1s(i)    := false.B
        p2s(i)    := false.B
        p3s(i)    := false.B
      }
    } .otherwise {
      valids := next_valids
      uops   := next_uops
      p1s    := next_p1s
      p2s    := next_p2s
      p3s    := next_p3s
    }

    // 4. Head-of-Line Outputs & Registered Dispatch Backpressure

    io.head_valid := valids(0) && !io.flush_pipeline
    io.head_ready := valids(0) && p1s(0) && p2s(0) && (p3s(0) || !uops(0).frs3_en) && !io.flush_pipeline
    io.head_uop   := uops(0)

    val num_free = depth.U - PopCount(surviving_valid)
    for (w <- 0 until dispatchWidth) {
      io.dis_ready(w) := RegNext(num_free > w.U, false.B)
    }

    io.empty := !valids.reduce(_ || _)
  }
}
