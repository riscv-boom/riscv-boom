//******************************************************************************
// Copyright (c) 2018 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Fetch Buffer
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// Takes a FetchBundle and converts into a vector of MicroOps.

package boom.v5.ifu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.rocket.{MStatus, BP, BreakpointUnit}

import boom.v5.common._
import boom.v5.util.{BoolToChar, MaskUpper}

/**
 * Bundle that is made up of converted MicroOps from the Fetch Bundle
 * input to the Fetch Buffer. This is handed to the Decode stage.
 */
class FetchBufferResp(implicit p: Parameters) extends BoomBundle
{
  val uops = Vec(coreWidth, Valid(new MicroOp()))
}

/**
 * Buffer to hold fetched packets and convert them into a vector of MicroOps
 * to give the Decode stage
 *
 * @param num_entries effectively the number of full-sized fetch packets we can hold.
 */
class FetchBuffer(implicit p: Parameters) extends BoomModule
  with HasBoomCoreParameters
  with HasBoomFrontendParameters
{
  val numEntries = numFetchBufferEntries
  val io = IO(new BoomBundle {
    val enq = Flipped(Decoupled(new FetchBundle()))
    val deq = new DecoupledIO(new FetchBufferResp())

    // Was the pipeline redirected? Clear/reset the fetchbuffer.
    val clear = Input(Bool())
    // F4DecodeBypass: the enqueued packet may also go to decode this cycle (F4 flops only), with its packet-local SFB
    // bits. bypass_en is the packet's enqueue valid when it may bypass (F4 valid, FTQ ready, no F3-dependent SFB)
    val bypass_en       = if (enableFBDecodeBypass) Some(Input(Bool())) else None
    val bypass_sfbs     = if (enableFBDecodeBypass) Some(Input(UInt(fetchWidth.W))) else None
    val bypass_shadowed = if (enableFBDecodeBypass) Some(Input(UInt(fetchWidth.W))) else None
  })

  require (numEntries > fetchWidth)
  require (numEntries % coreWidth == 0)
  val numRows = numEntries / coreWidth

  val ram = Reg(Vec(numEntries, new MicroOp))
  ram.suggestName("fb_uop_ram")
  val deq_vec = Wire(Vec(numRows, Vec(coreWidth, new MicroOp)))

  val head = RegInit(1.U(numRows.W))
  val tail = RegInit(1.U(numEntries.W))

  val maybe_full = RegInit(false.B)

  //-------------------------------------------------------------
  // **** Enqueue Uops ****
  //-------------------------------------------------------------
  // Step 1: Convert FetchPacket into a vector of MicroOps.
  // Step 2: Generate one-hot write indices.
  // Step 3: Write MicroOps into the RAM.

  def rotateLeft(in: UInt, k: Int) = {
    val n = in.getWidth
    Cat(in(n-k-1,0), in(n-1, n-k))
  }

  val might_hit_head = (1 until fetchWidth).map(k => VecInit(rotateLeft(tail, k).asBools.zipWithIndex.filter
    {case (e,i) => i % coreWidth == 0}.map {case (e,i) => e}).asUInt).map(tail => head & tail).reduce(_|_).orR
  val at_head = (VecInit(tail.asBools.zipWithIndex.filter {case (e,i) => i % coreWidth == 0}
    .map {case (e,i) => e}).asUInt & head).orR
  val do_enq = !(at_head && maybe_full || might_hit_head)

  io.enq.ready := do_enq

  // Input microops.
  val in_mask = Wire(Vec(fetchWidth, Bool()))
  val in_uops = Wire(Vec(fetchWidth, new MicroOp()))

  // Step 1: Convert FetchPacket into a vector of MicroOps.
  for (b <- 0 until nBanks) {
    for (w <- 0 until bankWidth) {
      val i = (b * bankWidth) + w

      val pc = (bankAlign(io.enq.bits.pc) + (i << 1).U)

      in_uops(i)                := DontCare
      in_mask(i)                := io.enq.valid && io.enq.bits.mask(i)
      in_uops(i).edge_inst      := false.B
      in_uops(i).debug_pc       := pc
      // SeamlessFetch: offset from the fetch PC's line base (64..95 for the next line of a line-crossing packet)
      in_uops(i).pc_lob         := pc - blockAlign(io.enq.bits.pc)

      in_uops(i).is_sfb         := io.enq.bits.sfbs(i) || io.enq.bits.shadowed_mask(i)

      if (w == 0) {
        when (io.enq.bits.edge_inst(b)) {
          in_uops(i).debug_pc  := bankAlign(io.enq.bits.pc) + (b * bankBytes).U - 2.U
          in_uops(i).pc_lob    := bankAlign(io.enq.bits.pc) + (b * bankBytes).U - blockAlign(io.enq.bits.pc) // SeamlessFetch
          in_uops(i).edge_inst := true.B
        }
      }
      in_uops(i).ftq_idx        := io.enq.bits.ftq_idx
      in_uops(i).inst           := io.enq.bits.exp_insts(i)
      in_uops(i).debug_inst     := io.enq.bits.insts(i)
      in_uops(i).is_rvc         := io.enq.bits.insts(i)(1,0) =/= 3.U
      in_uops(i).taken          := io.enq.bits.cfi_idx.bits === i.U && io.enq.bits.cfi_idx.valid

      in_uops(i).xcpt_pf_if     := io.enq.bits.xcpt_pf_if
      in_uops(i).xcpt_ae_if     := io.enq.bits.xcpt_ae_if
      in_uops(i).bp_debug_if    := io.enq.bits.bp_debug_if_oh(i)
      in_uops(i).bp_xcpt_if     := io.enq.bits.bp_xcpt_if_oh(i)

      in_uops(i).debug_fsrc     := io.enq.bits.fsrc
    }
  }

  // Pipeline trace: assign a unique, monotonically increasing sequence number
  // to each instruction entering the fetch buffer.  Only valid slots get a
  // seqno from the running count; this avoids collisions when the fetch mask
  // has gaps (e.g., [1,0,1,0] would otherwise assign the same seqno to slot 2
  // and the next packet's slot 0).
  if (boomParams.enablePipelineTrace) {
    val seqno_counter = RegInit(0.U(64.W))
    var seqno_offset = 0.U(log2Ceil(fetchWidth+1).W)
    for (i <- 0 until fetchWidth) {
      in_uops(i).debug_seqno := seqno_counter + seqno_offset
      // TimingFbEnqSel: the offsets from the slot mask (equal to in_mask for an enqueued packet; no enqueue valid)
      seqno_offset = seqno_offset + (if (enableTimingFbEnqSel) io.enq.bits.mask(i) else in_mask(i)).asUInt
    }
    when (do_enq) {
      seqno_counter := seqno_counter + PopCount(in_mask)
    }
  }

  // Step 2. Generate one-hot write indices.
  val enq_idxs = Wire(Vec(fetchWidth, UInt(numEntries.W)))

  def inc(ptr: UInt) = {
    val n = ptr.getWidth
    Cat(ptr(n-2,0), ptr(n-1))
  }

  // TimingFbEnqSel (timing): the positions ripple over the packet's slot mask (F4 flops), not over in_mask, which
  // carried io.enq.valid (F3 -> f4_delay -> the enqueue valid) into all fetchWidth stages of the chain and then into a
  // fetchWidth-deep priority write chain per entry. Positions are read only for an enqueued packet, whose in_mask is
  // its slot mask, so io.enq.valid now gates just the entry write enables and the tail update.
  val pos_mask: Seq[Bool] = if (enableTimingFbEnqSel) io.enq.bits.mask.asBools else in_mask
  var enq_idx = tail
  for (i <- 0 until fetchWidth) {
    enq_idxs(i) := enq_idx
    enq_idx = Mux(pos_mask(i), inc(enq_idx), enq_idx)
  }

  // Step 3: Write MicroOps into the RAM.
  if (enableTimingFbEnqSel) {
    // TimingFbEnqSel: entry j takes the slot positioned at it by an AND-OR select (masked slots' positions are
    // distinct: fewer slots than entries); the last-connect priority chain picked the same single slot
    for (j <- 0 until numEntries) {
      val sel = VecInit((0 until fetchWidth).map(i => io.enq.bits.mask(i) && enq_idxs(i)(j)))
      when (do_enq && io.enq.valid && sel.asUInt.orR) {
        ram(j) := Mux1H(sel, in_uops)
      }
      when (!reset.asBool) { assert(PopCount(sel) <= 1.U, "TimingFbEnqSel: two slots at one entry") }
    }
  } else {
    for (i <- 0 until fetchWidth) {
      for (j <- 0 until numEntries) {
        when (do_enq && in_mask(i) && enq_idxs(i)(j)) {
          ram(j) := in_uops(i)
        }
      }
    }
  }

  //-------------------------------------------------------------
  // **** Dequeue Uops ****
  //-------------------------------------------------------------

  val tail_collisions = VecInit((0 until numEntries).map(i =>
                          head(i/coreWidth) && (!maybe_full || (i % coreWidth != 0).B))).asUInt & tail
  val slot_will_hit_tail = (0 until numRows).map(i => tail_collisions((i+1)*coreWidth-1, i*coreWidth)).reduce(_|_)
  val will_hit_tail = slot_will_hit_tail.orR

  val do_deq = Wire(Bool())
  val do_drain = Wire(Bool()) // SeamlessFetch (FB realign)

  val deq_valids = (~MaskUpper(slot_will_hit_tail)).asBools

  // Generate vec for dequeue read port.
  for (i <- 0 until numEntries) {
    deq_vec(i/coreWidth)(i%coreWidth) := ram(i)
  }

  if (enableFetchBufferForwarding) {
    val stored_uops = Mux1H(head, deq_vec)
    val out_valids = Wire(Vec(coreWidth, Bool()))
    for (w <- 0 until coreWidth) {
      // Match compacted enqueue positions against this lane of the head row.
      val head_slot_oh = VecInit((0 until numEntries).map(j =>
        head(j / coreWidth) && (j % coreWidth == w).B)).asUInt
      val hits = VecInit((0 until fetchWidth).map(i =>
        do_enq && in_mask(i) && (enq_idxs(i) & head_slot_oh).orR &&
          !io.clear && !reset.asBool))
      val forward_valid = hits.asUInt.orR
      out_valids(w) := (deq_valids(w) || forward_valid) && !io.clear && !reset.asBool
      io.deq.bits.uops(w).valid := out_valids(w)
      io.deq.bits.uops(w).bits := Mux(forward_valid,
        Mux1H(hits, in_uops), stored_uops(w))

      when (!reset.asBool && !io.clear) {
        assert(PopCount(hits) <= 1.U, "Fetch buffer forwarding must select at most one input")
        assert(!(deq_valids(w) && forward_valid), "Fetch buffer forwarding overwrote a live slot")
        if (w > 0) {
          assert(!out_valids(w) || out_valids(w - 1), "Fetch buffer output must be a contiguous prefix")
        }
      }
    }
    io.deq.valid := out_valids.asUInt.orR
    // The old tail can describe a partial row completed by this cycle's input.
    do_deq := io.deq.ready && out_valids.asUInt.andR
    // SeamlessFetch (FB realign): decode consumed every presented instruction of an incomplete head row (stored, or
    // forwarded this cycle) and signalled ready: retire the row as if complete; the next packet starts at lane 0.
    do_drain := enableFBRealign.B && io.deq.ready && !out_valids.asUInt.andR && out_valids.asUInt.orR
  } else if (enableFBDecodeBypass) {
    // F4DecodeBypass: while the head row is the tail row (the buffer holds less than one row), the packet being
    // enqueued from the registered F4 also fills the row's free lanes tail_lane..coreWidth-1 at decode: lane w takes the
    // packet's valid slot of rank w - tail_lane (one-hot ranks computed in F3, registered in F4). The packet is still
    // written into the buffer as before. Valid, select and data come from F4 / FTQ / fetch-buffer flops only (no
    // io.clear, redirect or io.deq.ready term); decode's dec_finished_mask handles a partial fire as with forwarding.
    val stored_uops = Mux1H(head, deq_vec)
    // the tail's lane (one-hot) and whether the tail lies in the head row (the buffer holds less than one row)
    val tail_lane = VecInit((0 until coreWidth).map(l =>
                      VecInit((0 until numRows).map(r => tail(r*coreWidth + l))).asUInt.orR))
    val tail_row  = VecInit((0 until numRows).map(r => tail((r+1)*coreWidth-1, r*coreWidth).orR)).asUInt
    val head_is_tail_row = (tail_row & head).orR && !(at_head && maybe_full)
    // bypass_en is io.enq.valid for a bypassable packet, from flops (frontend.scala); no io.clear / io.deq.ready term
    val byp_on    = io.bypass_en.get && head_is_tail_row
    val byp_uops  = WireInit(in_uops)
    for (i <- 0 until fetchWidth) {
      byp_uops(i).is_sfb := io.bypass_sfbs.get(i) || io.bypass_shadowed.get(i)   // never F3-derived
    }
    val out_valids = Wire(Vec(coreWidth, Bool()))
    for (w <- 0 until coreWidth) {
      // lane w takes the valid slot of rank w - tail_lane (ranks are one-hot, zero for invalid slots)
      val sel = VecInit((0 until fetchWidth).map(i =>
        (0 to w).map(l => tail_lane(l) && io.enq.bits.fbp_rank.get(i)(w - l)).reduce(_||_)))
      val fwd_valid = byp_on && sel.asUInt.orR
      val fwd_lane  = head_is_tail_row && (0 to w).map(l => tail_lane(l)).reduce(_||_)  // lane w at/after the tail
      out_valids(w) := deq_valids(w) || fwd_valid
      io.deq.bits.uops(w).valid := out_valids(w)
      io.deq.bits.uops(w).bits  := Mux(fwd_lane, Mux1H(sel, byp_uops), stored_uops(w))
      when (!reset.asBool) {
        assert(!io.enq.valid || PopCount(sel) <= 1.U, "F4DecodeBypass: at most one slot per lane")
        assert(!(deq_valids(w) && fwd_valid), "F4DecodeBypass: the bypass overwrote a live lane")
        if (w > 0) { assert(!out_valids(w) || out_valids(w-1), "F4DecodeBypass: output must be a contiguous prefix") }
      }
    }
    io.deq.valid := out_valids.asUInt.orR
    do_deq   := io.deq.ready && out_valids.asUInt.andR  // a row the bypass completes leaves when decode takes all of it
    do_drain := false.B
    when (!reset.asBool && io.enq.valid && head_is_tail_row) {
      assert(do_enq, "F4DecodeBypass: a buffer holding less than one row accepts every packet")
    }
    when (!reset.asBool && byp_on) {
      assert(io.enq.valid, "F4DecodeBypass: a bypassed packet is enqueued in the same cycle")
    }
  } else {
    io.deq.bits.uops zip deq_valids           map {case (d,v) => d.valid := v}
    io.deq.bits.uops zip Mux1H(head, deq_vec) map {case (d,q) => d.bits  := q}
    io.deq.valid := deq_valids.reduce(_||_)
    do_deq := io.deq.ready && !will_hit_tail
    do_drain := false.B
  }

  //-------------------------------------------------------------
  // **** Update State ****
  //-------------------------------------------------------------

  // TimingFbEnqSel: enq_idx follows the slot mask, so the tail moves only with an enqueued packet (the parent's
  // valid-gated chain left it unchanged otherwise)
  when (do_enq && (if (enableTimingFbEnqSel) io.enq.valid else true.B)) {
    tail := enq_idx
    when (in_mask.reduce(_||_)) {
      maybe_full := true.B
    }
  }

  when (do_deq) {
    head := inc(head)
    maybe_full := false.B
  }

  // SeamlessFetch (FB realign): the drained row's instructions (including any enqueued this cycle, which all fit in
  // it: the last lane was empty) were all decoded; the buffer is empty, so head and tail move to the next row's
  // lane 0. Overrides this cycle's enqueue tail update.
  when (do_drain) {
    val nh = inc(head)
    head := nh
    tail := VecInit((0 until numEntries).map(j => nh(j / coreWidth) && (j % coreWidth == 0).B)).asUInt
    maybe_full := false.B
  }
  assert(!(do_drain && do_deq), "[fetch-buffer] drain and dequeue in one cycle")

  when (io.clear) {
    head := 1.U
    tail := 1.U
    maybe_full := false.B
  }

  // TODO Is this necessary?
  when (reset.asBool) {
    io.deq.bits.uops map { u => u.valid := false.B }
  }

}
