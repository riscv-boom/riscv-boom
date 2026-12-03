//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Fetch Target Queue (FTQ)
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// Each entry in the FTQ holds the fetch address and branch prediction snapshot state.
//
// TODO:
// * reduce port counts.

package boom.v5.ifu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.util.{Str}

import boom.v5.common._
import boom.v5.exu._
import boom.v5.util._

/**
 * FTQ Parameters used in configurations
 *
 * @param nEntries # of entries in the FTQ
 */
case class FtqParameters(
  nEntries: Int = 16
)

/**
 * Bundle to add to the FTQ RAM and to be used as the pass in IO
 */
class FTQBundle(implicit p: Parameters) extends BoomBundle
  with HasBoomFrontendParameters
{
  // // TODO compress out high-order bits
  // val fetch_pc  = UInt(vaddrBitsExtended.W)
  // IDX of instruction that was predicted taken, if any
  val cfi_idx   = Valid(UInt(log2Ceil(fetchWidth).W))
  // Was the CFI in this bundle found to be taken? or not
  val cfi_taken = Bool()
  // Was this CFI mispredicted by the branch prediction pipeline?
  val cfi_mispredicted = Bool()
  // What type of CFI was taken out of this bundle
  val cfi_type = UInt(CFI_SZ.W)
  // mask of branches which were visible in this fetch bundle
  val br_mask   = UInt(fetchWidth.W)
  // This CFI is likely a CALL
  val cfi_is_call   = Bool()
  // This CFI is likely a RET
  val cfi_is_ret    = Bool()
  // Is the NPC after the CFI +4 or +2
  val cfi_npc_plus4 = Bool()
  // What was the top of the RAS that this bundle saw?
  val ras_top = UInt(vaddrBitsExtended.W)
  val ras_idx = UInt(log2Ceil(nRasEntries).W)

  // Which bank did this start from?
  val start_bank = UInt(1.W)

  // // Metadata for the branch predictor
  // val bpd_meta = Vec(nBanks, UInt(bpdMaxMetaLength.W))
}

/**
 * IO to provide a port for a FunctionalUnit to get the PC of an instruction.
 * And for JALRs, the PC of the next instruction.
 */
class GetPCFromFtqIO(implicit p: Parameters) extends BoomBundle
{
  val ftq_idx   = Input(UInt(log2Ceil(ftqSz).W))

  val entry     = Output(new FTQBundle)
  val ghist     = Output(new GlobalHistory)

  val pc        = Output(UInt(vaddrBitsExtended.W))
  val com_pc    = Output(UInt(vaddrBitsExtended.W))

  // the next_pc may not be valid (stalled or still being fetched)
  val next_val  = Output(Bool())
  val next_pc   = Output(UInt(vaddrBitsExtended.W))
}

/**
 * Queue to store the fetch PC and other relevant branch predictor signals that are inflight in the
 * processor.
 *
 * @param num_entries # of entries in the FTQ
 */
class FetchTargetQueue(implicit p: Parameters) extends BoomModule
  with HasBoomCoreParameters
  with HasBoomFrontendParameters
{
  val num_entries = ftqSz
  private val idx_sz = log2Ceil(num_entries)

  val io = IO(new BoomBundle {
    // Enqueue one entry for every fetch cycle.
    val enq = Flipped(Decoupled(new FetchBundle()))
    // Pass to FetchBuffer (newly fetched instructions).
    val enq_idx = Output(UInt(idx_sz.W))
    // L0FetchCache: the predictor meta of an L0-path packet that entered the FTQ in its first F3 cycle (enq.bits.l0_late;
    // its meta comes a cycle later), written into its entry the cycle after its enqueue
    val enq_meta_late = Input(Valid(new Bundle {
      val idx  = UInt(idx_sz.W)
      val meta = Vec(nBanks, UInt(bpdMaxMetaLength.W))
    }))
    // ROB tells us the youngest committed ftq_idx to remove from FTQ.
    val deq = Flipped(Valid(UInt(idx_sz.W)))

    // Give PC info to BranchUnit.
    // FastRecovery: ports 2/3 serve the core's E-cycle / b1 mispredict redirect (two oldest register-read branches)
    val get_ftq_pc = Vec(numFtqGetPcPorts, new GetPCFromFtqIO())


    // Used to regenerate PC for trace port stuff in FireSim
    // Don't tape this out, this blows up the FTQ
    val debug_ftq_idx  = Input(Vec(coreWidth, UInt(log2Ceil(ftqSz).W)))
    val debug_fetch_pc = Output(Vec(coreWidth, UInt(vaddrBitsExtended.W)))

    val redirect = Input(Valid(UInt(idx_sz.W)))
    // TageSC: the redirect's target PC; a ROB flush that refetches inside the redirected entry cuts the entry there
    val redirect_pc = Input(UInt(vaddrBitsExtended.W))

    val brupdate = Input(new BrUpdateInfo)

    val bpdupdate = Output(Valid(new BranchPredictionUpdate))

    val ras_update = Output(Bool())
    val ras_update_idx = Output(UInt(log2Ceil(nRasEntries).W))
    val ras_update_pc  = Output(UInt(vaddrBitsExtended.W))
    // Tage8RasCkpt: the redirected entry's RAS checkpoint below the top (entry k-1 = ras[idx - k]), and a mispredicted
    // call's own push (ras[idx + 1]); all valid with ras_update
    val ras_update_ckpt      = Output(Vec((numRasCkptEntries-1) max 1, UInt(vaddrBitsExtended.W)))
    val ras_update_call      = Output(Bool())
    val ras_update_call_addr = Output(UInt(vaddrBitsExtended.W))

  })
  val bpd_ptr    = RegInit(0.U(idx_sz.W))
  val deq_ptr    = RegInit(0.U(idx_sz.W))
  val enq_ptr    = RegInit(1.U(idx_sz.W))

  val full = ((WrapInc(WrapInc(enq_ptr, num_entries), num_entries) === bpd_ptr) ||
              (WrapInc(enq_ptr, num_entries) === bpd_ptr))


  val pcs      = Reg(Vec(num_entries, UInt(vaddrBitsExtended.W)))
  val meta     = SyncReadMem(num_entries, Vec(nBanks, UInt(bpdMaxMetaLength.W)))
  val ram      = Reg(Vec(num_entries, new FTQBundle))
  // copy 0: BPD update; copy i >= 1: get_ftq_pc(i) (FastRecovery: one copy per extra read port)
  val ghist    = Seq.fill(numFtqGetPcPorts) { SyncReadMem(num_entries, new GlobalHistory) }
  val lhist    = if (useLHist) {
    Some(SyncReadMem(num_entries, Vec(nBanks, UInt(localHistoryLength.W))))
  } else {
    None
  }
  // Tage8RasCkpt: the K-1 RAS entries below the top that each fetch packet saw at f3
  val ras_ckpt = if (numRasCkptEntries > 1) {
    Some(SyncReadMem(num_entries, Vec(numRasCkptEntries-1, UInt(vaddrBitsExtended.W))))
  } else {
    None
  }

  val do_enq = io.enq.fire


  // This register lets us initialize the ghist to 0
  val prev_ghist = RegInit((0.U).asTypeOf(new GlobalHistory))
  val prev_entry = RegInit((0.U).asTypeOf(new FTQBundle))
  val prev_pc    = RegInit(0.U(vaddrBitsExtended.W))
  when (do_enq) {

    pcs(enq_ptr)           := io.enq.bits.pc

    val new_entry = Wire(new FTQBundle)

    new_entry.cfi_idx   := io.enq.bits.cfi_idx
    // Initially, if we see a CFI, it is assumed to be taken.
    // Branch resolutions may change this
    new_entry.cfi_taken     := io.enq.bits.cfi_idx.valid
    new_entry.cfi_mispredicted := false.B
    new_entry.cfi_type      := io.enq.bits.cfi_type
    new_entry.cfi_is_call   := io.enq.bits.cfi_is_call
    new_entry.cfi_is_ret    := io.enq.bits.cfi_is_ret
    new_entry.cfi_npc_plus4 := io.enq.bits.cfi_npc_plus4
    new_entry.ras_top       := io.enq.bits.ras_top
    new_entry.ras_idx       := io.enq.bits.ghist.ras_idx
    new_entry.br_mask       := io.enq.bits.br_mask & io.enq.bits.mask
    new_entry.start_bank    := bank(io.enq.bits.pc)

    val new_ghist = Mux(io.enq.bits.ghist.current_saw_branch_not_taken,
      io.enq.bits.ghist,
      prev_ghist.update(
        prev_entry.br_mask,
        prev_entry.cfi_taken,
        prev_entry.br_mask(prev_entry.cfi_idx.bits),
        prev_entry.cfi_idx.bits,
        prev_entry.cfi_idx.valid,
        prev_pc,
        prev_entry.cfi_is_call,
        prev_entry.cfi_is_ret
      )
    )

    lhist.map( l => l.write(enq_ptr, io.enq.bits.lhist))
    ras_ckpt.map( r => r.write(enq_ptr, VecInit(io.enq.bits.ras_ckpt.take(numRasCkptEntries-1)))) // Tage8RasCkpt
    ghist.map( g => g.write(enq_ptr, new_ghist))
    if (!l0FetchOn) meta.write(enq_ptr, io.enq.bits.bpd_meta) // L0FetchCache: shared meta write port below
    ram(enq_ptr) := new_entry

    prev_pc    := io.enq.bits.pc
    prev_entry := new_entry
    prev_ghist := new_ghist

    enq_ptr := WrapInc(enq_ptr, num_entries)
  }

  io.enq_idx := enq_ptr

  // L0FetchCache: one meta write port, shared by the enqueue (skipped for an l0_late packet, whose meta is not known yet)
  // and the late write of the previous cycle's l0_late enqueue. They never collide: the packet enqueued the cycle after
  // an l0_late one is younger and reached F3 at most a cycle later, i.e. from s1 (an L0 packet, l0_late itself).
  if (l0FetchOn) {
    val late_wr = io.enq_meta_late.valid
    val enq_wr  = do_enq && !io.enq.bits.l0_late
    assert(!(late_wr && enq_wr), "[ftq] L0FetchCache late meta write collides with an enqueue meta write")
    when (late_wr || enq_wr) {
      meta.write(Mux(late_wr, io.enq_meta_late.bits.idx, enq_ptr),
                 VecInit((0 until nBanks).map(b => Mux(late_wr, io.enq_meta_late.bits.meta(b), io.enq.bits.bpd_meta(b)))))
    }
  }

  io.bpdupdate.valid := false.B
  io.bpdupdate.bits  := DontCare

  when (io.deq.valid) {
    deq_ptr := io.deq.bits
  }

  // This register avoids a spurious bpd update on the first fetch packet
  val first_empty = RegInit(true.B)

  // We can update the branch predictors when we know the target of the
  // CFI in this fetch bundle

  val ras_update = WireInit(false.B)
  val ras_update_pc = WireInit(0.U(vaddrBitsExtended.W))
  val ras_update_idx = WireInit(0.U(log2Ceil(nRasEntries).W))
  io.ras_update     := RegNext(ras_update)
  io.ras_update_pc  := RegNext(ras_update_pc)
  io.ras_update_idx := RegNext(ras_update_idx)
  // Tage8RasCkpt: the checkpoint read is issued with the redirect, so its data arrives with io.ras_update
  val ras_update_call      = WireInit(false.B)
  val ras_update_call_addr = WireInit(0.U(vaddrBitsExtended.W))
  io.ras_update_call      := RegNext(ras_update_call)
  io.ras_update_call_addr := RegNext(ras_update_call_addr)
  io.ras_update_ckpt      := DontCare
  ras_ckpt.foreach { r =>
    val rd = r.read(io.redirect.bits, io.redirect.valid)
    for (k <- 0 until numRasCkptEntries-1) { io.ras_update_ckpt(k) := rd(k) }
  }

  val bpd_update_mispredict = RegInit(false.B)
  val bpd_update_repair = RegInit(false.B)
  val bpd_repair_idx = Reg(UInt(log2Ceil(ftqSz).W))
  val bpd_end_idx = Reg(UInt(log2Ceil(ftqSz).W))
  val bpd_repair_pc = Reg(UInt(vaddrBitsExtended.W))

  val bpd_idx = Mux(io.redirect.valid, io.redirect.bits,
    Mux(bpd_update_repair || bpd_update_mispredict, bpd_repair_idx, bpd_ptr))
  val bpd_entry = RegNext(ram(bpd_idx))
  val bpd_ghist = ghist(0).read(bpd_idx, true.B)
  val bpd_lhist = if (useLHist) {
    lhist.get.read(bpd_idx, true.B)
  } else {
    VecInit(Seq.fill(nBanks) { 0.U })
  }
  val bpd_meta  = meta.read(bpd_idx, true.B) // TODO fix these SRAMs
  val bpd_pc    = RegNext(pcs(bpd_idx))
  val bpd_target = RegNext(pcs(WrapInc(bpd_idx, num_entries)))

  when (io.redirect.valid) {
    bpd_update_mispredict := false.B
    bpd_update_repair     := false.B
  } .elsewhen (RegNext(io.brupdate.b2.mispredict)) {
    bpd_update_mispredict := true.B
    bpd_repair_idx        := RegNext(io.brupdate.b2.uop.ftq_idx)
    bpd_end_idx           := RegNext(enq_ptr)
  } .elsewhen (bpd_update_mispredict) {
    bpd_update_mispredict := false.B
    bpd_update_repair     := true.B
    bpd_repair_idx        := WrapInc(bpd_repair_idx, num_entries)
  } .elsewhen (bpd_update_repair && RegNext(bpd_update_mispredict)) {
    bpd_repair_pc         := bpd_pc
    bpd_repair_idx        := WrapInc(bpd_repair_idx, num_entries)
  } .elsewhen (bpd_update_repair) {
    bpd_repair_idx        := WrapInc(bpd_repair_idx, num_entries)
    when (WrapInc(bpd_repair_idx, num_entries) === bpd_end_idx ||
      bpd_pc === bpd_repair_pc)  {
      bpd_update_repair := false.B
    }

  }


  val do_commit_update     = (!bpd_update_mispredict &&
                              !bpd_update_repair &&
                               bpd_ptr =/= deq_ptr &&
                               enq_ptr =/= WrapInc(bpd_ptr, num_entries) &&
                              !io.brupdate.b2.mispredict &&
                              !io.redirect.valid && !RegNext(io.redirect.valid))
  val do_mispredict_update = bpd_update_mispredict
  val do_repair_update     = bpd_update_repair

  when (RegNext(do_commit_update || do_repair_update || do_mispredict_update)) {
    val cfi_idx = bpd_entry.cfi_idx.bits
    val valid_repair = bpd_pc =/= bpd_repair_pc

    io.bpdupdate.valid := (!first_empty &&
                           (bpd_entry.cfi_idx.valid || bpd_entry.br_mask =/= 0.U) &&
                           !(RegNext(do_repair_update) && !valid_repair))
    io.bpdupdate.bits.is_mispredict_update := RegNext(do_mispredict_update)
    io.bpdupdate.bits.is_repair_update     := RegNext(do_repair_update)
    io.bpdupdate.bits.pc      := bpd_pc
    io.bpdupdate.bits.btb_mispredicts := 0.U
    io.bpdupdate.bits.br_mask := Mux(bpd_entry.cfi_idx.valid,
      MaskLower(UIntToOH(cfi_idx)) & bpd_entry.br_mask, bpd_entry.br_mask)
    io.bpdupdate.bits.cfi_idx := bpd_entry.cfi_idx
    io.bpdupdate.bits.cfi_mispredicted := bpd_entry.cfi_mispredicted
    io.bpdupdate.bits.cfi_taken  := bpd_entry.cfi_taken
    io.bpdupdate.bits.target     := bpd_target
    io.bpdupdate.bits.cfi_is_br  := bpd_entry.br_mask(cfi_idx)
    io.bpdupdate.bits.cfi_is_jal := bpd_entry.cfi_type === CFI_JAL || bpd_entry.cfi_type === CFI_JALR
    io.bpdupdate.bits.cfi_is_jalr := bpd_entry.cfi_type === CFI_JALR
    io.bpdupdate.bits.cfi_is_ret  := bpd_entry.cfi_is_ret
    // EarlyPredict: the BTB learns the taken CFI's call/return bits and npc+4 at commit
    io.bpdupdate.bits.cfi_is_call   := bpd_entry.cfi_is_call
    io.bpdupdate.bits.cfi_npc_plus4 := bpd_entry.cfi_npc_plus4
    io.bpdupdate.bits.ghist      := bpd_ghist
    io.bpdupdate.bits.lhist      := bpd_lhist
    io.bpdupdate.bits.meta       := bpd_meta

    first_empty := false.B
  }

  when (do_commit_update) {
    bpd_ptr := WrapInc(bpd_ptr, num_entries)
  }

  io.enq.ready := RegNext(!full || do_commit_update)

  val redirect_idx = io.redirect.bits
  val redirect_entry = ram(redirect_idx)
  val redirect_new_entry = WireInit(redirect_entry)

  // TimingRedirectSplit: TageSC's cut of a flush-redirected entry (redirect block below) is made here, in the cycle that writes
  // the entry back, from the registered redirect PC and index (pcs(r_idx) is unchanged: the enqueue never writes an allocated
  // entry). io.redirect_pc and io.redirect.bits, late through the core's E-cycle redirect select, then end at registers
  // instead of running through the 39-bit offset subtract and the cut into the written-back entry.
  val r_redirect_new_entry = RegNext(redirect_new_entry)
  val r_entry_fixed = WireInit(r_redirect_new_entry)
  if (enableTageSC && enableRedirectSplit) {
    val r_cut_req     = RegNext(io.redirect.valid && !io.brupdate.b2.mispredict, false.B)
    val r_redirect_pc = RegNext(io.redirect_pc)
    val r_idx         = RegNext(io.redirect.bits)
    when (r_cut_req) {
      val off = r_redirect_pc - bankAlign(pcs(r_idx))
      when (off < fetchBytes.U) {
        val cut = off(log2Ceil(fetchBytes)-1, 1)
        r_entry_fixed.br_mask := r_redirect_new_entry.br_mask & ~MaskUpper(UIntToOH(cut, fetchWidth))
        when (r_redirect_new_entry.cfi_idx.valid && r_redirect_new_entry.cfi_idx.bits >= cut) {
          r_entry_fixed.cfi_idx.valid := false.B
          r_entry_fixed.cfi_taken     := false.B
        }
      }
    }
  }


  when (io.redirect.valid) {
    enq_ptr    := WrapInc(io.redirect.bits, num_entries)

    when (io.brupdate.b2.mispredict) {
    val new_cfi_idx = (io.brupdate.b2.uop.pc_lob ^
      Mux(redirect_entry.start_bank === 1.U, 1.U << log2Ceil(bankBytes), 0.U))(log2Ceil(fetchWidth), 1)
      redirect_new_entry.cfi_idx.valid    := true.B
      redirect_new_entry.cfi_idx.bits     := new_cfi_idx
      redirect_new_entry.cfi_mispredicted := true.B
      redirect_new_entry.cfi_taken        := io.brupdate.b2.taken
      redirect_new_entry.cfi_is_call      := redirect_entry.cfi_is_call && redirect_entry.cfi_idx.bits === new_cfi_idx
      redirect_new_entry.cfi_is_ret       := redirect_entry.cfi_is_ret  && redirect_entry.cfi_idx.bits === new_cfi_idx

      // Tage8RasCkpt: a mispredicted call rewrites its own push (wrong-path packets may have overwritten it), with
      // the same return-address formula f3 uses for the push
      ras_update_call      := redirect_entry.cfi_is_call && redirect_entry.cfi_idx.valid &&
                              redirect_entry.cfi_idx.bits === new_cfi_idx
      ras_update_call_addr := bankAlign(pcs(redirect_idx)) + (new_cfi_idx << 1) +
                              Mux(redirect_entry.cfi_npc_plus4, 4.U, 2.U)
    }
    if (enableTageSC && !enableRedirectSplit) { // TimingRedirectSplit: applied a cycle later (r_entry_fixed above)
      // TageSC (perf_opt 0): a ROB flush redirect (no mispredict: flush_next / refetch) that refetches inside this entry
      // leaves its slots from the refetched instruction on unexecuted. Cut the entry there, as a mispredict does, so its
      // commit update does not train those branches with their own predictions as outcomes. Unverified outcomes broke
      // the corrector's training: the branch right after a FENCE (the OpenSBI UART poll loop's bltz, refetched after every
      // flush) was trained not-taken by its flushed copy and taken by its refetched copy, which share TAGE / BIM / SC
      // entries, and stayed predicted not-taken (xalancbmk c13: 99.9% mispredicted). Trap / eret targets lie outside the
      // entry and leave it whole, as before.
      when (!io.brupdate.b2.mispredict) {
        val off = io.redirect_pc - bankAlign(pcs(redirect_idx))
        when (off < fetchBytes.U) {
          val cut = off(log2Ceil(fetchBytes)-1, 1)
          redirect_new_entry.br_mask := redirect_entry.br_mask & ~MaskUpper(UIntToOH(cut, fetchWidth))
          when (redirect_entry.cfi_idx.valid && redirect_entry.cfi_idx.bits >= cut) {
            redirect_new_entry.cfi_idx.valid := false.B
            redirect_new_entry.cfi_taken     := false.B
          }
        }
      }
    }

    ras_update     := true.B
    ras_update_pc  := redirect_entry.ras_top
    ras_update_idx := redirect_entry.ras_idx

  } .elsewhen (RegNext(io.redirect.valid)) {
    prev_entry := r_entry_fixed
    prev_ghist := bpd_ghist
    prev_pc    := bpd_pc

    ram(RegNext(io.redirect.bits)) := r_entry_fixed
  }

  // TimingRasCallAddr (timing): a mispredicted call's push address (the RAS repair, the cycle after the redirect) is
  // formed in that cycle from the registered redirect index and branch offset. The late E-cycle redirect index used to
  // read pcs / ram and then run the 40-bit add into io_ras_update_call_addr_REG. pcs(rc_idx) and ram(rc_idx) still hold
  // the redirect cycle's values: the enqueue only writes a free entry, and the entry's write-back (r_entry_fixed above)
  // lands at the end of this cycle.
  if (enableTimingRasCallAddr) {
    val rc_idx    = RegNext(redirect_idx)
    val rc_pc_lob = RegNext(io.brupdate.b2.uop.pc_lob)
    val rc_entry  = ram(rc_idx)
    val rc_cfi    = (rc_pc_lob ^ Mux(rc_entry.start_bank === 1.U, 1.U << log2Ceil(bankBytes), 0.U))(log2Ceil(fetchWidth), 1)
    io.ras_update_call_addr := bankAlign(pcs(rc_idx)) + (rc_cfi << 1) + Mux(rc_entry.cfi_npc_plus4, 4.U, 2.U)
    assert(!io.ras_update_call || io.ras_update_call_addr === RegNext(ras_update_call_addr),
      "[ftq] TimingRasCallAddr: call address differs")
  }

  //-------------------------------------------------------------
  // **** Core Read PCs ****
  //-------------------------------------------------------------

  for (i <- 0 until numFtqGetPcPorts) {
    val idx = io.get_ftq_pc(i).ftq_idx
    // Fetch-buffer forwarding allows decode to request this PC in the same
    // cycle as FTQ allocation. Bypass the write before the response register.
    val get_is_enq = (idx === enq_ptr) && io.enq.fire
    val get_pc = Mux(get_is_enq, io.enq.bits.pc, pcs(idx))
    val next_idx = WrapInc(idx, num_entries)
    val next_is_enq = (next_idx === enq_ptr) && io.enq.fire
    val next_pc = Mux(next_is_enq, io.enq.bits.pc, pcs(next_idx))
    val get_entry = ram(idx)
    val next_entry = ram(next_idx)
    io.get_ftq_pc(i).entry     := RegNext(get_entry)
    if (i >= 1)
      io.get_ftq_pc(i).ghist   := ghist(i).read(idx, true.B)
    else
      io.get_ftq_pc(i).ghist   := DontCare
    io.get_ftq_pc(i).pc        := RegNext(get_pc)
    io.get_ftq_pc(i).next_pc   := RegNext(next_pc)
    io.get_ftq_pc(i).next_val  := RegNext(next_idx =/= enq_ptr || next_is_enq)
    io.get_ftq_pc(i).com_pc    := RegNext(pcs(Mux(io.deq.valid, io.deq.bits, deq_ptr)))
  }

  for (w <- 0 until coreWidth) {
    io.debug_fetch_pc(w) := RegNext(pcs(io.debug_ftq_idx(w)))
  }
}
