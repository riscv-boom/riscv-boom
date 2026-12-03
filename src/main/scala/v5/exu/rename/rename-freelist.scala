//******************************************************************************
// Copyright (c) 2015 - 2019, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Rename FreeList
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------

package boom.v5.exu

import chisel3._
import chisel3.util._
import boom.v5.common._
import boom.v5.util._
import org.chipsalliance.cde.config.Parameters

class RenameFreeList(
  val plWidth: Int,
  val numPregs: Int,
  val numLregs: Int)
  (implicit p: Parameters) extends BoomModule
{
  private val pregSz = log2Ceil(numPregs)
  private val n = numPregs

  val io = IO(new BoomBundle()(p) {
    // Physical register requests.
    val reqs          = Input(Vec(plWidth, Bool()))
    val alloc_pregs   = Output(Vec(plWidth, Valid(UInt(pregSz.W))))

    // Pregs returned by the ROB.
    val dealloc_pregs = Input(Vec(plWidth, Valid(UInt(pregSz.W))))

    // Branch info for starting new allocation lists.
    val ren_br_tags   = Input(Vec(plWidth, Valid(UInt(brTagSz.W))))

    // Mispredict info for recovering speculatively allocated registers.
    val brupdate        = Input(new BrUpdateInfo)

    // FastRecovery (FastFlushRestore): committing writers' new and stale pregs, and the restore strobe
    val com_pdsts      = Input(Vec(plWidth, Valid(UInt(pregSz.W))))
    val com_stales     = Input(Vec(plWidth, Valid(UInt(pregSz.W))))
    val restore_commit = Input(Bool())

    val debug = new Bundle {
      val pipeline_empty = Input(Bool())
      val freelist = Output(Bits(numPregs.W))
      val isprlist = Output(Bits(numPregs.W))
    }
  })
  // The free list register array and its branch allocation lists.
  val free_list = RegInit(UInt(numPregs.W), ~(1.U(numPregs.W)))
  val br_alloc_lists = Reg(Vec(maxBrCount, UInt(numPregs.W)))

  // FastRecovery: pregs held by the committed state (p0 always). Set by each committing pdst, cleared by its stale_pdst
  // (a same-cycle pdst->stale pair of one ldst ends cleared: set first, then clear).
  val com_alloc = RegInit(1.U(numPregs.W))
  val com_set = io.com_pdsts.map(d => UIntToOH(d.bits)(numPregs-1,0) & Fill(n, d.valid)).reduce(_|_)
  val com_clr = io.com_stales.map(d => UIntToOH(d.bits)(numPregs-1,0) & Fill(n, d.valid)).reduce(_|_)
  if (enableFastFlushRestore) {
    com_alloc := ((com_alloc | com_set) & ~com_clr) | 1.U(numPregs.W)
  }
  val ffr = enableFastFlushRestore.B && io.restore_commit

  // Select pregs from the free list.
  val sels = SelectFirstN(free_list, plWidth)
  val sel_fire  = Wire(Vec(plWidth, Bool()))

  // Allocations seen by branches in each pipeline slot.
  val allocs = io.alloc_pregs map (a => UIntToOH(a.bits))
  val alloc_masks = (allocs zip io.reqs).scanRight(0.U(n.W)) { case ((a,r),m) => m | a & Fill(n,r) }

  // Masks that modify the freelist array.
  val sel_mask = (sels zip sel_fire) map { case (s,f) => s & Fill(n,f) } reduce(_|_)
  val br_deallocs = br_alloc_lists(io.brupdate.b2.uop.br_tag) & Fill(n, io.brupdate.b2.mispredict)
  val dealloc_mask = io.dealloc_pregs.map(d => UIntToOH(d.bits)(numPregs-1,0) & Fill(n,d.valid)).reduce(_|_) | br_deallocs

  val br_slots = VecInit(io.ren_br_tags.map(tag => tag.valid)).asUInt
  // Create branch allocation lists.
  for (i <- 0 until maxBrCount) {
    val list_req = VecInit(io.ren_br_tags.map(tag => UIntToOH(tag.bits)(i))).asUInt & br_slots
    val new_list = list_req.orR
    br_alloc_lists(i) := Mux(new_list, Mux1H(list_req, alloc_masks.slice(1, plWidth+1)),
                                       br_alloc_lists(i) & ~br_deallocs | alloc_masks(0))
  }

  // Update the free list.
  free_list := (free_list & ~sel_mask | dealloc_mask) & ~(1.U(numPregs.W))
  // FastRecovery: restore = everything the committed state and the per-lane preselects (r_sel, already out of
  // free_list) do not hold. No new preselect fires this cycle (sel_fire below), so nothing is handed out twice.
  val held = (0 until plWidth).map(w => UIntToOH(io.alloc_pregs(w).bits)(numPregs-1,0) &
                                        Fill(n, io.alloc_pregs(w).valid)).reduce(_|_)
  when (ffr) { free_list := ~(com_alloc | held) & ~(1.U(numPregs.W)) }

  // Pipeline logic | hookup outputs.
  for (w <- 0 until plWidth) {
    val can_sel = sels(w).orR
    val r_valid = RegInit(false.B)
    val r_sel   = RegEnable(OHToUInt(sels(w)), sel_fire(w))

    r_valid := r_valid && !io.reqs(w) || can_sel && !ffr        // FastRecovery: no new preselect in the restore cycle
    sel_fire(w) := (!r_valid || io.reqs(w)) && can_sel && !ffr  //   (r_sel is RegEnable(sel_fire): both must agree)

    io.alloc_pregs(w).bits  := r_sel
    io.alloc_pregs(w).valid := r_valid
  }

  io.debug.freelist := free_list | io.alloc_pregs.map(p => UIntToOH(p.bits) & Fill(n,p.valid)).reduce(_|_)
  io.debug.isprlist := 0.U  // TODO track commit free list.

  assert (!(io.debug.freelist & dealloc_mask).orR, "[freelist] Returning a free physical register.")
  assert (!io.debug.pipeline_empty || PopCount(io.debug.freelist) >= (numPregs - numLregs - 1).U,
    "[freelist] Leaking physical registers.")
}
