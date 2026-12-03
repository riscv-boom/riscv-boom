package boom.v5.ifu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.{Field, Parameters}
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink._

import boom.v5.common._
import boom.v5.util.{BoomCoreStringPrefix, MaskLower, MaskUpper, WrapInc}

import scala.math.min





class TageResp extends Bundle {
  val ctr = UInt(3.W)
  val u   = UInt(2.W)
}

// SlotWay8-TAGE: the TAGE table interface, shared by the per-slot-column table (TageTable) and the slot-tagged way
// table (TageWayTable); the way fields exist only with ways > 0
class TageTableIO(val ways: Int)(implicit p: Parameters) extends BoomBundle()(p)
  with HasBoomFrontendParameters
{
  val f1_req_valid = Input(Bool())
  val f1_req_pc    = Input(UInt(vaddrBitsExtended.W))
  val f1_req_ghist = Input(UInt(globalHistoryLength.W))

  val f3_resp = Output(Vec(bankWidth, Valid(new TageResp)))
  // EarlyPredict: the s2 tag-compare result one cycle earlier (combinational), for the f2 direction
  val f2_resp = Output(Vec(bankWidth, Valid(new TageResp)))

  val update_mask    = Input(Vec(bankWidth, Bool()))
  val update_taken   = Input(Vec(bankWidth, Bool()))
  val update_alloc   = Input(Vec(bankWidth, Bool()))
  val update_old_ctr = Input(Vec(bankWidth, UInt(3.W)))

  val update_pc    = Input(UInt())
  val update_hist  = Input(UInt())
  // TimingTageUpdateHash: the same hash after its existing S1->S2 register, supplied by the bank.
  val update_hash_idx = if (enableTimingTageUpdateHash) Some(Input(UInt())) else None
  val update_hash_tag = if (enableTimingTageUpdateHash) Some(Input(UInt())) else None
  // TimingTageBypCmp: that hash before the register (the S1 hash), for the way table's registered write-bypass compares
  val update_hash_idx_s1 = if (enableTimingTageUpdateHash && enableTimingTageBypCmp) Some(Input(UInt())) else None
  val update_hash_tag_s1 = if (enableTimingTageUpdateHash && enableTimingTageBypCmp) Some(Input(UInt())) else None

  val update_u_mask = Input(Vec(bankWidth, Bool()))
  val update_u = Input(Vec(bankWidth, UInt(2.W)))

  // SlotWay8-TAGE (ways > 0): the way supplying each slot's f3 hit, whether the row has a replaceable way (invalid or
  // u == 0) at f3 and the lowest one, and the way each slot's update writes
  val f3_way        = if (ways > 0) Some(Output(Vec(bankWidth, UInt(log2Ceil(ways).W)))) else None
  val f3_free_valid = if (ways > 0) Some(Output(Bool())) else None
  val f3_free_way   = if (ways > 0) Some(Output(UInt(log2Ceil(ways).W))) else None
  val update_way    = if (ways > 0) Some(Input(Vec(bankWidth, UInt(log2Ceil(ways).W)))) else None
}

// SlotWay8-TAGE: what the TAGE bank needs from either table kind
abstract class TageTableBase(implicit p: Parameters) extends BoomModule()(p)
  with HasBoomFrontendParameters
{
  val io: TageTableIO
  val mems: Seq[Tuple3[String, Int, Int]]
  // Pure combinational hash of the arguments and this table's constant geometry. The bank uses this exact
  // implementation when moving the update hash before its register, including the way table's ITTAGE variant.
  def compute_tag_and_hash(unhashed_idx: UInt, hist: UInt): (UInt, UInt)
}

class TageTable(val nRows: Int, val tagSz: Int, val histLength: Int, val uBitPeriod: Int)
  (implicit p: Parameters) extends TageTableBase()(p)
{
  require(histLength <= globalHistoryLength)

  val nWrBypassEntries = 2
  val io = IO(new TageTableIO(0))

  def compute_folded_hist(hist: UInt, l: Int) = {
    val nChunks = (histLength + l - 1) / l
    val hist_chunks = (0 until nChunks) map {i =>
      hist(min((i+1)*l, histLength)-1, i*l)
    }
    hist_chunks.reduce(_^_)
  }

  def compute_tag_and_hash(unhashed_idx: UInt, hist: UInt) = {
    val idx_history = compute_folded_hist(hist, log2Ceil(nRows))
    val idx = (unhashed_idx ^ idx_history)(log2Ceil(nRows)-1,0)
    val tag_history = compute_folded_hist(hist, tagSz)
    val tag = ((unhashed_idx >> log2Ceil(nRows)) ^ tag_history)(tagSz-1,0)
    (idx, tag)
  }

  def inc_ctr(ctr: UInt, taken: Bool): UInt = {
    Mux(!taken, Mux(ctr === 0.U, 0.U, ctr - 1.U),
                Mux(ctr === 7.U, 7.U, ctr + 1.U))
  }


  val doing_reset = RegInit(true.B)
  val reset_idx = RegInit(0.U(log2Ceil(nRows).W))
  reset_idx := reset_idx + doing_reset
  when (reset_idx === (nRows-1).U) { doing_reset := false.B }


  class TageEntry extends Bundle {
    val valid = Bool() // TODO: Remove this valid bit
    val tag = UInt(tagSz.W)
    val ctr = UInt(3.W)
  }


  val tageEntrySz = 1 + tagSz + 3

  val (s1_hashed_idx, s1_tag) = compute_tag_and_hash(fetchIdx(io.f1_req_pc), io.f1_req_ghist)

  val hi_us  = SyncReadMem(nRows, Vec(bankWidth, Bool()))
  val lo_us  = SyncReadMem(nRows, Vec(bankWidth, Bool()))
  val table  = SyncReadMem(nRows, Vec(bankWidth, UInt(tageEntrySz.W)))

  val mems = Seq((f"tage_l$histLength", nRows, bankWidth * tageEntrySz))

  val s2_tag       = RegNext(s1_tag)

  val s2_req_rtage = VecInit(table.read(s1_hashed_idx, io.f1_req_valid).map(_.asTypeOf(new TageEntry)))
  val s2_req_rhius = hi_us.read(s1_hashed_idx, io.f1_req_valid)
  val s2_req_rlous = lo_us.read(s1_hashed_idx, io.f1_req_valid)
  val s2_req_rhits = VecInit(s2_req_rtage.map(e => e.valid && e.tag === s2_tag && !doing_reset))

  for (w <- 0 until bankWidth) {
    // EarlyPredict: f3_resp is this registered
    io.f2_resp(w).valid    := s2_req_rhits(w)
    io.f2_resp(w).bits.u   := Cat(s2_req_rhius(w), s2_req_rlous(w))
    io.f2_resp(w).bits.ctr := s2_req_rtage(w).ctr
    // This bit indicates the TAGE table matched here
    io.f3_resp(w).valid    := RegNext(s2_req_rhits(w))
    io.f3_resp(w).bits.u   := RegNext(Cat(s2_req_rhius(w), s2_req_rlous(w)))
    io.f3_resp(w).bits.ctr := RegNext(s2_req_rtage(w).ctr)
  }

  val clear_u_ctr = RegInit(0.U((log2Ceil(uBitPeriod) + log2Ceil(nRows) + 1).W))
  when (doing_reset) { clear_u_ctr := 1.U } .otherwise { clear_u_ctr := clear_u_ctr + 1.U }

  val doing_clear_u = clear_u_ctr(log2Ceil(uBitPeriod)-1,0) === 0.U
  val doing_clear_u_hi = doing_clear_u && clear_u_ctr(log2Ceil(uBitPeriod) + log2Ceil(nRows)) === 1.U
  val doing_clear_u_lo = doing_clear_u && clear_u_ctr(log2Ceil(uBitPeriod) + log2Ceil(nRows)) === 0.U
  val clear_u_idx = clear_u_ctr >> log2Ceil(uBitPeriod)

  val (update_idx, update_tag) = if (enableTimingTageUpdateHash) {
    (io.update_hash_idx.get, io.update_hash_tag.get)
  } else compute_tag_and_hash(fetchIdx(io.update_pc), io.update_hist)

  val update_wdata = Wire(Vec(bankWidth, new TageEntry))

  table.write(
    Mux(doing_reset, reset_idx                                          , update_idx),
    Mux(doing_reset, VecInit(Seq.fill(bankWidth) { 0.U(tageEntrySz.W) }), VecInit(update_wdata.map(_.asUInt))),
    Mux(doing_reset, ~(0.U(bankWidth.W))                                , io.update_mask.asUInt).asBools
  )

  val update_hi_wdata = Wire(Vec(bankWidth, Bool()))
  hi_us.write(
    Mux(doing_reset, reset_idx, Mux(doing_clear_u_hi, clear_u_idx, update_idx)),
    Mux(doing_reset || doing_clear_u_hi, VecInit((0.U(bankWidth.W)).asBools), update_hi_wdata),
    Mux(doing_reset || doing_clear_u_hi, ~(0.U(bankWidth.W)), io.update_u_mask.asUInt).asBools
  )

  val update_lo_wdata = Wire(Vec(bankWidth, Bool()))
  lo_us.write(
    Mux(doing_reset, reset_idx, Mux(doing_clear_u_lo, clear_u_idx, update_idx)),
    Mux(doing_reset || doing_clear_u_lo, VecInit((0.U(bankWidth.W)).asBools), update_lo_wdata),
    Mux(doing_reset || doing_clear_u_lo, ~(0.U(bankWidth.W)), io.update_u_mask.asUInt).asBools
  )

  val wrbypass_tags    = Reg(Vec(nWrBypassEntries, UInt(tagSz.W)))
  val wrbypass_idxs    = Reg(Vec(nWrBypassEntries, UInt(log2Ceil(nRows).W)))
  val wrbypass         = Reg(Vec(nWrBypassEntries, Vec(bankWidth, UInt(3.W))))
  val wrbypass_enq_idx = RegInit(0.U(log2Ceil(nWrBypassEntries).W))

  val wrbypass_hits    = VecInit((0 until nWrBypassEntries) map { i =>
    !doing_reset &&
    wrbypass_tags(i) === update_tag &&
    wrbypass_idxs(i) === update_idx
  })
  val wrbypass_hit     = wrbypass_hits.reduce(_||_)
  val wrbypass_hit_idx = PriorityEncoder(wrbypass_hits)

  for (w <- 0 until bankWidth) {
    update_wdata(w).ctr   := Mux(io.update_alloc(w),
      Mux(io.update_taken(w), 4.U,
                              3.U
      ),
      Mux(wrbypass_hit,       inc_ctr(wrbypass(wrbypass_hit_idx)(w), io.update_taken(w)),
                              inc_ctr(io.update_old_ctr(w), io.update_taken(w))
      )
    )
    update_wdata(w).valid := true.B
    update_wdata(w).tag   := update_tag

    update_hi_wdata(w)    := io.update_u(w)(1)
    update_lo_wdata(w)    := io.update_u(w)(0)
  }

  when (io.update_mask.reduce(_||_)) {
    when (wrbypass_hits.reduce(_||_)) {
      wrbypass(wrbypass_hit_idx) := VecInit(update_wdata.map(_.ctr))
    } .otherwise {
      wrbypass     (wrbypass_enq_idx) := VecInit(update_wdata.map(_.ctr))
      wrbypass_tags(wrbypass_enq_idx) := update_tag
      wrbypass_idxs(wrbypass_enq_idx) := update_idx
      wrbypass_enq_idx := WrapInc(wrbypass_enq_idx, nWrBypassEntries)
    }
  }



}


/** SlotWay8-TAGE (struct design, branch_predictor): a TAGE table whose rows hold `ways` slot-tagged entries
 *  {valid, slot, tag, ctr} (u in the hi / lo arrays) instead of one direct-mapped entry per slot, so any slot's branch
 *  can take any way of its row. f1 read, f2 compare, f3 register (TageTable's timing). Slot w hits on a way with
 *  valid && tag match && slot == w; the way is selected one-hot (the slot decode runs beside the tag compare; a rare
 *  duplicate (tag, slot) resolves to the lowest way), so no index mux sits after the compare. Each slot's update writes
 *  the way recorded in its meta (provider, alt or allocation way). Duplicate guard: an allocation whose (tag, slot) the
 *  2-entry write bypass shows in a way of the same row (allocated since this update's lookup) trains that way instead,
 *  which keeps (tag, slot) unique in a row. Per way an allocation wins over a trained entry, and a trained entry's
 *  u write over a u-only clear. f3 also reports the row's replaceable way (lowest invalid or u == 0) for an allocation.
 *  ittageTagHash: tag = (idx >> r) ^ (idx >> 2r) ^ fold(h, t) ^ (fold(h, t-1) << 1), so a table's tag fold never equals
 *  its index fold. Reset clears every way (valid = 0); the periodic u clear clears all ways of a row. */
class TageWayTable(val nRows: Int, val tagSz: Int, val histLength: Int, val uBitPeriod: Int, val ways: Int,
                   val ittageTagHash: Boolean, val wayVictim: Boolean = false)
  (implicit p: Parameters) extends TageTableBase()(p)
{
  require(histLength <= globalHistoryLength)
  require(isPow2(nRows) && isPow2(ways) && ways >= 2 && bankWidth >= 2 && tagSz >= 2)

  val nWrBypassEntries = 2
  val io = IO(new TageTableIO(ways))

  val tRowBits  = log2Ceil(nRows)
  val slotBits = log2Ceil(bankWidth)
  val tWayBits  = log2Ceil(ways)

  def compute_folded_hist(hist: UInt, l: Int) = {
    val nChunks = (histLength + l - 1) / l
    val hist_chunks = (0 until nChunks) map {i =>
      hist(min((i+1)*l, histLength)-1, i*l)
    }
    hist_chunks.reduce(_^_)
  }

  def compute_tag_and_hash(unhashed_idx: UInt, hist: UInt) = {
    val idx = (unhashed_idx ^ compute_folded_hist(hist, tRowBits))(tRowBits-1,0)
    val tag = if (ittageTagHash) {
      ((unhashed_idx >> tRowBits) ^ (unhashed_idx >> (2*tRowBits)) ^ compute_folded_hist(hist, tagSz) ^
        (compute_folded_hist(hist, tagSz-1) << 1))(tagSz-1,0)
    } else {
      ((unhashed_idx >> tRowBits) ^ compute_folded_hist(hist, tagSz))(tagSz-1,0)
    }
    (idx, tag)
  }

  def inc_ctr(ctr: UInt, taken: Bool): UInt = {
    Mux(!taken, Mux(ctr === 0.U, 0.U, ctr - 1.U),
                Mux(ctr === 7.U, 7.U, ctr + 1.U))
  }

  val doing_reset = RegInit(true.B)
  val reset_idx = RegInit(0.U(tRowBits.W))
  reset_idx := reset_idx + doing_reset
  when (reset_idx === (nRows-1).U) { doing_reset := false.B }

  class TageWayEntry extends Bundle {
    val valid = Bool()
    val slot  = UInt(slotBits.W)
    val tag   = UInt(tagSz.W)
    val ctr   = UInt(3.W)
  }
  val wayEntrySz = 1 + slotBits + tagSz + 3

  val (s1_hashed_idx, s1_tag) = compute_tag_and_hash(fetchIdx(io.f1_req_pc), io.f1_req_ghist)

  val hi_us  = SyncReadMem(nRows, Vec(ways, Bool()))
  val lo_us  = SyncReadMem(nRows, Vec(ways, Bool()))
  val table  = SyncReadMem(nRows, Vec(ways, UInt(wayEntrySz.W)))

  val mems = Seq((f"tage_l$histLength", nRows, ways * wayEntrySz))

  val s2_tag       = RegNext(s1_tag)

  val s2_req_rways = VecInit(table.read(s1_hashed_idx, io.f1_req_valid).map(_.asTypeOf(new TageWayEntry)))
  val s2_req_rhius = hi_us.read(s1_hashed_idx, io.f1_req_valid)
  val s2_req_rlous = lo_us.read(s1_hashed_idx, io.f1_req_valid)
  val s2_way_tag_hits = VecInit(s2_req_rways.map(e => e.valid && e.tag === s2_tag && !doing_reset))
  val s2_way_slot_oh  = VecInit(s2_req_rways.map(e => UIntToOH(e.slot, bankWidth))) // beside the tag compare

  for (w <- 0 until bankWidth) {
    // slot w: its hitting way, one-hot (EarlyPredict / L0RegEntry: f2_resp; f3_resp is it registered)
    val hits = VecInit((0 until ways).map(v => s2_way_tag_hits(v) && s2_way_slot_oh(v)(w)))
    // TimingTageSelect: lowest matching way from parallel prefix ORs, including duplicate-tag cases.
    // Avoid the eight-deep priority mux before the counter / u read, without assuming hits are unique.
    val hsel = if (enableTimingTageSelect) {
      val h = hits.asUInt
      h & ~((MaskUpper(h) << 1)(ways-1, 0))
    } else PriorityEncoderOH(hits.asUInt)
    io.f2_resp(w).valid    := hits.asUInt.orR
    io.f2_resp(w).bits.u   := Mux1H(hsel, (0 until ways).map(v => Cat(s2_req_rhius(v), s2_req_rlous(v))))
    io.f2_resp(w).bits.ctr := Mux1H(hsel, s2_req_rways.map(_.ctr))
    io.f3_resp(w).valid    := RegNext(io.f2_resp(w).valid)
    io.f3_resp(w).bits.u   := RegNext(io.f2_resp(w).bits.u)
    io.f3_resp(w).bits.ctr := RegNext(io.f2_resp(w).bits.ctr)
    io.f3_way.get(w)       := RegNext(OHToUInt(hsel))
  }
  // the row's replaceable way for an allocation: the lowest invalid or u == 0 way
  val s2_free = VecInit((0 until ways).map(v => !s2_req_rways(v).valid || !(s2_req_rhius(v) || s2_req_rlous(v))))
  io.f3_free_valid.get := RegNext(s2_free.asUInt.orR && !doing_reset)
  // TageWayVictim: invalid ways first; else among the replaceable (u == 0) ways prefer a weak counter (3 / 4); within a
  // class the first way at or after a pseudo-random start (a free-running LFSR, seeded per table), wrapping. Retimed
  // (iron law): the f2 masks and the start way are registered and the pick runs at f3 on those flops, the same value
  // f3_free_way would get as RegNext of the f2 pick (it feeds only the allocation ways of the FTQ meta), so the f2 path
  // stays the parent's (u-bit read -> free mask -> register)
  if (wayVictim) {
    val inv    = VecInit(s2_req_rways.map(e => !e.valid)).asUInt
    val weak   = VecInit((0 until ways).map(v => s2_free(v) &&
                   (s2_req_rways(v).ctr === 3.U || s2_req_rways(v).ctr === 4.U))).asUInt
    val r      = random.LFSR(16, true.B, Some(BigInt(2 * histLength + 1)))(tWayBits-1, 0)
    val inv_r  = Reg(UInt(ways.W));     inv_r  := inv
    val weak_r = Reg(UInt(ways.W));     weak_r := weak
    val free_r = Reg(UInt(ways.W));     free_r := s2_free.asUInt
    val r_r    = Reg(UInt(tWayBits.W)); r_r    := r
    def pick(m: UInt): UInt = (PriorityEncoder((Cat(m, m) >> r_r)(ways-1, 0)) +& r_r)(tWayBits-1, 0)
    io.f3_free_way.get := Mux(inv_r.orR, PriorityEncoder(inv_r), Mux(weak_r.orR, pick(weak_r), pick(free_r)))
  } else {
    io.f3_free_way.get := RegNext(PriorityEncoder(s2_free))
  }

  val clear_u_ctr = RegInit(0.U((log2Ceil(uBitPeriod) + tRowBits + 1).W))
  when (doing_reset) { clear_u_ctr := 1.U } .otherwise { clear_u_ctr := clear_u_ctr + 1.U }

  val doing_clear_u = clear_u_ctr(log2Ceil(uBitPeriod)-1,0) === 0.U
  val doing_clear_u_hi = doing_clear_u && clear_u_ctr(log2Ceil(uBitPeriod) + tRowBits) === 1.U
  val doing_clear_u_lo = doing_clear_u && clear_u_ctr(log2Ceil(uBitPeriod) + tRowBits) === 0.U
  val clear_u_idx = (clear_u_ctr >> log2Ceil(uBitPeriod))(tRowBits-1,0)

  val (update_idx, update_tag) = if (enableTimingTageUpdateHash) {
    (io.update_hash_idx.get, io.update_hash_tag.get)
  } else compute_tag_and_hash(fetchIdx(io.update_pc), io.update_hist)
  val update_way = io.update_way.get

  // write bypass: the last nWrBypassEntries written rows, per way the {tag, slot, ctr} written there (a trained entry
  // whose meta counter predates a write to it takes the newer counter; an allocation it already holds becomes training)
  val byp_row  = Reg(Vec(nWrBypassEntries, UInt(tRowBits.W)))
  val byp_vld  = RegInit(VecInit(Seq.fill(nWrBypassEntries)(VecInit(Seq.fill(ways)(false.B)))))
  val byp_tag  = Reg(Vec(nWrBypassEntries, Vec(ways, UInt(tagSz.W))))
  val byp_slot = Reg(Vec(nWrBypassEntries, Vec(ways, UInt(slotBits.W))))
  val byp_ctr  = Reg(Vec(nWrBypassEntries, Vec(ways, UInt(3.W))))
  val byp_enq  = RegInit(0.U(log2Ceil(nWrBypassEntries).W))
  // TimingTageBypCmp (timing): the bypass's row / tag equalities with this update's hash, registered from the S1 hash
  // (update_idx / update_tag are always last cycle's S1 hash, a plain RegNext in the bank) and corrected for that
  // cycle's bypass write: an entry / way written then holds that cycle's update_idx / update_tag. The registered hash
  // (2 ns clock-to-Q at its fan-out) no longer runs 2 row and 16 tag compares in front of the dup / hit / counter /
  // way select chain into the table's write data; that chain now starts at these flops.
  val bypCmp     = enableTimingTageBypCmp && enableTimingTageUpdateHash
  val byp_row_eq = Wire(Vec(nWrBypassEntries, Bool()))
  val byp_tag_eq = Wire(Vec(nWrBypassEntries, Vec(ways, Bool())))
  val byp_wr_row = Reg(Vec(nWrBypassEntries, Bool()))            // TimingTageBypCmp: written below with the bypass
  val byp_wr_tag = Reg(Vec(nWrBypassEntries, Vec(ways, Bool())))
  if (bypCmp) {
    val u1_idx  = io.update_hash_idx_s1.get
    val u1_tag  = io.update_hash_tag_s1.get
    val pre_row = RegNext(VecInit(byp_row.map(_ === u1_idx)))
    val pre_tag = RegNext(VecInit(byp_tag.map(t => VecInit(t.map(_ === u1_tag)))))
    val prv_row = RegNext(update_idx === u1_idx)
    val prv_tag = RegNext(update_tag === u1_tag)
    for (e <- 0 until nWrBypassEntries) {
      byp_row_eq(e) := Mux(byp_wr_row(e), prv_row, pre_row(e))
      for (v <- 0 until ways) { byp_tag_eq(e)(v) := Mux(byp_wr_tag(e)(v), prv_tag, pre_tag(e)(v)) }
    }
    when (!reset.asBool) {
      for (e <- 0 until nWrBypassEntries) {
        assert(!byp_vld(e).asUInt.orR || byp_row_eq(e) === (byp_row(e) === update_idx), "TimingTageBypCmp: row compare")
        for (v <- 0 until ways) {
          assert(!byp_vld(e)(v) || byp_tag_eq(e)(v) === (byp_tag(e)(v) === update_tag), "TimingTageBypCmp: tag compare")
        }
      }
    }
  } else {
    for (e <- 0 until nWrBypassEntries) {
      byp_row_eq(e) := byp_row(e) === update_idx
      for (v <- 0 until ways) { byp_tag_eq(e)(v) := byp_tag(e)(v) === update_tag }
    }
  }
  val byp_row_hits = VecInit((0 until nWrBypassEntries).map(e => byp_vld(e).asUInt.orR && byp_row_eq(e)))

  // per slot: the way it writes, whether it allocates, and the counter it writes there
  val slot_way   = Wire(Vec(bankWidth, UInt(tWayBits.W)))
  val slot_alloc = Wire(Vec(bankWidth, Bool()))
  val slot_ctr   = Wire(Vec(bankWidth, UInt(3.W)))
  for (w <- 0 until bankWidth) {
    // the duplicate guard: (tag, slot w) already written into a way of this row since the lookup
    val dups    = for (e <- 0 until nWrBypassEntries; v <- 0 until ways) yield
                    (byp_row_hits(e) && byp_vld(e)(v) && byp_tag_eq(e)(v) && byp_slot(e)(v) === w.U)
    val dup_way = PriorityMux(dups, (0 until nWrBypassEntries).flatMap(e => (0 until ways).map(v => v.U(tWayBits.W))))
    val conv    = io.update_mask(w) && io.update_alloc(w) && dups.reduce(_||_)
    val v       = Mux(conv, dup_way, update_way(w))
    slot_way(w)   := v
    slot_alloc(w) := io.update_mask(w) && io.update_alloc(w) && !conv
    val hits    = (0 until nWrBypassEntries).map(e => byp_row_hits(e) && byp_vld(e)(v) && byp_tag_eq(e)(v) &&
                                                      byp_slot(e)(v) === w.U)
    val old_ctr = Mux(hits.reduce(_||_), PriorityMux(hits, (0 until nWrBypassEntries).map(e => byp_ctr(e)(v))),
                      io.update_old_ctr(w))
    slot_ctr(w) := Mux(slot_alloc(w), Mux(io.update_taken(w), 4.U, 3.U), inc_ctr(old_ctr, io.update_taken(w)))
  }

  // per way: the slot whose entry (and u bits) the update writes there
  val way_wmask  = Wire(Vec(ways, Bool()))
  val way_wdata  = Wire(Vec(ways, new TageWayEntry))
  val u_wmask    = Wire(Vec(ways, Bool()))
  val u_hi_wdata = Wire(Vec(ways, Bool()))
  val u_lo_wdata = Wire(Vec(ways, Bool()))
  for (v <- 0 until ways) {
    val tgt     = (0 until bankWidth).map(w => slot_way(w) === v.U)
    val e_any   = (0 until bankWidth).map(w => tgt(w) && io.update_mask(w))
    val e_alloc = (0 until bankWidth).map(w => tgt(w) && slot_alloc(w))
    val e_sel   = Mux(e_alloc.reduce(_||_), PriorityEncoderOH(VecInit(e_alloc).asUInt),
                                            PriorityEncoderOH(VecInit(e_any).asUInt))
    way_wmask(v)       := e_any.reduce(_||_)
    way_wdata(v).valid := true.B
    way_wdata(v).slot  := OHToUInt(e_sel)
    way_wdata(v).tag   := update_tag
    way_wdata(v).ctr   := Mux1H(e_sel, slot_ctr)

    val u_any   = (0 until bankWidth).map(w => tgt(w) && io.update_u_mask(w))
    val u_alloc = (0 until bankWidth).map(w => u_any(w) && slot_alloc(w))
    val u_train = (0 until bankWidth).map(w => u_any(w) && io.update_mask(w))
    val u_sel   = Mux(u_alloc.reduce(_||_), PriorityEncoderOH(VecInit(u_alloc).asUInt),
                  Mux(u_train.reduce(_||_), PriorityEncoderOH(VecInit(u_train).asUInt),
                                            PriorityEncoderOH(VecInit(u_any).asUInt)))
    u_wmask(v)    := u_any.reduce(_||_)
    u_hi_wdata(v) := Mux1H(u_sel, io.update_u.map(_(1)))
    u_lo_wdata(v) := Mux1H(u_sel, io.update_u.map(_(0)))
  }

  table.write(
    Mux(doing_reset, reset_idx                                     , update_idx),
    Mux(doing_reset, VecInit(Seq.fill(ways) { 0.U(wayEntrySz.W) }), VecInit(way_wdata.map(_.asUInt))),
    Mux(doing_reset, ~(0.U(ways.W))                                , way_wmask.asUInt).asBools
  )

  hi_us.write(
    Mux(doing_reset, reset_idx, Mux(doing_clear_u_hi, clear_u_idx, update_idx)),
    Mux(doing_reset || doing_clear_u_hi, VecInit((0.U(ways.W)).asBools), u_hi_wdata),
    Mux(doing_reset || doing_clear_u_hi, ~(0.U(ways.W)), u_wmask.asUInt).asBools
  )

  lo_us.write(
    Mux(doing_reset, reset_idx, Mux(doing_clear_u_lo, clear_u_idx, update_idx)),
    Mux(doing_reset || doing_clear_u_lo, VecInit((0.U(ways.W)).asBools), u_lo_wdata),
    Mux(doing_reset || doing_clear_u_lo, ~(0.U(ways.W)), u_wmask.asUInt).asBools
  )

  val byp_hit     = byp_row_hits.reduce(_||_)
  val byp_hit_idx = PriorityEncoder(byp_row_hits)
  val byp_tgt     = Mux(byp_hit, byp_hit_idx, byp_enq)
  when (doing_reset) {
    byp_vld.foreach(_.foreach(_ := false.B))
  } .elsewhen (way_wmask.asUInt.orR) {
    byp_row(byp_tgt) := update_idx
    for (v <- 0 until ways) {
      when (way_wmask(v)) {
        byp_vld (byp_tgt)(v) := true.B
        byp_tag (byp_tgt)(v) := update_tag
        byp_slot(byp_tgt)(v) := way_wdata(v).slot
        byp_ctr (byp_tgt)(v) := way_wdata(v).ctr
      } .elsewhen (!byp_hit) {
        byp_vld (byp_tgt)(v) := false.B
      }
    }
    when (!byp_hit) { byp_enq := WrapInc(byp_enq, nWrBypassEntries) }
  }
  // TimingTageBypCmp: which bypass entry / ways this cycle's write puts update_idx / update_tag into
  if (bypCmp) {
    for (e <- 0 until nWrBypassEntries) {
      byp_wr_row(e) := !doing_reset && way_wmask.asUInt.orR && byp_tgt === e.U
      for (v <- 0 until ways) { byp_wr_tag(e)(v) := !doing_reset && way_wmask(v) && byp_tgt === e.U }
    }
  }
}


case class BoomTageParams(
  //                                           nSets, histLen, tagSz
  tableInfo: Seq[Tuple3[Int, Int, Int]] = Seq((  128,       2,     7),
                                              (  128,       4,     7),
                                              (  256,       8,     8),
                                              (  256,      16,     8),
                                              (  128,      32,     9),
                                              (  128,      64,     9)),
  uBitPeriod: Int = 2048,
  // Tage8RasCkpt: two-entry allocation, alt-entry update for newly allocated providers, adaptive alt-on-new-allocation
  // (per-bank use_alt_on_na counter). With false the predictor is the stock BOOM TAGE, bit for bit.
  tage8: Boolean = false,
  // TageSC: statistical corrector over the TAGE8 prediction, scRows rows per table per bank (needs tage8: the update
  // rebuilds TAGE's prediction from its alt_pred meta). With false the bank is the Tage8RasCkpt TAGE, bit for bit.
  sc: Boolean = false,
  scRows: Int = 64,
  // SlotWay8-TAGE: each table row holds slotWays slot-tagged ways (TageWayTable; needs tage8) instead of bankWidth
  // per-slot columns (0: the per-slot columns, bit for bit); ittageTagHash: the way tables' ITTAGE-form tag hash
  slotWays: Int = 0,
  ittageTagHash: Boolean = false,
  // TageWayVictim: the way tables' allocation victim (lowest invalid; else weak u == 0; else any u == 0; from a per-table
  // LFSR start way). With false the way table is the SlotWay8-TAGE one, bit for bit.
  wayVictim: Boolean = false
)


class TageBranchPredictorBank(params: BoomTageParams = BoomTageParams())(implicit p: Parameters) extends BranchPredictorBank()(p)
{
  val tageUBitPeriod = params.uBitPeriod
  val tageNTables    = params.tableInfo.size
  val tage8          = params.tage8 // Tage8RasCkpt
  val tageSC         = params.sc    // TageSC
  require(!tageSC || tage8, "TageSC needs TAGE8 (its alt_pred meta)")
  require(!tageSC || (isPow2(params.scRows) && params.scRows >= 2))
  // SlotWay8-TAGE: slot-tagged way tables (their provider / alt / allocation ways ride in the TAGE8 meta)
  val slotWays       = params.slotWays
  val tageWayBits    = log2Ceil(slotWays max 2)
  require(slotWays == 0 || (tage8 && isPow2(slotWays) && slotWays >= 2), "SlotWay8-TAGE: TAGE8 with a power-of-two >= 2 ways")
  require(slotWays > 0 || !params.ittageTagHash, "SlotWay8-TAGE: the ITTAGE-form tag hash is built in the way tables only")

  class TageMeta extends Bundle
  {
    val provider      = Vec(bankWidth, Valid(UInt(log2Ceil(tageNTables).W)))
    val alt_differs   = Vec(bankWidth, Output(Bool()))
    val provider_u    = Vec(bankWidth, Output(UInt(2.W)))
    val provider_ctr  = Vec(bankWidth, Output(UInt(3.W)))
    val allocate      = Vec(bankWidth, Valid(UInt(log2Ceil(tageNTables).W)))
    // Tage8RasCkpt (TAGE8 only): the second allocation, the alt provider (next-longest hitting table below the
    // provider) and its counter, and altpred including the base predictor: 26 meta bits per slot in all
    val allocate2     = if (tage8) Some(Vec(bankWidth, Valid(UInt(log2Ceil(tageNTables).W)))) else None
    val alt           = if (tage8) Some(Vec(bankWidth, Valid(UInt(log2Ceil(tageNTables).W)))) else None
    val alt_ctr       = if (tage8) Some(Vec(bankWidth, UInt(3.W))) else None
    val alt_pred      = if (tage8) Some(Vec(bankWidth, Bool())) else None
    // TageSC: the corrector's own prediction and its low-confidence flag (|S| < theta) for the (tp, cc) selected at f3
    val sc_pred       = if (tageSC) Some(Vec(bankWidth, Bool())) else None
    val sc_low        = if (tageSC) Some(Vec(bankWidth, Bool())) else None
    // SlotWay8-TAGE (slotWays > 0): the ways of the provider, the alt provider and the two allocations (alloc_way: an
    // LFSR way when no table was allocatable; its u bits are then cleared in each table longer than the provider)
    val provider_way  = if (slotWays > 0) Some(Vec(bankWidth, UInt(tageWayBits.W))) else None
    val alt_way       = if (slotWays > 0) Some(Vec(bankWidth, UInt(tageWayBits.W))) else None
    val alloc_way     = if (slotWays > 0) Some(Vec(bankWidth, UInt(tageWayBits.W))) else None
    val alloc2_way    = if (slotWays > 0) Some(Vec(bankWidth, UInt(tageWayBits.W))) else None
  }

  val f3_meta = Wire(new TageMeta)
  override val metaSz = f3_meta.asUInt.getWidth
  require(metaSz <= bpdMaxMetaLength)

  def inc_u(u: UInt, alt_differs: Bool, mispredict: Bool): UInt = {
    Mux(!alt_differs, u,
    Mux(mispredict, Mux(u === 0.U, 0.U, u - 1.U),
                    Mux(u === 3.U, 3.U, u + 1.U)))
  }

  val tt = params.tableInfo map {
    case (n, l, s) => {
      // SlotWay8-TAGE: slot-tagged way rows, or the per-slot columns
      val t: TageTableBase =
        if (slotWays > 0) Module(new TageWayTable(n, s, l, params.uBitPeriod, slotWays, params.ittageTagHash, params.wayVictim))
        else              Module(new TageTable(n, s, l, params.uBitPeriod))
      t.io.f1_req_valid := RegNext(io.f0_valid)
      t.io.f1_req_pc    := RegNext(io.f0_pc)
      t.io.f1_req_ghist := io.f1_ghist
      (t, t.mems)
    }
  }
  val tables = tt.map(_._1)
  // TageSC: per table a prediction copy and a training copy (B0, B1, G6, G16, L4, L11), 6-bit counters
  val scCols  = (bankWidth / 2) max 1
  val scNs    = Seq(2*scCols, 4*scCols, 2*scCols, 2*scCols, 2*scCols, 2*scCols) // counters per row
  val scNames = Seq("b0", "b1", "g6", "g16", "l4", "l11")
  val mems = tt.map(_._2).flatten ++ (if (tageSC) (scNames zip scNs).flatMap { case (nm, n) =>
    Seq((s"tage_sc_${nm}_pred", params.scRows, n * 6), (s"tage_sc_${nm}_train", params.scRows, n * 6)) } else Nil)

  val f3_resps = VecInit(tables.map(_.io.f3_resp))

  // Tage8RasCkpt: per-bank alt-on-new-allocation counter; a newly allocated provider (weak, u == 0) defers to
  // altpred only while it is >= 8 (trained at commit, below). (Declared before EarlyPredict's f2 decision, which uses it.)
  val use_alt_on_na = RegInit(8.U(4.W))

  // TageSC: statistical corrector. Six SRAM tables of 6-bit signed counters, scRows rows each (per bank); a row's entries
  // are indexed (column = slot >> 1, TAGE prediction tp) and, for B1, also hc (TAGE provider counter 0/1/6/7):
  //   B0 bias, B1 bias x confidence (rows: the fetch block), G6 / G16 (the block hashed with the bank's 6 / 16 youngest
  //   global-history bits), L4 / L11 (with its 4 / 11-bit block-local history); plus B2, ten flop counters indexed
  //   (cc, tp), cc = TAGE confidence class (provider counter 3/4 -> 0, 2/5 -> 1, 1/6 -> 2, 0/7 -> 3, no provider -> 4).
  // S = sum(2c+1) over the 7 selected counters; the SC predicts S >= 0 and overrides tp when it disagrees and
  // |S| >= 3*theta/4 (cc 2, 3) or >= theta/4 (else), theta = thr >> 3 (per-bank, 12 bits, reset 280). Read at f1 with
  // the TAGE tables; at f2 the final bit is precomputed for every (tp, cc) and selected by the f2 TAGE decision
  // (EarlyPredict); the same bits, registered, are selected by the f3 decision. Trained at commit (below).
  def scConf(provided: Bool, ctr: UInt): UInt = Mux(provided, Mux(ctr(2), ctr(1,0), 3.U(2.W) - ctr(1,0)), 4.U(3.W))
  val scIdxBits = log2Ceil(params.scRows)
  def scCol(w: Int): Int = (w / 2) min (scCols - 1)
  val scLhLen   = if (useLHist) localHistoryLength else 0
  def scFold(h: UInt, len: Int): UInt =
    if (len <= 0) 0.U(scIdxBits.W)
    else (0 until len by scIdxBits).map(lo => h(min(lo + scIdxBits, len) - 1, lo).pad(scIdxBits)).reduce(_ ^ _)
  // rows of B0, B1, G6, G16, L4, L11 for a bank lookup / update (pc, the bank's global history, its block-local history)
  def scRowsOf(pc: UInt, gh: UInt, lh: UInt): Seq[UInt] = {
    val fi   = fetchIdx(pc)
    val base = (fi ^ (fi >> scIdxBits))(scIdxBits-1, 0)
    def salt(s: Int) = (s % params.scRows).U(scIdxBits.W)
    Seq(base, base,
        base ^ scFold(gh, 6 min globalHistoryLength)  ^ salt(10),
        base ^ scFold(gh, 16 min globalHistoryLength) ^ salt(48),
        base ^ scFold(lh, 4 min scLhLen)  ^ salt(36),
        base ^ scFold(lh, 11 min scLhLen) ^ salt(63))
  }
  // 2c+1 of a 6-bit two's-complement counter, sign-extended to the 11-bit sum width (|S| <= 7 * 63)
  def scTerm(c: UInt): SInt = Cat(c, 1.U(1.W)).asSInt.pad(11)

  val sc_pred_mems  = if (tageSC) scNs.map(n => SyncReadMem(params.scRows, Vec(n, UInt(6.W)))) else Nil
  val sc_train_mems = if (tageSC) scNs.map(n => SyncReadMem(params.scRows, Vec(n, UInt(6.W)))) else Nil
  val sc_doing_reset = RegInit(tageSC.B)
  val sc_reset_idx   = RegInit(0.U(scIdxBits.W))
  val sc_thr         = RegInit(280.U(12.W))
  val sc_b2          = RegInit(VecInit(Seq.fill(10)(0.U(6.W))))
  // f2 candidates per slot w: [tp][cc] -> SC prediction, low confidence, final bit
  val sc_f2_pred = Wire(Vec(bankWidth, Vec(2, Vec(5, Bool()))))
  val sc_f2_low  = Wire(Vec(bankWidth, Vec(2, Vec(5, Bool()))))
  val sc_f2_F    = Wire(Vec(bankWidth, Vec(2, Vec(5, Bool()))))
  sc_f2_pred := DontCare
  sc_f2_low  := DontCare
  sc_f2_F    := DontCare
  if (tageSC) {
    when (sc_doing_reset) {
      sc_reset_idx := sc_reset_idx + 1.U
      when (sc_reset_idx === (params.scRows - 1).U) { sc_doing_reset := false.B }
    }
    val sc_f1_rows = scRowsOf(s1_pc, io.f1_ghist, io.f1_lhist)
    val sc_f2_raw  = (sc_pred_mems zip sc_f1_rows).map { case (m, r) => m.read(r, s1_valid && !sc_doing_reset) }
    val sc_f2_ok   = RegNext(s1_valid && !sc_doing_reset, false.B)
    val sc_theta   = sc_thr >> 3
    val sc_th_lo   = sc_theta >> 2                          // theta / 4
    val sc_th_hi   = (sc_theta +& (sc_theta << 1)) >> 2     // 3 * theta / 4
    // TimingTageSC: sum(c_i) + 3 fits signed nine bits (-221..220), and S = 2*(sum(c_i)+3)+1.
    // Compress modulo 2^9 without carry propagation, including the constant, then propagate once.
    def scCompress(xs: Seq[UInt]): Seq[UInt] = {
      val width = xs.head.getWidth
      require(xs.forall(_.getWidth == width))
      if (xs.size <= 2) xs else scCompress(xs.grouped(3).flatMap { g =>
        if (g.size < 3) g else {
          val Seq(a, b, c) = g
          Seq(a ^ b ^ c, Cat(((a & b) | (a & c) | (b & c))(width-2, 0), 0.U(1.W)))
        }
      }.toSeq)
    }
    def scCounter(c: UInt): UInt = c.asSInt.pad(9).asUInt
    def scPositive(t: UInt): SInt = Cat(0.U(1.W), t).asSInt.pad(11)
    val sc_theta_pos = scPositive(sc_theta)
    val sc_theta_neg = 0.S(11.W) - sc_theta_pos
    val sc_lo_pos = scPositive(sc_th_lo)
    val sc_hi_pos = scPositive(sc_th_hi)
    val sc_lo_neg = 0.S(11.W) - sc_lo_pos
    val sc_hi_neg = 0.S(11.W) - sc_hi_pos
    for (w <- 0 until bankWidth) {
      val k = scCol(w)
      for (tp <- 0 until 2) {
        val e    = k*2 + tp
        val psum = scTerm(sc_f2_raw(0)(e)) + scTerm(sc_f2_raw(2)(e)) + scTerm(sc_f2_raw(3)(e)) +
                   scTerm(sc_f2_raw(4)(e)) + scTerm(sc_f2_raw(5)(e))
        val p_hc = (0 until 2).map(hc => psum + scTerm(sc_f2_raw(1)(e*2 + hc)))
        // Keep all operands until the full tree is available. Compressing the six common operands to two first
        // serializes six levels into the fused path; the nine-operand tree needs four. Its first two groups still
        // share across confidence classes, while B1, B2 and the threshold enter beside them at the first level.
        val sc_common = if (enableTimingTageSC) {
          Seq(0, 2, 3, 4, 5).map(t => scCounter(sc_f2_raw(t)(e))) :+ 3.U(9.W)
        } else Nil
        // Ten bits also hold A +/- floor(T/2), where A = sum(c_i)+3: -412..411 for the direction thresholds.
        val sc_fused_common = if (enableTimingTageSCFused) {
          Seq(0, 2, 3, 4, 5).map(t => sc_f2_raw(t)(e).asSInt.pad(10).asUInt) :+ 3.U(10.W)
        } else Nil
        for (cc <- 0 until 5) {
          val confident = cc == 2 || cc == 3
          val s = if (enableTimingTageSC) {
            val cs = scCompress(sc_common ++ Seq(scCounter(sc_f2_raw(1)(e*2 + (if (confident) 1 else 0))),
                                                scCounter(sc_b2(cc*2 + tp))))
            Cat(cs(0) + cs(1), 1.U(1.W)).asSInt.pad(11)
          } else p_hc(if (confident) 1 else 0) + scTerm(sc_b2(cc*2 + tp))
          val neg  = s(10)
          val mag  = Mux(neg, 0.S(11.W) - s, s).asUInt
          val scp  = !neg
          // (not named `flip`: it becomes a FIRRTL node name, and gsim's parser rejects the keyword as an identifier)
          val sc_over = sc_f2_ok && (scp =/= (tp == 1).B) && (mag >= (if (confident) sc_th_hi else sc_th_lo))
          sc_f2_pred(w)(tp)(cc) := scp
          if (enableTimingTageSC) {
            // S is odd and never zero. Compare both signed bounds beside the sign bit; no S -> abs(S) chain.
            sc_f2_low(w)(tp)(cc) := s < sc_theta_pos && s > sc_theta_neg
            if (enableTimingTageSCFused) {
              // Odd S = 2*A+1: S >= T iff A >= floor(T/2); S <= -T iff A < -floor(T/2).
              // Add the signed bound before the sole carry propagation, instead of comparing a completed sum.
              val half = (if (confident) sc_th_hi else sc_th_lo) >> 1
              val bound = Cat(0.U(1.W), half).pad(10)
              val delta = if (tp == 0) 0.U(10.W) - bound else bound
              val cs = scCompress(sc_fused_common ++ Seq(
                sc_f2_raw(1)(e*2 + (if (confident) 1 else 0)).asSInt.pad(10).asUInt,
                sc_b2(cc*2 + tp).asSInt.pad(10).asUInt, delta))
              val shifted = cs(0) + cs(1)
              val negative = if (enableTimingTageSCPrefix) {
                // Only bit 9 of the sum is needed: carry into it is a parallel OR of the nine generate terms.
                val prop = cs(0) ^ cs(1)
                val gen = cs(0) & cs(1)
                val carry = VecInit((0 until 9).map(i => gen(i) &&
                  (if (i == 8) true.B else prop(8, i+1).andR))).asUInt.orR
                prop(9) ^ carry
              } else shifted(9)
              if (tp == 0) sc_f2_F(w)(tp)(cc) := sc_f2_ok && !negative
              else         sc_f2_F(w)(tp)(cc) := !(sc_f2_ok && negative)
            } else if (tp == 0) {
              sc_f2_F(w)(tp)(cc) := sc_f2_ok && s >= (if (confident) sc_hi_pos else sc_lo_pos)
            } else {
              sc_f2_F(w)(tp)(cc) := !(sc_f2_ok && s <= (if (confident) sc_hi_neg else sc_lo_neg))
            }
          } else {
            sc_f2_low(w)(tp)(cc) := mag < sc_theta
            sc_f2_F(w)(tp)(cc) := Mux(sc_over, scp, (tp == 1).B)
          }
        }
      }
    }
  }
  val sc_f3_pred = if (tageSC) RegNext(sc_f2_pred) else sc_f2_pred
  val sc_f3_low  = if (tageSC) RegNext(sc_f2_low)  else sc_f2_low
  val sc_f3_F    = if (tageSC) RegNext(sc_f2_F)    else sc_f2_F

  // L0RegEntry: the same f2 decision also checks an L0 packet's registered f1 directions in its first F3 cycle (it then
  // feeds only that check: without EarlyPredict's f2 override the frontend's f2 directions are the registered f1 ones)
  // TageF3FromF2 (timing): the f2 decision per slot below, registered as the f3 direction (after the f3 table loop)
  val tageF3FromF2 = bpdTageF3FromF2 && (bpdTageAtF2 || l0RegEntryOn)
  val f2_final     = Wire(Vec(bankWidth, Bool()))
  f2_final := DontCare
  if (bpdTageAtF2 || l0RegEntryOn) {
    // EarlyPredict: the f3 provider / alt-on-weak decision, one cycle early on the s2 tag compare. It overrides the
    // f2 direction of branch slots (base: the BIM's f2 direction), so a TAGE-vs-BIM disagreement costs an f2 redirect
    // (1 bubble) instead of an f3 one (2). The f3 prediction, meta, allocation and update below are unchanged.
    // Merge: with TAGE8 (Tage8RasCkpt) the f2 decision uses TAGE8's f3 rule (altpred only for a newly allocated
    // provider while use_alt_on_na says so), so f2 and f3 agree on the same table hits.
    val f2_resps = VecInit(tables.map(_.io.f2_resp))
    for (w <- 0 until bankWidth) {
      var altpred2 = io.resp_in(0).f2(w).taken
      val pred2    = WireInit(io.resp_in(0).f2(w).taken)
      var provided2 = false.B    // TageSC: the f2 provider (longest hitting table) and its counter
      var pctr2     = 0.U(3.W)
      for (i <- 0 until tageNTables) {
        val hit = f2_resps(i)(w).valid
        val ctr = f2_resps(i)(w).bits.ctr
        when (hit) {
          if (tage8) {
            pred2 := Mux((ctr === 3.U || ctr === 4.U) && f2_resps(i)(w).bits.u === 0.U && use_alt_on_na(3),
                         altpred2, ctr(2))
          } else {
            pred2 := Mux(ctr === 3.U || ctr === 4.U, altpred2, ctr(2))
          }
        }
        altpred2 = Mux(hit, ctr(2), altpred2)
        provided2 = provided2 || hit
        pctr2     = Mux(hit, ctr, pctr2)
      }
      // TageSC: the corrector's final bit for the f2 TAGE decision and confidence class (precomputed above)
      val final2_chain = if (tageSC) sc_f2_F(w)(pred2)(scConf(provided2, pctr2)) else pred2
      // TimingTageF2Fast (timing): the same bit with the provider chosen last. For every table i as the candidate
      // provider, its final bit (alt-on-weak from altpred below i, the corrector at i's own confidence class) is formed
      // from table i's counter / u beside the hits; the longest hit selects among them (no provider counter / class /
      // SC-select chain behind the provider priority chain). Same value as final2_chain.
      val final2 = if (enableTimingTageF2Fast) {
        var alt  = io.resp_in(0).f2(w).taken
        val fins = Wire(Vec(tageNTables, Bool()))
        for (i <- 0 until tageNTables) {
          val ctr    = f2_resps(i)(w).bits.ctr
          val weak   = ctr === 3.U || ctr === 4.U
          val useAlt = if (tage8) weak && f2_resps(i)(w).bits.u === 0.U && use_alt_on_na(3) else weak
          // TimingTageSelect: the alternate is the longest lower hit, selected independently of this
          // provider. Its default is the BIM direction; preserve the parent's behavior even with no hit.
          val altPred = if (enableTimingTageSelect && i > 0) {
            val lower = VecInit((0 until i).map(j => f2_resps(j)(w).valid)).asUInt
            val lowerOH = lower & ~(MaskLower(lower) >> 1).pad(i)
            // Way tables already return a zero counter on no hit (ways >= 2). A one-candidate Mux1H is safe
            // there; column tables need explicit masking because their invalid counter may be nonzero.
            if (i == 1 && slotWays == 0) {
              (lowerOH & VecInit((0 until i).map(j => f2_resps(j)(w).bits.ctr(2))).asUInt).orR ||
                (!lower.orR && io.resp_in(0).f2(w).taken)
            } else {
              Mux1H(lowerOH, (0 until i).map(j => f2_resps(j)(w).bits.ctr(2))) ||
                (!lower.orR && io.resp_in(0).f2(w).taken)
            }
          } else alt
          val tp     = Mux(useAlt, altPred, ctr(2))
          fins(i) := (if (tageSC) Mux(tp, sc_f2_F(w)(1)(scConf(true.B, ctr)), sc_f2_F(w)(0)(scConf(true.B, ctr))) else tp)
          alt = Mux(f2_resps(i)(w).valid, ctr(2), alt)
        }
        val base = io.resp_in(0).f2(w).taken
        val fin_none = if (tageSC) sc_f2_F(w)(base)(scConf(false.B, 0.U(3.W))) else base
        if (enableTimingTageSelect) {
          val hits = VecInit((0 until tageNTables).map(i => f2_resps(i)(w).valid)).asUInt
          // Restore the shifted mask's width before complementing, so the highest table stays selectable.
          val providerOH = hits & ~(MaskLower(hits) >> 1).pad(tageNTables)
          if (tageNTables == 1) {
            (providerOH & fins.asUInt).orR || (!hits.orR && fin_none)
          } else {
            Mux1H(providerOH, fins) || (!hits.orR && fin_none)
          }
        } else {
          PriorityMux((tageNTables-1 to 0 by -1).map(i => f2_resps(i)(w).valid) :+ true.B,
                      (tageNTables-1 to 0 by -1).map(i => fins(i)) :+ fin_none)
        }
      } else final2_chain
      f2_final(w) := final2
      if (l0FetchOn) {
        // L0FetchCache: every slot, as at f3 (an L0-path packet's F3 predecode reads the f2 direction of every branch,
        // BTB hit or not; the F2 block reads taken only together with is_br, so its redirects are unchanged)
        io.resp.f2(w).taken := final2
      } else {
        when (io.resp_in(0).f2(w).is_br) {
          io.resp.f2(w).taken := final2
        }
      }
    }
  }

  val s1_update_meta = s1_update.bits.meta.asTypeOf(new TageMeta)
  val s1_update_mispredict_mask = UIntToOH(s1_update.bits.cfi_idx.bits) &
    Fill(bankWidth, s1_update.bits.cfi_mispredicted)
  // TageSC: TAGE trains on its own outcome. A slot is a TAGE miss when TAGE's prediction (tp = alt_pred ^ alt_differs)
  // differs from the resolved direction; that drives the provider's u bits and the allocation, so a corrector override
  // does not train TAGE (a TAGE miss the corrector fixed still allocates; a corrector miss on a TAGE hit does not).
  // Without the SC a TAGE miss is exactly the mispredicted CFI slot, as before.
  val s1_outcome    = VecInit((0 until bankWidth).map(w => s1_update.bits.cfi_idx.valid &&
                        s1_update.bits.cfi_idx.bits === w.U && s1_update.bits.cfi_taken))
  val s1_tage_wrong = if (tageSC) VecInit((0 until bankWidth).map(w => s1_update.bits.br_mask(w) &&
                        ((s1_update_meta.alt_pred.get(w) ^ s1_update_meta.alt_differs(w)) =/= s1_outcome(w))))
                      else VecInit(s1_update_mispredict_mask.asBools)
  val s1_alloc_valid = if (tageSC) s1_tage_wrong.asUInt.orR
                       else s1_update.bits.cfi_mispredicted && s1_update.bits.cfi_idx.valid
  val s1_alloc_idx   = if (tageSC) PriorityEncoder(s1_tage_wrong.asUInt) else s1_update.bits.cfi_idx.bits
  val s1_alloc_taken = if (tageSC) s1_outcome(s1_alloc_idx) else s1_update.bits.cfi_taken

  val s1_update_mask  = WireInit((0.U).asTypeOf(Vec(tageNTables, Vec(bankWidth, Bool()))))
  val s1_update_u_mask  = WireInit((0.U).asTypeOf(Vec(tageNTables, Vec(bankWidth, UInt(1.W)))))

  val s1_update_taken   = Wire(Vec(tageNTables, Vec(bankWidth, Bool())))
  val s1_update_old_ctr = Wire(Vec(tageNTables, Vec(bankWidth, UInt(3.W))))
  val s1_update_alloc   = Wire(Vec(tageNTables, Vec(bankWidth, Bool())))
  val s1_update_u       = Wire(Vec(tageNTables, Vec(bankWidth, UInt(2.W))))

  s1_update_taken   := DontCare
  s1_update_old_ctr := DontCare
  s1_update_alloc   := DontCare
  s1_update_u       := DontCare
  // SlotWay8-TAGE: the way each table / slot update writes (from the meta), and the f3 LFSR way whose u bits a
  // no-allocation update clears
  val s1_update_way = WireInit((0.U).asTypeOf(Vec(tageNTables, Vec(bankWidth, UInt(tageWayBits.W)))))
  val way_lfsr      = if (slotWays > 0) random.LFSR(16)(tageWayBits-1, 0) else 0.U(tageWayBits.W)

  for (w <- 0 until bankWidth) {
    var altpred = io.resp_in(0).f3(w).taken
    val final_altpred = WireInit(io.resp_in(0).f3(w).taken)
    var provided = false.B
    var provider = 0.U
    var provider_ctr = 0.U(3.W) // Tage8RasCkpt: running provider counter, and the alt (previous provider) at each hit
    var alt_valid    = false.B
    var alt          = 0.U
    var alt_ctr      = 0.U(3.W)
    var provider_way = 0.U(tageWayBits.W) // SlotWay8-TAGE: the running provider's way, and the alt's
    var alt_way      = 0.U(tageWayBits.W)
    // TageSC: TAGE's own decision; it (not the corrected bit) is what alt_differs / alt_pred record, so TAGE's u bits,
    // alt entries and use_alt_on_na train on TAGE's prediction. The bank's f3 output is set after the table loop.
    val tage_pred = WireInit(io.resp_in(0).f3(w).taken)

    for (i <- 0 until tageNTables) {
      val hit = f3_resps(i)(w).valid
      val ctr = f3_resps(i)(w).bits.ctr
      val u   = f3_resps(i)(w).bits.u
      when (hit) {
        if (tage8) {
          // Tage8RasCkpt: use altpred only for a newly allocated provider, and only while use_alt_on_na says so
          tage_pred := Mux((ctr === 3.U || ctr === 4.U) && u === 0.U && use_alt_on_na(3), altpred, ctr(2))
        } else {
          tage_pred := Mux(ctr === 3.U || ctr === 4.U, altpred, ctr(2))
        }
        final_altpred       := altpred
      }

      alt_valid    = Mux(hit, provided, alt_valid)
      alt          = Mux(hit, provider, alt)
      alt_ctr      = Mux(hit, provider_ctr, alt_ctr)
      provided     = provided || hit
      provider     = Mux(hit, i.U, provider)
      provider_ctr = Mux(hit, ctr, provider_ctr)
      altpred      = Mux(hit, f3_resps(i)(w).bits.ctr(2), altpred)
      if (slotWays > 0) {
        alt_way      = Mux(hit, provider_way, alt_way)
        provider_way = Mux(hit, tables(i).io.f3_way.get(w), provider_way)
      }
    }
    f3_meta.provider(w).valid := provided
    f3_meta.provider(w).bits  := provider
    f3_meta.alt_differs(w)    := final_altpred =/= tage_pred
    f3_meta.provider_u(w)     := f3_resps(provider)(w).bits.u
    f3_meta.provider_ctr(w)   := f3_resps(provider)(w).bits.ctr
    if (tage8) {
      f3_meta.alt.get(w).valid := alt_valid
      f3_meta.alt.get(w).bits  := alt
      f3_meta.alt_ctr.get(w)   := alt_ctr
      f3_meta.alt_pred.get(w)  := final_altpred
    }
    if (tageSC) {
      // TageSC: the registered f2 candidates, selected by the f3 TAGE decision and confidence class (equal to the f2
      // selection unless use_alt_on_na changed in between)
      val cc3 = scConf(provided, provider_ctr)
      io.resp.f3(w).taken    := sc_f3_F(w)(tage_pred)(cc3)
      f3_meta.sc_pred.get(w) := sc_f3_pred(w)(tage_pred)(cc3)
      f3_meta.sc_low.get(w)  := sc_f3_low(w)(tage_pred)(cc3)
    } else {
      io.resp.f3(w).taken := tage_pred
    }
    // TageF3FromF2 (timing): the f3 direction is the f2 decision registered (the same rule on the same table hits, from
    // flops: the f3 recomputation above stays for the meta only). They differ only if use_alt_on_na changed in between.
    if (tageF3FromF2) { io.resp.f3(w).taken := RegNext(f2_final(w)) }

    // Create a mask of tables which did not hit our query, and also contain useless entries
    // and also uses a longer history than the provider
    // (SlotWay8-TAGE: a table is allocatable for the slot when it did not hit and its row has a replaceable way)
    val allocatable_slots = (
      (if (slotWays > 0) VecInit((0 until tageNTables).map(i => !f3_resps(i)(w).valid && tables(i).io.f3_free_valid.get)).asUInt
       else VecInit(f3_resps.map(r => !r(w).valid && r(w).bits.u === 0.U)).asUInt) &
      ~(MaskLower(UIntToOH(provider)) & Fill(tageNTables, provided))
    )
    val alloc_lfsr = random.LFSR(tageNTables max 2)

    if (tage8) {
      // Tage8RasCkpt: up to two allocations among the allocatable tables longer than the provider: the shortest two,
      // or (LFSR bit set and a second candidate exists) the second and third
      val c0 = PriorityEncoderOH(allocatable_slots)
      val c1 = PriorityEncoderOH(allocatable_slots & ~c0)
      val c2 = PriorityEncoderOH(allocatable_slots & ~c0 & ~c1)
      val skip = alloc_lfsr(0) && c1.orR
      val a1 = Mux(skip, c1, c0)
      val a2 = Mux(skip, c2, c1)
      f3_meta.allocate(w).valid       := a1.orR
      f3_meta.allocate(w).bits        := OHToUInt(a1)
      f3_meta.allocate2.get(w).valid  := a2.orR
      f3_meta.allocate2.get(w).bits   := OHToUInt(a2)
      if (slotWays > 0) {
        // SlotWay8-TAGE: the chosen tables' replaceable ways (no allocatable table: the LFSR way), and the provider's
        // and alt's ways
        val free_ways = VecInit(tables.map(_.io.f3_free_way.get))
        f3_meta.alloc_way.get(w)    := Mux(a1.orR, Mux1H(a1, free_ways), way_lfsr)
        f3_meta.alloc2_way.get(w)   := Mux1H(a2, free_ways)
        f3_meta.provider_way.get(w) := provider_way
        f3_meta.alt_way.get(w)      := alt_way
      }
    } else {
      val first_entry = PriorityEncoder(allocatable_slots)
      val masked_entry = PriorityEncoder(allocatable_slots & alloc_lfsr)
      val alloc_entry = Mux(allocatable_slots(masked_entry),
        masked_entry,
        first_entry)

      f3_meta.allocate(w).valid := allocatable_slots =/= 0.U
      f3_meta.allocate(w).bits  := alloc_entry
    }

    val update_was_taken = (s1_update.bits.cfi_idx.valid &&
                            (s1_update.bits.cfi_idx.bits === w.U) &&
                            s1_update.bits.cfi_taken)
    when (s1_update.bits.br_mask(w) && s1_update.valid && s1_update.bits.is_commit_update) {
      when (s1_update_meta.provider(w).valid) {
        val provider = s1_update_meta.provider(w).bits

        s1_update_mask(provider)(w) := true.B
        s1_update_u_mask(provider)(w) := true.B

        val new_u = inc_u(s1_update_meta.provider_u(w),
                          s1_update_meta.alt_differs(w),
                          s1_tage_wrong(w)) // TageSC: TAGE's own miss (the mispredicted CFI slot without the SC)
        s1_update_u      (provider)(w) := new_u
        s1_update_taken  (provider)(w) := update_was_taken
        s1_update_old_ctr(provider)(w) := s1_update_meta.provider_ctr(w)
        s1_update_alloc  (provider)(w) := false.B
        if (slotWays > 0) { s1_update_way(provider)(w) := s1_update_meta.provider_way.get(w) } // SlotWay8-TAGE

        if (tage8) {
          // Tage8RasCkpt: a newly allocated provider (weak, u == 0) also trains its alt entry's counter (alt <
          // provider, so it is another table; its u bits are left untouched)
          val alt = s1_update_meta.alt.get(w)
          val newly_alloc = s1_update_meta.provider_u(w) === 0.U &&
                            (s1_update_meta.provider_ctr(w) === 3.U || s1_update_meta.provider_ctr(w) === 4.U)
          when (newly_alloc && alt.valid) {
            s1_update_mask   (alt.bits)(w) := true.B
            s1_update_taken  (alt.bits)(w) := update_was_taken
            s1_update_old_ctr(alt.bits)(w) := s1_update_meta.alt_ctr.get(w)
            s1_update_alloc  (alt.bits)(w) := false.B
            if (slotWays > 0) { s1_update_way(alt.bits)(w) := s1_update_meta.alt_way.get(w) } // SlotWay8-TAGE
          }
        }
      }
    }
  }

  if (tage8) {
    // Tage8RasCkpt: train use_alt_on_na at commit on the first branch slot whose newly allocated provider disagreed
    // with altpred: +1 if altpred was right, -1 otherwise (saturating 0..15)
    val na_cands = VecInit((0 until bankWidth).map { w =>
      s1_update.bits.br_mask(w) && s1_update_meta.provider(w).valid && s1_update_meta.provider_u(w) === 0.U &&
      (s1_update_meta.provider_ctr(w) === 3.U || s1_update_meta.provider_ctr(w) === 4.U) &&
      (s1_update_meta.provider_ctr(w)(2) =/= s1_update_meta.alt_pred.get(w))
    })
    val na_idx       = PriorityEncoder(na_cands)
    val na_taken     = s1_update.bits.cfi_idx.valid && s1_update.bits.cfi_idx.bits === na_idx && s1_update.bits.cfi_taken
    val na_alt_right = s1_update_meta.alt_pred.get(na_idx) === na_taken
    when (s1_update.valid && s1_update.bits.is_commit_update && na_cands.asUInt.orR) {
      use_alt_on_na := Mux(na_alt_right, Mux(use_alt_on_na === 15.U, 15.U, use_alt_on_na + 1.U),
                                         Mux(use_alt_on_na === 0.U,  0.U,  use_alt_on_na - 1.U))
    }
  }
  // TageSC: allocate at the first TAGE-miss slot, with its outcome (without the SC: the mispredicted CFI, cfi_taken)
  when (s1_update.valid && s1_update.bits.is_commit_update && s1_alloc_valid) {
    val idx = s1_alloc_idx
    val allocate = s1_update_meta.allocate(idx)
    when (allocate.valid) {
      s1_update_mask (allocate.bits)(idx) := true.B
      s1_update_taken(allocate.bits)(idx) := s1_alloc_taken
      s1_update_alloc(allocate.bits)(idx) := true.B

      s1_update_u_mask(allocate.bits)(idx) := true.B
      s1_update_u     (allocate.bits)(idx) := 0.U
      if (slotWays > 0) { s1_update_way(allocate.bits)(idx) := s1_update_meta.alloc_way.get(idx) } // SlotWay8-TAGE

      if (tage8) {
        // Tage8RasCkpt: the second allocation (a longer table than the first; ctr = taken ? 4 : 3, u = 0)
        val allocate2 = s1_update_meta.allocate2.get(idx)
        when (allocate2.valid) {
          s1_update_mask  (allocate2.bits)(idx) := true.B
          s1_update_taken (allocate2.bits)(idx) := s1_alloc_taken
          s1_update_alloc (allocate2.bits)(idx) := true.B
          s1_update_u_mask(allocate2.bits)(idx) := true.B
          s1_update_u     (allocate2.bits)(idx) := 0.U
          if (slotWays > 0) { s1_update_way(allocate2.bits)(idx) := s1_update_meta.alloc2_way.get(idx) } // SlotWay8-TAGE
        }
      }
    } .otherwise {
      val provider = s1_update_meta.provider(idx)
      val decr_mask = Mux(provider.valid, ~MaskLower(UIntToOH(provider.bits)), 0.U)

      for (i <- 0 until tageNTables) {
        when (decr_mask(i)) {
          s1_update_u_mask(i)(idx) := true.B
          s1_update_u     (i)(idx) := 0.U
          // SlotWay8-TAGE: in each longer table, the LFSR way chosen at f3 (alloc_way when nothing was allocatable)
          if (slotWays > 0) { s1_update_way(i)(idx) := s1_update_meta.alloc_way.get(idx) }
        }
      }
    }

  }


  for (i <- 0 until tageNTables) {
    for (w <- 0 until bankWidth) {
      tables(i).io.update_mask(w)    := RegNext(s1_update_mask(i)(w))
      tables(i).io.update_taken(w)   := RegNext(s1_update_taken(i)(w))
      tables(i).io.update_alloc(w)   := RegNext(s1_update_alloc(i)(w))
      tables(i).io.update_old_ctr(w) := RegNext(s1_update_old_ctr(i)(w))

      tables(i).io.update_u_mask(w) := RegNext(s1_update_u_mask(i)(w))
      tables(i).io.update_u(w)      := RegNext(s1_update_u(i)(w))
      if (slotWays > 0) { tables(i).io.update_way.get(w) := RegNext(s1_update_way(i)(w)) } // SlotWay8-TAGE
    }
    tables(i).io.update_pc    := RegNext(s1_update.bits.pc)
    tables(i).io.update_hist  := RegNext(s1_update.bits.ghist)
    if (enableTimingTageUpdateHash) {
      val (updateIdx, updateTag) = tables(i).compute_tag_and_hash(fetchIdx(s1_update.bits.pc), s1_update.bits.ghist)
      tables(i).io.update_hash_idx.get := RegNext(updateIdx)
      tables(i).io.update_hash_tag.get := RegNext(updateTag)
      if (enableTimingTageBypCmp) { // TimingTageBypCmp: the S1 hash too (the way table registers its bypass compares)
        tables(i).io.update_hash_idx_s1.get := updateIdx
        tables(i).io.update_hash_tag_s1.get := updateTag
      }
    }
  }


  if (tageSC) {
    // TageSC training (commit updates only). s0 (io.update): the training copies are read with the update's rows (its pc,
    // the bank's global history, its FTQ-saved block-local history). s1: the rows (through a 2-entry row bypass of the
    // last writes, per table) give the counters; every branch slot whose SC prediction was wrong, or right with
    // |S| < theta, moves its 7 counters by +-1 toward its outcome (saturating -32..31; slots sharing an entry use the
    // lower slot's outcome), and thr moves +1 per wrong slot and -1 per right low-confidence slot. Both copies are written
    // in s1 (one write port each; the reset sweep has priority). tp and cc are rebuilt from the TAGE8 meta
    // (tp = alt_pred ^ alt_differs; cc from the provider's counter).
    val sc_t0_valid = io.update.valid && io.update.bits.is_commit_update && !sc_doing_reset
    val sc_t0_rows  = scRowsOf(io.update.bits.pc, io.update.bits.ghist, io.update.bits.lhist)
    val sc_t1_raw   = (sc_train_mems zip sc_t0_rows).map { case (m, r) => m.read(r, sc_t0_valid) }
    val sc_t1_rows  = sc_t0_rows.map(r => RegNext(r))
    val sc_t1_valid = RegNext(sc_t0_valid, false.B) && !sc_doing_reset

    val sc_byp_valid = RegInit(VecInit(Seq.fill(2)(false.B)))
    val sc_byp_rows  = Reg(Vec(2, Vec(6, UInt(scIdxBits.W))))
    val sc_byp_data  = scNs.map(n => Reg(Vec(2, Vec(n, UInt(6.W)))))
    val sc_t1_rd = (0 until 6).map { t =>
      val d = WireInit(sc_t1_raw(t))
      for (i <- (0 until 2).reverse) { // entry 0 is the newest write; applied last, it wins
        when (sc_byp_valid(i) && sc_byp_rows(i)(t) === sc_t1_rows(t)) { d := sc_byp_data(t)(i) }
      }
      d
    }

    def scSat(c: UInt, up: Bool): UInt = {
      val v = c.asSInt
      Mux(up, Mux(v === 31.S(6.W), c, (v + 1.S(6.W)).asUInt), Mux(v === (-32).S(6.W), c, (v - 1.S(6.W)).asUInt))
    }
    val m       = s1_update_meta
    val t_taken = (0 until bankWidth).map(w => s1_update.bits.cfi_idx.valid && s1_update.bits.cfi_idx.bits === w.U &&
                                               s1_update.bits.cfi_taken)
    val t_tp    = (0 until bankWidth).map(w => m.alt_pred.get(w) ^ m.alt_differs(w))
    val t_cc    = (0 until bankWidth).map(w => scConf(m.provider(w).valid, m.provider_ctr(w)))
    val t_hc    = t_cc.map(cc => cc === 2.U || cc === 3.U)
    val t_wrong = (0 until bankWidth).map(w => m.sc_pred.get(w) =/= t_taken(w))
    val t_do    = (0 until bankWidth).map(w => sc_t1_valid && s1_update.bits.br_mask(w) &&
                                               (t_wrong(w) || m.sc_low.get(w)))
    val sc_t1_write = t_do.reduce(_||_)

    // per table: the new row (trained entries moved, the rest as read) and the write mask
    val sc_new_rows = (0 until 6).map { t =>
      val mask = Wire(Vec(scNs(t), Bool()))
      val row  = Wire(Vec(scNs(t), UInt(6.W)))
      for (e <- 0 until scNs(t)) {
        val (k, tp, hc) = if (t == 1) (e / 4, (e / 2) % 2, Some(e % 2)) else (e / 2, e % 2, None)
        val ws   = (0 until bankWidth).filter(w => scCol(w) == k)
        val hits = ws.map(w => t_do(w) && t_tp(w) === (tp == 1).B &&
                               hc.map(h => t_hc(w) === (h == 1).B).getOrElse(true.B))
        mask(e) := hits.reduce(_||_)
        row(e)  := Mux(mask(e), scSat(sc_t1_rd(t)(e), PriorityMux(hits, ws.map(t_taken(_)))), sc_t1_rd(t)(e))
      }
      (row, mask)
    }
    for (t <- 0 until 6) {
      val (row, mask) = sc_new_rows(t)
      when (sc_doing_reset || sc_t1_write) {
        val idx  = Mux(sc_doing_reset, sc_reset_idx, sc_t1_rows(t))
        val data = Mux(sc_doing_reset, VecInit(Seq.fill(scNs(t))(0.U(6.W))), row)
        val msk  = Mux(sc_doing_reset, ~(0.U(scNs(t).W)), mask.asUInt).asBools
        sc_pred_mems(t).write(idx, data, msk)
        sc_train_mems(t).write(idx, data, msk)
      }
    }
    when (sc_doing_reset) {
      sc_byp_valid.foreach(_ := false.B)
    } .elsewhen (sc_t1_write) {
      sc_byp_valid(1) := sc_byp_valid(0)
      sc_byp_rows(1)  := sc_byp_rows(0)
      sc_byp_valid(0) := true.B
      sc_byp_rows(0)  := VecInit(sc_t1_rows)
      for (t <- 0 until 6) {
        sc_byp_data(t)(1) := sc_byp_data(t)(0)
        sc_byp_data(t)(0) := sc_new_rows(t)._1
      }
    }

    // B2: each (cc, tp) entry takes the lowest trained slot that maps to it
    for (cc <- 0 until 5; tp <- 0 until 2) {
      val hits = (0 until bankWidth).map(w => t_do(w) && t_cc(w) === cc.U && t_tp(w) === (tp == 1).B)
      when (hits.reduce(_||_)) {
        sc_b2(cc*2 + tp) := scSat(sc_b2(cc*2 + tp), PriorityMux(hits, t_taken))
      }
    }
    // thr: +1 per wrong slot, -1 per right low-confidence slot (saturating 0..4095)
    val thr_up  = PopCount((0 until bankWidth).map(w => t_do(w) && t_wrong(w)))
    val thr_dn  = PopCount((0 until bankWidth).map(w => t_do(w) && !t_wrong(w)))
    val thr_p   = sc_thr +& thr_up
    val thr_new = Mux(thr_p < thr_dn, 0.U, Mux(thr_p - thr_dn > 4095.U, 4095.U, thr_p - thr_dn))
    when (sc_t1_write) {
      sc_thr := thr_new(11, 0)
    }
  }

  //io.f3_meta := Cat(f3_meta.asUInt, micro.io.f3_meta(micro.metaSz-1,0), base.io.f3_meta(base.metaSz-1, 0))
  io.f3_meta := f3_meta.asUInt
}
