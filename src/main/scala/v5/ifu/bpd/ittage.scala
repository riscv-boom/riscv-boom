package boom.v5.ifu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters

import boom.v5.common._

case class BoomIndirectTageParams(
  // Rows, history length, tag bits. One target record per row, shared by all slots.
  tableInfo: Seq[(Int, Int, Int)] = Seq((256, 8, 10), (128, 16, 12), (128, 32, 14)),
  nWrBypassEntries: Int = 2
)

class IndirectTageEntry(tagSz: Int, slotBits: Int, targetBits: Int) extends Bundle {
  val valid = Bool()
  val tag = UInt(tagSz.W)
  val slot = UInt(slotBits.W)
  val target = UInt(targetBits.W)
  val confidence = UInt(2.W)
  val useful = Bool()
}

/** Mirrored 1R1W arrays allow a prediction read and a commit read every cycle. */
class IndirectTageTable(val rows: Int, val histLength: Int, val tagSz: Int,
  nWrBypassEntries: Int)(implicit p: Parameters) extends BoomModule
  with HasBoomFrontendParameters
{
  require(rows > 1 && isPow2(rows))
  require(histLength > 0 && histLength <= globalHistoryLength)
  require(tagSz > 0)
  require(nWrBypassEntries >= 2)
  val indexBits = log2Ceil(rows)
  val slotBits = log2Ceil(bankWidth) max 1
  def entryType = new IndirectTageEntry(tagSz, slotBits, vaddrBitsExtended)
  val entryBits = 1 + tagSz + slotBits + vaddrBitsExtended + 2 + 1

  val io = IO(new Bundle {
    val resetting = Input(Bool())
    val reset_idx = Input(UInt(indexBits.W))
    val f1_valid = Input(Bool())
    val f1_pc = Input(UInt(vaddrBitsExtended.W))
    val f1_ghist = Input(UInt(globalHistoryLength.W))
    val f3_resp = Output(Valid(entryType))

    val train_valid = Input(Bool())
    val train_pc = Input(UInt(vaddrBitsExtended.W))
    val train_ghist = Input(UInt(globalHistoryLength.W))
    // These outputs describe the synchronous training read from the prior cycle.
    val train_entry = Output(entryType)
    val train_tag = Output(UInt(tagSz.W))
    val train_write = Input(Bool())
    val train_wdata = Input(entryType)
  })

  def fold(hist: UInt, width: Int): UInt = {
    (0 until histLength by width).map { lo =>
      hist(math.min(lo + width, histLength) - 1, lo).pad(width)
    }.reduce(_ ^ _)
  }

  def hash(pc: UInt, hist: UInt): (UInt, UInt) = {
    val pcIdx = fetchIdx(pc)
    val row = (pcIdx ^ fold(hist, indexBits))(indexBits - 1, 0)
    val tag = ((pcIdx >> indexBits) ^ fold(hist, tagSz))(tagSz - 1, 0)
    (row, tag)
  }

  val prediction = SyncReadMem(rows, UInt(entryBits.W))
  val training = SyncReadMem(rows, UInt(entryBits.W))
  val mems = Seq(
    (s"ittage_l${histLength}_prediction", rows, entryBits),
    (s"ittage_l${histLength}_training", rows, entryBits))

  // Index zero is the newest complete write. Row-only matching also forwards
  // replacements with a different tag/slot, preventing use of stale SRAM data.
  val bypass_valid = RegInit(VecInit(Seq.fill(nWrBypassEntries)(false.B)))
  val bypass_rows = Reg(Vec(nWrBypassEntries, UInt(indexBits.W)))
  val bypass_data = Reg(Vec(nWrBypassEntries, entryType))

  def forward(raw: IndirectTageEntry, row: UInt): IndirectTageEntry = {
    val result = WireInit(raw)
    for (i <- (0 until nWrBypassEntries).reverse) {
      when (bypass_valid(i) && bypass_rows(i) === row) {
        result := bypass_data(i)
      }
    }
    result
  }

  val (f1_row, f1_tag) = hash(io.f1_pc, io.f1_ghist)
  val f2_raw = prediction.read(f1_row, io.f1_valid && !io.resetting).asTypeOf(entryType)
  val f2_row = RegNext(f1_row)
  val f2_tag = RegNext(f1_tag)
  val f2_valid = RegNext(io.f1_valid && !io.resetting, false.B)
  val f2_entry = forward(f2_raw, f2_row)
  val f3_entry = RegNext(f2_entry)
  val f3_tag = RegNext(f2_tag)
  val f3_valid = RegNext(f2_valid, false.B)
  io.f3_resp.valid := f3_valid && f3_entry.valid && f3_entry.tag === f3_tag && !io.resetting
  io.f3_resp.bits := f3_entry

  val (train_row, train_tag) = hash(io.train_pc, io.train_ghist)
  val train_raw = training.read(train_row, io.train_valid && !io.resetting).asTypeOf(entryType)
  val train_write_row = RegNext(train_row)
  io.train_tag := RegNext(train_tag)
  io.train_entry := forward(train_raw, train_write_row)

  // There is one write port on each copy. The same write updates both copies.
  when (io.resetting || io.train_write) {
    val row = Mux(io.resetting, io.reset_idx, train_write_row)
    val data = Mux(io.resetting, 0.U(entryBits.W), io.train_wdata.asUInt)
    prediction.write(row, data)
    training.write(row, data)
  }

  when (io.resetting) {
    bypass_valid.foreach(_ := false.B)
  } .elsewhen (io.train_write) {
    for (i <- 1 until nWrBypassEntries) {
      bypass_valid(i) := bypass_valid(i - 1)
      bypass_rows(i) := bypass_rows(i - 1)
      bypass_data(i) := bypass_data(i - 1)
    }
    bypass_valid(0) := true.B
    bypass_rows(0) := train_write_row
    bypass_data(0) := io.train_wdata
  }
}

/** Commit-trained indirect targets; direction and early-stage predictions pass through. */
class IndirectTageBranchPredictorBank(params: BoomIndirectTageParams = BoomIndirectTageParams())
  (implicit p: Parameters) extends BranchPredictorBank()(p)
{
  override val metaSz = 0
  require(params.tableInfo.nonEmpty)
  require(params.tableInfo.map(_._2).sliding(2).forall(x => x.size < 2 || x.head < x.last))

  val maxRows = params.tableInfo.map(_._1).max
  val doing_reset = RegInit(true.B)
  val reset_idx = RegInit(0.U(log2Ceil(maxRows).W))
  when (doing_reset) {
    reset_idx := reset_idx + 1.U
    when (reset_idx === (maxRows - 1).U) { doing_reset := false.B }
  }

  val train_accept = io.update.valid && io.update.bits.is_commit_update &&
    io.update.bits.cfi_idx.valid && io.update.bits.cfi_taken &&
    io.update.bits.cfi_is_jalr && !io.update.bits.cfi_is_ret && !doing_reset
  val train_valid = RegNext(train_accept, false.B) && !doing_reset
  val train_slot = RegNext(io.update.bits.cfi_idx.bits)
  val train_target = RegNext(Cat(io.update.bits.target(vaddrBitsExtended - 1, 1), 0.U(1.W)))
  val train_mispredicted = RegNext(io.update.bits.cfi_mispredicted)
  val f1_valid = RegNext(io.f0_valid, false.B)

  val tables = params.tableInfo.map { case (rows, history, tag) =>
    val table = Module(new IndirectTageTable(rows, history, tag, params.nWrBypassEntries))
    table.io.resetting := doing_reset
    table.io.reset_idx := reset_idx(log2Ceil(rows) - 1, 0)
    table.io.f1_valid := f1_valid
    table.io.f1_pc := s1_pc
    table.io.f1_ghist := io.f1_ghist
    table.io.train_valid := train_accept
    table.io.train_pc := io.update.bits.pc
    table.io.train_ghist := io.update.bits.ghist
    table
  }
  val mems = tables.flatMap(_.mems)

  // Increasing history order gives the longest confident hit final priority.
  for (table <- tables; w <- 0 until bankWidth) {
    val response = table.io.f3_resp
    when (response.valid && response.bits.confidence =/= 0.U &&
      response.bits.slot === w.U && s3_mask(w) && !doing_reset) {
      io.resp.f3(w).predicted_pc.valid := true.B
      io.resp.f3(w).predicted_pc.bits := response.bits.target
    }
  }

  val matches = VecInit(tables.map(t => t.io.train_entry.valid &&
    t.io.train_entry.tag === t.io.train_tag && t.io.train_entry.slot === train_slot))
  val provided = matches.asUInt.orR
  var provider_idx = 0.U((log2Ceil(tables.size) max 1).W)
  for (i <- tables.indices) {
    provider_idx = Mux(matches(i), i.U, provider_idx)
  }
  val provider = provider_idx
  val target_matches = VecInit(tables.map(_.io.train_entry.target === train_target))
  val confidences = VecInit(tables.map(_.io.train_entry.confidence))
  val correct_target = target_matches(provider)
  val provider_confidence = confidences(provider)
  val allocate = (!provided && train_mispredicted) ||
    (provided && !correct_target && provider_confidence =/= 0.U)
  val eligible = tables.indices.map(i => allocate && (!provided || i.U > provider))
  val candidates = VecInit(tables.indices.map(i => eligible(i) &&
    (!tables(i).io.train_entry.valid || !tables(i).io.train_entry.useful)))
  val can_allocate = candidates.asUInt.orR
  val allocate_oh = PriorityEncoderOH(candidates.asUInt)

  for ((table, i) <- tables.zipWithIndex) {
    val entry = table.io.train_entry
    val data = WireInit(entry)
    val write = WireInit(false.B)
    when (train_valid) {
      // A zero-confidence tag/slot hit still owns and trains this entry.
      when (provided && provider === i.U) {
        write := true.B
        when (correct_target) {
          data.confidence := Mux(entry.confidence === 3.U, 3.U, entry.confidence + 1.U)
          data.useful := true.B
        } .elsewhen (entry.confidence =/= 0.U) {
          data.confidence := entry.confidence - 1.U
          data.useful := false.B
        } .otherwise {
          data.target := train_target
          data.confidence := 1.U
          data.useful := false.B
        }
      }
      // Allocation is strictly beyond the provider, so these writes cannot
      // collide with its confidence/target update in the same logical table.
      when (can_allocate && allocate_oh(i)) {
        write := true.B
        data.valid := true.B
        data.tag := table.io.train_tag
        data.slot := train_slot
        data.target := train_target
        data.confidence := 1.U
        data.useful := false.B
      } .elsewhen (allocate && !can_allocate && eligible(i)) {
        write := true.B
        data.useful := false.B
      }
    }
    table.io.train_write := write
    table.io.train_wdata := data
  }
}
