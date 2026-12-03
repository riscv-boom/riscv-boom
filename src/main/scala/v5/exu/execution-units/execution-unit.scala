//******************************************************************************
// Copyright (c) 2013 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
// Execution Units
//------------------------------------------------------------------------------
//------------------------------------------------------------------------------
//
// The issue window schedules micro-ops onto a specific execution pipeline
// A given execution pipeline may contain multiple functional units; one or more
// read ports, and one or more writeports.

package boom.v5.exu

import scala.collection.mutable.{ArrayBuffer}

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.rocket.{BP}
import freechips.rocketchip.tile

import FUConstants._
import boom.v5.common._
import boom.v5.ifu.{GetPCFromFtqIO}
import boom.v5.util.{ImmGen, IsKilledByBranch, GetNewUopAndBrMask, BranchKillableQueue, BoomCoreStringPrefix}

/**
 * Response from Execution Unit. Bundles a MicroOp with data
 *
 * @param dataWidth width of the data coming from the execution unit
 */
class ExeUnitResp(val dataWidth: Int)(implicit p: Parameters) extends BoomBundle
  with HasBoomUOP
{
  val data = Bits(dataWidth.W)
  val predicated = Bool() // Was this predicated off?
  val fflags = new ValidIO(new FFlagsResp) // write fflags to ROB // TODO: Do this better
}

/**
 * Floating Point flag response
 */
class FFlagsResp(implicit p: Parameters) extends BoomBundle
{
  val uop = new MicroOp()
  val flags = Bits(tile.FPConstants.FLAGS_SZ.W)
}


/**
 * Abstract Top level Execution Unit that wraps lower level functional units to make a
 * multi function execution unit.
 *
 * @param readsIrf does this exe unit need a integer regfile port
 * @param writesIrf does this exe unit need a integer regfile port
 * @param readsFrf does this exe unit need a integer regfile port
 * @param writesFrf does this exe unit need a integer regfile port
 * @param writesLlIrf does this exe unit need a integer regfile port
 * @param writesLlFrf does this exe unit need a integer regfile port
 * @param numBypassStages number of bypass ports for the exe unit
 * @param dataWidth width of the data coming out of the exe unit
 * @param bypassable is the exe unit able to be bypassed
 * @param hasMem does the exe unit have a MemAddrCalcUnit
 * @param hasCSR does the exe unit write to the CSRFile
 * @param hasBrUnit does the exe unit have a branch unit
 * @param hasAlu does the exe unit have a alu
 * @param hasFpu does the exe unit have a fpu
 * @param hasMul does the exe unit have a multiplier
 * @param hasDiv does the exe unit have a divider
 * @param hasFdiv does the exe unit have a FP divider
 * @param hasIfpu does the exe unit have a int to FP unit
 * @param hasFpiu does the exe unit have a FP to int unit
 * @param hasStd is the exe unit a store-data unit (StoreDataPort-Split)
 * @param numIrfReadPorts integer regfile read ports of a readsIrf exe unit (StoreDataPort-Split; was always 2)
 */
abstract class ExecutionUnit(
  val readsIrf         : Boolean       = false,
  val writesIrf        : Boolean       = false,
  val readsFrf         : Boolean       = false,
  val writesFrf        : Boolean       = false,
  val writesLlIrf      : Boolean       = false,
  val writesLlFrf      : Boolean       = false,
  val numBypassStages  : Int,
  val dataWidth        : Int,
  val bypassable       : Boolean       = false, // TODO make override def for code clarity
  val alwaysBypassable : Boolean       = false,
  val hasMem           : Boolean       = false,
  val hasCSR           : Boolean       = false,
  val hasJmpUnit       : Boolean       = false,
  val hasAlu           : Boolean       = false,
  val hasFpu           : Boolean       = false,
  val hasMul           : Boolean       = false,
  val hasDiv           : Boolean       = false,
  val hasFdiv          : Boolean       = false,
  val hasIfpu          : Boolean       = false,
  val hasFpiu          : Boolean       = false,
  val hasRocc          : Boolean       = false,
  // StoreDataPort-Split: store-data unit (integer store data -> STQ), and the IRF read ports a readsIrf unit uses
  val hasStd           : Boolean       = false,
  val numIrfReadPorts  : Int           = 2,
  // SfbPort3: this ALU unit runs the SFB predicate setters (FU_SFB) and is the predicate wakeup / bypass / write source
  val hasSfb           : Boolean       = false
  )(implicit p: Parameters) extends BoomModule
{

  val io = IO(new Bundle {
    val fu_types = Output(Bits(FUC_SZ.W))

    val req      = Flipped(new DecoupledIO(new FuncUnitReq(dataWidth)))

    val iresp    = if (writesIrf)   new DecoupledIO(new ExeUnitResp(dataWidth)) else null
    val fresp    = if (writesFrf)   new DecoupledIO(new ExeUnitResp(dataWidth)) else null
    val ll_iresp = if (writesLlIrf) new DecoupledIO(new ExeUnitResp(dataWidth)) else null
    val ll_fresp = if (writesLlFrf) new DecoupledIO(new ExeUnitResp(dataWidth)) else null


    val bypass   = Output(Vec(numBypassStages, Valid(new ExeUnitResp(dataWidth))))
    val brupdate = Input(new BrUpdateInfo())


    // only used by the rocc unit
    val rocc = if (hasRocc) new RoCCShimCoreIO else null

    // only used by the branch unit
    val brinfo     = if (hasAlu) Output(new BrResolutionInfo()) else null
    val get_ftq_pc = if (hasJmpUnit) Flipped(new GetPCFromFtqIO()) else null
    val status     = Input(new freechips.rocketchip.rocket.MStatus())

    // only used by the fpu unit
    val fcsr_rm = if (hasFcsr) Input(Bits(tile.FPConstants.RM_SZ.W)) else null

    // only used by the mem unit
    val lsu_io = if (hasMem) Flipped(new boom.v5.lsu.LSUExeIO) else null
    val bp = if (hasMem) Input(Vec(nBreakpoints, new BP)) else null
    val mcontext = if (hasMem) Input(UInt(coreParams.mcontextWidth.W)) else null
    val scontext = if (hasMem) Input(UInt(coreParams.scontextWidth.W)) else null

    // TODO move this out of ExecutionUnit
    val com_exception = if (hasMem || hasRocc) Input(Bool()) else null

    // TMA L3: divider busy (INT div or FP div/sqrt)
    val perf_div_busy = Output(Bool())

    // FastMulDiv-R4: early MUL wakeup (core.scala drives the unit's slow-wakeup port with it)
    val mul_wakeup = if (hasMul) Output(Valid(new MicroOp())) else null
    // MulDivChain (mulUse2): the multiplier's E+1 product, one more register-read bypass source (core.scala appends it
    // after every exe unit's ALU bypasses)
    val mul_bypass = if (hasMul && enableMulUse2) Output(Valid(new ExeUnitResp(dataWidth))) else null

    // StoreDataPort-Split: integer store data to the LSU (io.lsu.int_stdata), in the unit's execute cycle
    val std_out = if (hasStd) Output(Valid(new ExeUnitResp(xLen))) else null
  })

  io.req.ready := false.B
  io.perf_div_busy := false.B // default: no divider
  if (hasMul) {
    io.mul_wakeup.valid := false.B
    io.mul_wakeup.bits  := DontCare
  }
  if (hasMul && enableMulUse2) {
    io.mul_bypass.valid := false.B
    io.mul_bypass.bits  := DontCare
  }

  if (writesIrf)   {
    io.iresp.valid := false.B
    io.iresp.bits := DontCare
    io.iresp.bits.fflags.valid := false.B
    io.iresp.bits.predicated := false.B
    assert(io.iresp.ready)
  }
  if (writesLlIrf) {
    io.ll_iresp.valid := false.B
    io.ll_iresp.bits := DontCare
    io.ll_iresp.bits.fflags.valid := false.B
    io.ll_iresp.bits.predicated := false.B
  }
  if (writesFrf)   {
    io.fresp.valid := false.B
    io.fresp.bits := DontCare
    io.fresp.bits.fflags.valid := false.B
    io.fresp.bits.predicated := false.B
    assert(io.fresp.ready)
  }
  if (writesLlFrf) {
    io.ll_fresp.valid := false.B
    io.ll_fresp.bits := DontCare
    io.ll_fresp.bits.fflags.valid := false.B
    io.ll_fresp.bits.predicated := false.B
  }

  // TODO add "number of fflag ports", so we can properly account for FPU+Mem combinations
  def hasFFlags     : Boolean = hasFpu || hasFdiv

  require ((hasFpu || hasFdiv) ^ (hasAlu || hasMul || hasMem || hasIfpu || hasStd), // StoreDataPort-Split: + hasStd
    "[execute] we no longer support mixing FP and Integer functional units in the same exe unit.")
  def hasFcsr = hasIfpu || hasFpu || hasFdiv

  require (bypassable || !alwaysBypassable,
    "[execute] an execution unit must be bypassable if it is always bypassable")

  def supportedFuncUnits = {
    new SupportedFuncUnits(
      alu = hasAlu,
      jmp = hasJmpUnit,
      mem = hasMem || hasStd, // StoreDataPort-Split: RegisterReadDecode decodes uopSTD from MemRRdDecode
      muld = hasMul || hasDiv,
      fpu = hasFpu,
      csr = hasCSR,
      fdiv = hasFdiv,
      ifpu = hasIfpu)
  }
}

/**
 * ALU execution unit that can have a branch, alu, mul, div, int to FP,
 * and memory unit.
 *
 * @param hasBrUnit does the exe unit have a branch unit
 * @param hasCSR does the exe unit write to the CSRFile
 * @param hasAlu does the exe unit have a alu
 * @param hasMul does the exe unit have a multiplier
 * @param hasDiv does the exe unit have a divider
 * @param hasIfpu does the exe unit have a int to FP unit
 * @param hasMem does the exe unit have a MemAddrCalcUnit
 */
class ALUExeUnit(
  hasJmpUnit     : Boolean = false,
  hasCSR         : Boolean = false,
  hasAlu         : Boolean = true,
  hasMul         : Boolean = false,
  hasDiv         : Boolean = false,
  hasIfpu        : Boolean = false,
  hasMem         : Boolean = false,
  hasRocc        : Boolean = false,
  hasSfb         : Boolean = false) // SfbPort3
  (implicit p: Parameters)
  extends ExecutionUnit(
    readsIrf         = true,
    writesIrf        = hasAlu || hasMul || hasDiv,
    writesLlIrf      = hasMem || hasRocc,
    writesLlFrf      = (hasIfpu || hasMem) && p(tile.TileKey).core.fpu != None,
    // FastMulDiv-R4: pad the ALU sharing the multiplier's write port to the multiplier latency
    // (was a hard-coded 3, the default imulLatency)
    numBypassStages  =
      if (hasAlu && hasMul) p(tile.TileKey).core.asInstanceOf[BoomCoreParams].imulLatency
      else if (hasAlu) 1 else 0,
    dataWidth        = 64 + 1,
    bypassable       = hasAlu,
    alwaysBypassable = hasAlu && !(hasMem || hasJmpUnit || hasMul || hasDiv || hasCSR || hasIfpu || hasRocc),
    hasCSR           = hasCSR,
    hasJmpUnit       = hasJmpUnit,
    hasAlu           = hasAlu,
    hasMul           = hasMul,
    hasDiv           = hasDiv,
    hasIfpu          = hasIfpu,
    hasMem           = hasMem,
    hasRocc          = hasRocc,
    hasSfb           = hasSfb)
  with freechips.rocketchip.rocket.constants.MemoryOpConstants
{
  require(!hasSfb || hasAlu, "SfbPort3: the SFB predicate setter needs an ALU")
  require(!(hasRocc && !hasCSR),
    "RoCC needs to be shared with CSR unit")
  require(!(hasMem && hasRocc),
    "We do not support execution unit with both Mem and Rocc writebacks")
  require(!(hasMem && hasIfpu),
    "TODO. Currently do not support AluMemExeUnit with FP")

  val out_str =
    BoomCoreStringPrefix("==ExeUnit==") +
    (if (hasAlu)  BoomCoreStringPrefix(" - ALU") else "") +
    (if (hasMul)  BoomCoreStringPrefix(" - Mul") else "") +
    (if (hasDiv)  BoomCoreStringPrefix(" - Div") else "") +
    (if (hasIfpu) BoomCoreStringPrefix(" - IFPU") else "") +
    (if (hasMem)  BoomCoreStringPrefix(" - Mem") else "") +
    (if (hasRocc) BoomCoreStringPrefix(" - RoCC") else "") +
    (if (hasSfb)  BoomCoreStringPrefix(" - SFB") else "")

  override def toString: String = out_str.toString

  val div_busy  = WireInit(false.B)
  val ifpu_busy = WireInit(false.B)

  // TMA L3: expose integer divider busy
  io.perf_div_busy := div_busy

  // The Functional Units --------------------
  // Specifically the functional units with fast writeback to IRF
  val iresp_fu_units = ArrayBuffer[FunctionalUnit]()

  io.fu_types := Mux(hasAlu.B, FU_ALU, 0.U) |
                 Mux(hasMul.B, FU_MUL, 0.U) |
                 Mux(!div_busy && hasDiv.B, FU_DIV, 0.U) |
                 Mux(hasCSR.B, FU_CSR, 0.U) |
                 Mux(hasJmpUnit.B, FU_JMP, 0.U) |
                 Mux(!ifpu_busy && hasIfpu.B, FU_I2F, 0.U) |
                 Mux(hasMem.B, FU_MEM, 0.U) |
                 Mux(hasSfb.B, FU_SFB, 0.U) // SfbPort3

  // ALU Unit -------------------------------
  var alu: ALUUnit = null
  if (hasAlu) {
    alu = Module(new ALUUnit(isJmpUnit = hasJmpUnit,
                             numStages = numBypassStages,
                             dataWidth = xLen))
    alu.io.req.valid := (
      io.req.valid &&
      (io.req.bits.uop.fu_code === FU_ALU ||
       io.req.bits.uop.fu_code === FU_JMP ||
       (hasSfb.B && io.req.bits.uop.fu_code === FU_SFB) || // SfbPort3: the predicate setter's compare
      (io.req.bits.uop.fu_code === FU_CSR && io.req.bits.uop.uopc =/= uopROCC)))
    //ROCC Rocc Commands are taken by the RoCC unit

    alu.io.req.bits.uop      := io.req.bits.uop
    alu.io.req.bits.kill     := io.req.bits.kill
    alu.io.req.bits.rs1_data := io.req.bits.rs1_data
    alu.io.req.bits.rs2_data := io.req.bits.rs2_data
    alu.io.req.bits.rs3_data := DontCare
    alu.io.req.bits.pred_data := io.req.bits.pred_data
    alu.io.resp.ready := DontCare
    alu.io.brupdate := io.brupdate

    iresp_fu_units += alu

    // Bypassing only applies to ALU
    io.bypass := alu.io.bypass

    // branch unit is embedded inside the ALU
    io.brinfo := alu.io.brinfo
    if (hasJmpUnit) {
      alu.io.get_ftq_pc <> io.get_ftq_pc
    }
  }

  var rocc: RoCCShim = null
  if (hasRocc) {
    rocc = Module(new RoCCShim)
    rocc.io.req.valid         := io.req.valid && io.req.bits.uop.uopc === uopROCC
    rocc.io.req.bits          := DontCare
    rocc.io.req.bits.uop      := io.req.bits.uop
    rocc.io.req.bits.kill     := io.req.bits.kill
    rocc.io.req.bits.rs1_data := io.req.bits.rs1_data
    rocc.io.req.bits.rs2_data := io.req.bits.rs2_data
    rocc.io.brupdate          := io.brupdate // We should assert on this somewhere
    rocc.io.status            := io.status
    rocc.io.exception         := io.com_exception
    io.rocc                   <> rocc.io.core

    rocc.io.resp.ready        := io.ll_iresp.ready
    io.ll_iresp.valid         := rocc.io.resp.valid
    io.ll_iresp.bits.uop      := rocc.io.resp.bits.uop
    io.ll_iresp.bits.data     := rocc.io.resp.bits.data
  }


  // Pipelined, IMul Unit ------------------
  var imul: PipelinedMulUnit = null
  if (hasMul) {
    imul = Module(new PipelinedMulUnit(imulLatency, xLen))
    imul.io <> DontCare
    imul.io.req.valid         := io.req.valid && io.req.bits.uop.fu_code_is(FU_MUL)
    imul.io.req.bits.uop      := io.req.bits.uop
    imul.io.req.bits.rs1_data := io.req.bits.rs1_data
    imul.io.req.bits.rs2_data := io.req.bits.rs2_data
    imul.io.req.bits.kill     := io.req.bits.kill
    imul.io.brupdate := io.brupdate
    iresp_fu_units += imul

    // FastMulDiv-R4: the product reaches this unit's write port imulLatency cycles after it enters the
    // multiplier (E). A dependent issued at E+imulLatency-1 reads it in register read through the
    // regfile's write->read bypass, so announce the pdst imulLatency-2 cycles after E (in E for latency 2).
    var wkV = io.req.valid && io.req.bits.uop.fu_code_is(FU_MUL) && io.req.bits.uop.ldst_val &&
              io.req.bits.uop.dst_rtype === RT_FIX &&
              !IsKilledByBranch(io.brupdate, io.req.bits.uop) && !io.req.bits.kill
    var wkU = io.req.bits.uop
    for (s <- 0 until imulLatency - 2) {
      val nv = RegNext(wkV && !IsKilledByBranch(io.brupdate, wkU) && !io.req.bits.kill, false.B)
      val nu = RegNext(GetNewUopAndBrMask(wkU, io.brupdate))
      wkV = nv; wkU = nu
    }
    io.mul_wakeup.valid := enableFastMul.B && wkV
    io.mul_wakeup.bits  := wkU
    // MulDivChain (mulUse2): the E+1 product bypass (core.scala moves this unit's MUL wakeup to register read)
    if (enableMulUse2) { io.mul_bypass := imul.e1_bypass.get }
  }

  var ifpu: IntToFPUnit = null
  if (hasIfpu) {
    ifpu = Module(new IntToFPUnit(latency=intToFpLatency))
    ifpu.io.req        <> io.req
    ifpu.io.req.valid  := io.req.valid && io.req.bits.uop.fu_code_is(FU_I2F)
    ifpu.io.fcsr_rm    := io.fcsr_rm
    ifpu.io.brupdate   <> io.brupdate
    ifpu.io.resp.ready := DontCare

    // buffer up results since we share write-port on integer regfile.
    val queue = Module(new BranchKillableQueue(new ExeUnitResp(dataWidth),
      entries = intToFpLatency + 10)) // TODO being overly conservative
    // FastRecovery (FastFlushRestore): drop a result that leaves the pipe in the flush cycle. Its instruction is
    // squashed, BranchKillableQueue keeps an entry enqueued while it flushes, and the fast restore has already
    // invalidated the ROB when such an entry would drain (filter flushes on enqueue, as for the divide latch).
    queue.io.enq.valid       := ifpu.io.resp.valid && !io.req.bits.kill
    queue.io.enq.bits.uop    := ifpu.io.resp.bits.uop
    queue.io.enq.bits.data   := ifpu.io.resp.bits.data
    queue.io.enq.bits.predicated := ifpu.io.resp.bits.predicated
    queue.io.enq.bits.fflags := ifpu.io.resp.bits.fflags
    queue.io.brupdate := io.brupdate
    queue.io.flush := io.req.bits.kill

    io.ll_fresp <> queue.io.deq
    // TimingI2FBusy: busy from a register: the queue was not empty or took an entry last cycle (entries appear only by
    // enqueue, so this is never clear while the queue holds one; it clears a cycle after the queue drains)
    ifpu_busy := (if (enableI2FBusyReg) RegNext(!queue.io.empty || queue.io.enq.valid, false.B) else !(queue.io.empty))
    assert(ifpu_busy || queue.io.empty, "[exe] TimingI2FBusy: I2F not busy while its result queue holds an entry")
    assert (queue.io.enq.ready)
  }

  // Div/Rem Unit -----------------------
  var div: DivUnit = null
  val div_resp_val = WireInit(false.B)
  if (hasDiv) {
    div = Module(new DivUnit(xLen))
    div.io <> DontCare
    div.io.brupdate            := io.brupdate
    if (enableDivIssueLatch) {
      // FastMulDiv-R4 DivIssueLatch: a divide may issue while the divider is busy; it waits here (at
      // most one) and enters the divider the cycle the divider frees. Flow-through, so a divide that
      // finds the divider idle enters it in E as before.
      // entries = 2: a 1-entry BranchKillableQueue has zero-width pointers and count; the FU_DIV issue
      // mask below never lets it hold more than one divide (asserted).
      val div_q = Module(new BranchKillableQueue(new FuncUnitReq(xLen), entries = 2, flow = true))
      // BranchKillableQueue does not check brupdate on enqueue: filter kills here.
      div_q.io.enq.valid         := io.req.valid && io.req.bits.uop.fu_code_is(FU_DIV) &&
                                    !IsKilledByBranch(io.brupdate, io.req.bits.uop) && !io.req.bits.kill
      div_q.io.enq.bits          := DontCare
      div_q.io.enq.bits.uop      := io.req.bits.uop
      div_q.io.enq.bits.rs1_data := io.req.bits.rs1_data
      div_q.io.enq.bits.rs2_data := io.req.bits.rs2_data
      div_q.io.brupdate          := io.brupdate
      div_q.io.flush             := io.req.bits.kill
      div.io.req.valid           := div_q.io.deq.valid
      div.io.req.bits.uop        := div_q.io.deq.bits.uop
      div.io.req.bits.rs1_data   := div_q.io.deq.bits.rs1_data
      div.io.req.bits.rs2_data   := div_q.io.deq.bits.rs2_data
      div.io.req.bits.kill       := io.req.bits.kill   // the live flush, not the value captured at enqueue
      div_q.io.deq.ready         := div.io.req.ready
      assert(!(div_q.io.enq.valid && !div_q.io.empty), "DivIssueLatch: a divide arrived while another was waiting")
      // FU_DIV leaves io.fu_types while a divide waits or is being latched; core.scala's
      // RegNext(idiv_issued) mask covers a divide in register read.
      // TimingDivBusy: without the enqueue's live branch-kill / flush terms (brupdate's b1 mispredict mask reached
      // FU_DIV, the int issue select and its grants). A divide that is killed in E while the divider is busy holds
      // FU_DIV one extra cycle; any divide that would wait in div_q still sets it, so the one-entry bound holds.
      val div_arriving = if (enableDivBusyNoKill) io.req.valid && io.req.bits.uop.fu_code_is(FU_DIV)
                         else div_q.io.enq.valid
      // MulDivChain (divNoBubble): div.io.req.ready also accepts a divide in the engine's response cycle (it follows the
      // write port's ready); FU_DIV and divider_active keep the parent's register decode (the engine is not idle), so
      // the int IQ select sees the same flop-decoded mask and the latch's one-entry bound holds (FU_DIV is held at least
      // as long as before)
      val div_free = if (enableDivNoBubble) div.idle else div.io.req.ready
      div_busy := !div_q.io.empty || (div_arriving && !div_free)
      // TMA divider_active: busy from a divide's E cycle until the divider frees, as before, plus latch waits
      io.perf_div_busy := !div_free || !div_q.io.empty ||
                          (io.req.valid && io.req.bits.uop.fu_code_is(FU_DIV))
    } else {
      div.io.req.valid           := io.req.valid && io.req.bits.uop.fu_code_is(FU_DIV) && hasDiv.B
      div.io.req.bits.uop        := io.req.bits.uop
      div.io.req.bits.rs1_data   := io.req.bits.rs1_data
      div.io.req.bits.rs2_data   := io.req.bits.rs2_data
      div.io.req.bits.kill       := io.req.bits.kill
      div_busy     := !div.io.req.ready ||
                      (io.req.valid && io.req.bits.uop.fu_code_is(FU_DIV))
    }

    // share write port with the pipelined units
    div.io.resp.ready := !(iresp_fu_units.map(_.io.resp.valid).reduce(_|_))

    div_resp_val := div.io.resp.valid

    iresp_fu_units += div
  }

  // Mem Unit --------------------------
  if (hasMem) {
    require(!hasAlu)
    val maddrcalc = Module(new MemAddrCalcUnit)
    maddrcalc.io.req        <> io.req
    maddrcalc.io.req.valid  := io.req.valid && io.req.bits.uop.fu_code_is(FU_MEM)
    maddrcalc.io.brupdate     <> io.brupdate
    maddrcalc.io.status     := io.status
    maddrcalc.io.bp         := io.bp
    maddrcalc.io.mcontext   := io.mcontext
    maddrcalc.io.scontext   := io.scontext
    maddrcalc.io.resp.ready := DontCare
    require(numBypassStages == 0)

    io.lsu_io.req := maddrcalc.io.resp

    io.ll_iresp <> io.lsu_io.iresp
    if (usingFPU) {
      io.ll_fresp <> io.lsu_io.fresp
    }
  }

  // Outputs (Write Port #0)  ---------------
  if (writesIrf) {
    io.iresp.valid     := iresp_fu_units.map(_.io.resp.valid).reduce(_|_)
    io.iresp.bits.uop  := PriorityMux(iresp_fu_units.map(f =>
      (f.io.resp.valid, f.io.resp.bits.uop)).toSeq)
    io.iresp.bits.data := PriorityMux(iresp_fu_units.map(f =>
      (f.io.resp.valid, f.io.resp.bits.data)).toSeq)
    io.iresp.bits.predicated := PriorityMux(iresp_fu_units.map(f =>
      (f.io.resp.valid, f.io.resp.bits.predicated)).toSeq)

    // pulled out for critical path reasons
    // TODO: Does this make sense as part of the iresp bundle?
    if (hasAlu) {
      io.iresp.bits.uop.csr_addr := ImmGen(alu.io.resp.bits.uop.imm_packed, IS_I).asUInt
      io.iresp.bits.uop.ctrl.csr_cmd := alu.io.resp.bits.uop.ctrl.csr_cmd
    }
  }

  assert ((PopCount(iresp_fu_units.map(_.io.resp.valid)) <= 1.U && !div_resp_val) ||
          (PopCount(iresp_fu_units.map(_.io.resp.valid)) <= 2.U && (div_resp_val)),
          "Multiple functional units are fighting over the write port.")
}

/**
 * StoreDataPort-Split: integer store-data unit, on the mem-IQ issue port after the memWidth AGU ports. It takes only
 * the data half (uopSTD, FU_STD) of a split integer store and sends {uop, data} to the LSU (io.lsu.int_stdata) in its
 * execute cycle, the cycle an AGU-port STD would write the STQ. core.scala moves the data register (prs2) to operand 1
 * at issue, so the unit has one IRF read port (operand 1, through the normal bypass muxes). It writes no register: no
 * IRF write port, wakeup port or bypass source.
 */
class StoreDataExeUnit(implicit p: Parameters)
  extends ExecutionUnit(
    readsIrf         = true,
    writesIrf        = false,
    numBypassStages  = 0,
    dataWidth        = 64 + 1,
    bypassable       = false,
    hasStd           = true,
    numIrfReadPorts  = 1)
{
  val out_str =
    BoomCoreStringPrefix("==ExeUnit==") +
    BoomCoreStringPrefix(" - StoreData (1 IRF read port)")

  override def toString: String = out_str.toString

  io.fu_types := FU_STD

  // FastRecovery (FastFlushRestore): the pipeline flushes in one cycle, so no store data leaves in the flush cycle
  // (io.req.bits.kill): a squashed store must not write its freed STQ entry or clear its invalidated ROB entry.
  io.std_out.valid             := io.req.valid && !IsKilledByBranch(io.brupdate, io.req.bits.uop) && !io.req.bits.kill
  io.std_out.bits              := DontCare
  io.std_out.bits.uop          := GetNewUopAndBrMask(io.req.bits.uop, io.brupdate)
  io.std_out.bits.data         := io.req.bits.rs1_data(xLen-1, 0) // the data register is remapped to operand 1 at issue
  io.std_out.bits.predicated   := false.B
  io.std_out.bits.fflags.valid := false.B

  assert (!(io.req.valid && io.req.bits.uop.uopc =/= uopSTD), "[std] only store-data uops reach the store-data port")
}

/**
 * FPU-only unit, with optional second write-port for ToInt micro-ops.
 *
 * @param hasFpu does the exe unit have a fpu
 * @param hasFdiv does the exe unit have a FP divider
 * @param hasFpiu does the exe unit have a FP to int unit
 */
class FPUExeUnit(
  hasFpu  : Boolean = true,
  hasFdiv : Boolean = false,
  hasFpiu : Boolean = false
  )
  (implicit p: Parameters)
  extends ExecutionUnit(
    readsFrf  = true,
    writesFrf = true,
    writesLlIrf = hasFpiu,
    writesIrf = false,
    numBypassStages = 0,
    dataWidth = p(tile.TileKey).core.fpu.get.fLen + 1,
    bypassable = false,
    hasFpu  = hasFpu,
    hasFdiv = hasFdiv,
    hasFpiu = hasFpiu) with tile.HasFPUParameters
{
  val out_str =
    BoomCoreStringPrefix("==ExeUnit==")
    (if (hasFpu)  BoomCoreStringPrefix("- FPU (Latency: " + dfmaLatency + ")") else "") +
    (if (hasFdiv) BoomCoreStringPrefix("- FDiv/FSqrt") else "") +
    (if (hasFpiu) BoomCoreStringPrefix("- FPIU (writes to Integer RF)") else "")

  val fdiv_busy = WireInit(false.B)
  val fpiu_busy = WireInit(false.B)

  // TMA L3: expose FP divider busy
  io.perf_div_busy := fdiv_busy

  // The Functional Units --------------------
  val fu_units = ArrayBuffer[FunctionalUnit]()

  io.fu_types := Mux(hasFpu.B, FU_FPU, 0.U) |
                 Mux(!fdiv_busy && hasFdiv.B, FU_FDV, 0.U) |
                 Mux(!fpiu_busy && hasFpiu.B, FU_F2I, 0.U)

  // FPU Unit -----------------------
  var fpu: FPUUnit = null
  val fpu_resp_val = WireInit(false.B)
  val fpu_resp_fflags = Wire(new ValidIO(new FFlagsResp()))
  fpu_resp_fflags.valid := false.B
  if (hasFpu) {
    fpu = Module(new FPUUnit())
    fpu.io.req.valid         := io.req.valid &&
                                (io.req.bits.uop.fu_code_is(FU_FPU) ||
                                io.req.bits.uop.fu_code_is(FU_F2I)) // TODO move to using a separate unit
    fpu.io.req.bits.uop      := io.req.bits.uop
    fpu.io.req.bits.rs1_data := io.req.bits.rs1_data
    fpu.io.req.bits.rs2_data := io.req.bits.rs2_data
    fpu.io.req.bits.rs3_data := io.req.bits.rs3_data
    fpu.io.req.bits.pred_data := false.B
    fpu.io.req.bits.kill     := io.req.bits.kill
    fpu.io.fcsr_rm           := io.fcsr_rm
    fpu.io.brupdate          := io.brupdate
    fpu.io.resp.ready        := DontCare
    fpu_resp_val             := fpu.io.resp.valid
    fpu_resp_fflags          := fpu.io.resp.bits.fflags

    fu_units += fpu
  }

  // FDiv/FSqrt Unit -----------------------
  var fdivsqrt: FDivSqrtUnit = null
  val fdiv_resp_fflags = Wire(new ValidIO(new FFlagsResp()))
  fdiv_resp_fflags := DontCare
  fdiv_resp_fflags.valid := false.B
  if (hasFdiv) {
    fdivsqrt = Module(new FDivSqrtUnit())
    fdivsqrt.io.req.valid         := io.req.valid && io.req.bits.uop.fu_code_is(FU_FDV)
    fdivsqrt.io.req.bits.uop      := io.req.bits.uop
    fdivsqrt.io.req.bits.rs1_data := io.req.bits.rs1_data
    fdivsqrt.io.req.bits.rs2_data := io.req.bits.rs2_data
    fdivsqrt.io.req.bits.rs3_data := DontCare
    fdivsqrt.io.req.bits.pred_data := false.B
    fdivsqrt.io.req.bits.kill     := io.req.bits.kill
    fdivsqrt.io.fcsr_rm           := io.fcsr_rm
    fdivsqrt.io.brupdate          := io.brupdate

    // share write port with the pipelined units
    fdivsqrt.io.resp.ready := !(fu_units.map(_.io.resp.valid).reduce(_|_)) // TODO PERF will get blocked by fpiu.

    fdiv_busy := !fdivsqrt.io.req.ready || (io.req.valid && io.req.bits.uop.fu_code_is(FU_FDV))

    fdiv_resp_fflags := fdivsqrt.io.resp.bits.fflags

    fu_units += fdivsqrt
  }

  // Outputs (Write Port #0)  ---------------

  io.fresp.valid       := fu_units.map(_.io.resp.valid).reduce(_|_) &&
                          !(fpu.io.resp.valid && fpu.io.resp.bits.uop.fu_code_is(FU_F2I))
  io.fresp.bits.uop    := PriorityMux(fu_units.map(f => (f.io.resp.valid,
                                                         f.io.resp.bits.uop)).toSeq)
  io.fresp.bits.data:= PriorityMux(fu_units.map(f => (f.io.resp.valid, f.io.resp.bits.data)).toSeq)
  io.fresp.bits.fflags := Mux(fpu_resp_val, fpu_resp_fflags, fdiv_resp_fflags)

  // Outputs (Write Port #1) -- FpToInt Queuing Unit -----------------------

  if (hasFpiu) {
    // TODO instantiate our own fpiu; and remove it from fpu.scala.
    // buffer up results since we share write-port on integer regfile.
    val queue = Module(new BranchKillableQueue(new ExeUnitResp(dataWidth),
      entries = dfmaLatency + 10))
    queue.io.enq.valid       := (fpu.io.resp.valid &&
                                 fpu.io.resp.bits.uop.fu_code_is(FU_F2I) &&
                                 fpu.io.resp.bits.uop.uopc =/= uopSTA && // STA means store data gen for floating point
                                 !io.req.bits.kill) // FastRecovery: no squashed result after a flush (see the I2F queue)
    queue.io.enq.bits.uop    := fpu.io.resp.bits.uop
    queue.io.enq.bits.data   := fpu.io.resp.bits.data
    queue.io.enq.bits.predicated := fpu.io.resp.bits.predicated
    queue.io.enq.bits.fflags := fpu.io.resp.bits.fflags
    queue.io.brupdate          := io.brupdate
    queue.io.flush           := io.req.bits.kill

    assert (queue.io.enq.ready) // If this backs up, we've miscalculated the size of the queue.

    val fp_sdq = Module(new BranchKillableQueue(new ExeUnitResp(dataWidth),
      entries = 3)) // Lets us backpressure floating point store data
    fp_sdq.io.enq.valid      := io.req.valid && io.req.bits.uop.uopc === uopSTA && !IsKilledByBranch(io.brupdate, io.req.bits.uop) &&
                                !io.req.bits.kill // FastRecovery: as above (a squashed store's data could reach a reallocated STQ entry)
    fp_sdq.io.enq.bits.uop   := io.req.bits.uop
    fp_sdq.io.enq.bits.data  := ieee(io.req.bits.rs2_data)
    fp_sdq.io.enq.bits.predicated := false.B
    fp_sdq.io.enq.bits.fflags := DontCare
    fp_sdq.io.brupdate         := io.brupdate
    fp_sdq.io.flush          := io.req.bits.kill

    assert(!(fp_sdq.io.enq.valid && !fp_sdq.io.enq.ready))

    val resp_arb = Module(new Arbiter(new ExeUnitResp(dataWidth), 2))
    resp_arb.io.in(0) <> queue.io.deq
    resp_arb.io.in(1) <> fp_sdq.io.deq
    io.ll_iresp       <> resp_arb.io.out

    fpiu_busy := !(queue.io.empty && fp_sdq.io.empty)
  }

  override def toString: String = out_str.toString
}
