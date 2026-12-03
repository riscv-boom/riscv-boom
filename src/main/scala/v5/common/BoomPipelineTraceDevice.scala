// Pipeline Trace Control MMIO Device
//
// Allows software to enable/disable the pipeline trace at runtime, and to
// configure periodic tracing mode (trace for `intervalLength` retired
// instructions every `intervalPeriod` retired instructions).
//
// Only instantiated when enablePipelineTrace is true; address is
// 0x10100000 + tileId * 0x1000 (4 KB per tile).
//
// Register map:
//   offset 0x00: TRACE_CTRL (64-bit R/W)
//     bit 0: trace_enable — master enable (1 = tracing active). Default: enOnStartup = true.
//     bit 1: periodic_en  — periodic mode enable. Default: periodicEnOnStartup = false.
//     bits 63:2: reserved.
//   offset 0x08: INTERVAL_PERIOD (64-bit R/W)
//     Number of retired instructions per period. Default: defaultIntervalPeriod = 0.
//   offset 0x10: INTERVAL_LENGTH (64-bit R/W)
//     Number of retired instructions to trace at start of each period.
//     Must be <= INTERVAL_PERIOD (otherwise always on). Default: defaultIntervalLength = 0.
//   offset 0x18: START_INSTRET (64-bit R/W)
//     Nothing is traced until this many instructions have retired (the core's instret
//     count since reset). Periods start counting from it, if it is set before it is
//     reached. Default: defaultStartInstret = 0 (from reset).
//
// Effective trace active = trace_enable AND instret >= start AND
//   (NOT periodic_en OR (retire_counter mod period) < length)

package boom.v5.common

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.regmapper._
import freechips.rocketchip.tilelink._

case class BoomPipelineTraceParams(
  address: BigInt = 0x10100000L,
  enOnStartup: Boolean = true,
  periodicEnOnStartup: Boolean = false,
  defaultIntervalPeriod: Int = 0,
  defaultIntervalLength: Int = 0,
  defaultStartInstret: BigInt = 0)

class BoomPipelineTraceIO extends Bundle {
  val trace_enable = Output(Bool())
  val periodic_en  = Output(Bool())
  val interval_period = Output(UInt(64.W))
  val interval_length = Output(UInt(64.W))
  val start_instret   = Output(UInt(64.W))
}

class BoomPipelineTraceDevice(val params: BoomPipelineTraceParams, beatBytes: Int)(implicit p: Parameters)
    extends LazyModule
{
  val device = new SimpleDevice("boom-pipeline-trace", Seq("ucb-bar,boom-pipeline-trace"))
  val node = TLRegisterNode(
    Seq(AddressSet(params.address, 4096 - 1)),
    device,
    "reg/control",
    beatBytes = beatBytes)

  lazy val module = new BoomPipelineTraceDeviceImp(this)

  class BoomPipelineTraceDeviceImp(outer: BoomPipelineTraceDevice) extends LazyModuleImp(outer) {
    val io = IO(new BoomPipelineTraceIO)

    val trace_enable    = RegInit(outer.params.enOnStartup.B)
    val periodic_en     = RegInit(outer.params.periodicEnOnStartup.B)
    val interval_period = RegInit(outer.params.defaultIntervalPeriod.U(64.W))
    val interval_length = RegInit(outer.params.defaultIntervalLength.U(64.W))
    val start_instret   = RegInit(outer.params.defaultStartInstret.U(64.W))

    io.trace_enable    := trace_enable
    io.periodic_en     := periodic_en
    io.interval_period := interval_period
    io.interval_length := interval_length
    io.start_instret   := start_instret

    outer.node.regmap(
      0x00 -> Seq(RegField(1, trace_enable, RegFieldDesc("trace_enable", "Pipeline trace master enable")),
                  RegField(1, periodic_en,  RegFieldDesc("periodic_en", "Periodic trace mode enable")),
                  RegField(62)),  // reserved bits 63:2
      0x08 -> Seq(RegField(64, interval_period, RegFieldDesc("interval_period", "Retired instructions per period"))),
      0x10 -> Seq(RegField(64, interval_length, RegFieldDesc("interval_length", "Retired instructions to trace per period"))),
      0x18 -> Seq(RegField(64, start_instret,   RegFieldDesc("start_instret", "No tracing until this many instructions retire; periods start here")))
    )
  }
}
