//******************************************************************************
// Copyright (c) 2015 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

package boom.v5.common

import chisel3._
import chisel3.util.{log2Up}

import org.chipsalliance.cde.config.{Parameters, Config, Field}
import freechips.rocketchip.subsystem._
import freechips.rocketchip.devices.tilelink.{BootROMParams}
import freechips.rocketchip.prci.{SynchronousCrossing, AsynchronousCrossing, RationalCrossing}
import freechips.rocketchip.rocket._
import freechips.rocketchip.tile._
import pmu.{PMUParams, TilePMUParams}

import boom.v5.ifu._
import boom.v5.exu._
import boom.v5.lsu._

// ---------------------
// BOOM Config Fragments
// ---------------------

/** Collect PMU events in every BOOM tile, keeping any tile PMU already configured. */
class WithPMUEvents extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem)) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(
      pmu = Some(tp.tileParams.pmu.getOrElse(PMUParams()))))
    case other => other
  }
})

/** Add a tile PMU to every BOOM tile (separate from the CSR HPM counters).
  * Tile i's registers are at baseAddress + i * 0x1000.
  */
class WithTilePMU(baseAddress: BigInt = BigInt("40000000", 16), counterBits: Int = 64) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem)) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(
      pmu = Some(PMUParams(tilePMU = Some(
        TilePMUParams(baseAddress + BigInt(tp.tileParams.tileId) * 0x1000, counterBits))))))
    case other => other
  }
})

class WithBoomCommitLogPrintf extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableCommitLogPrintf = true
    )))
    case other => other
  }
})

// Like WithBoomCommitLogPrintf, but additionally wraps each committed opcode
// in a DASM(...) token so that spike-dasm rewrites it to a disassembled
// mnemonic in the trace. Breaks direct line-diff against Spike's
// --log-commits output; use WithBoomCommitLogPrintf for cosim.
class WithBoomHumanReadableCommitLog extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableCommitLogPrintf = true,
      enableCommitLogHumanReadable = true
    )))
    case other => other
  }
})


class WithBoomBranchPrintf extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableBranchPrintf = true
    )))
    case other => other
  }
})

// Full pipeline trace: prints one line per stage per instruction with a
// sequence number prefix. Post-process with `sort -k2,2n -s` to group by
// instruction. Enable with +verbose in Verilator simulation.
// All parameters are runtime-writable via the MMIO device at 0x10100000.
class WithBoomPipelineTrace(
    enOnStartup: Boolean = true,
    periodicEn: Boolean = false,
    intervalPeriod: Int = 0,
    intervalLength: Int = 0,
    startInstret: BigInt = 0
) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enablePipelineTrace = true,
      pipelineTraceEnOnStartup = enOnStartup,
      pipelineTracePeriodicEn = periodicEn,
      pipelineTraceIntervalPeriod = intervalPeriod,
      pipelineTraceIntervalLength = intervalLength,
      pipelineTraceStartInstret = startInstret
    )))
    case other => other
  }
})

class WithBoomTMACounters extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTMACounters = true,
      enableMemOrderCounters = true
    )))
    case other => other
  }
})

// Reset values for the BoomPerfCounterDevice printf trigger
class WithBoomTMAPrintfTrigger(
    trigger: BigInt,
    cycleTrigger: Boolean = false,
    instretTrigger: Boolean = false,
    periodic: Boolean = false
) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => {
    require(!(cycleTrigger && instretTrigger), "WithBoomTMAPrintfTrigger: pick cycleTrigger or instretTrigger, not both")
    val control32 = (if (cycleTrigger) 0x2 else 0) | (if (instretTrigger) 0x4 else 0) | (if (periodic) 0x8 else 0)
    up(TilesLocated(InSubsystem), site) map {
      case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
        tmaControl32OnStartup = control32,
        tmaTriggerOnStartup = trigger
      )))
      case other => other
    }
  }
})

class WithBoomDataDepCounters extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDataDepCounters = true
    )))
    case other => other
  }
})

class WithBoomOOOEngineCounters extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableOOOEngineCounters = true
    )))
    case other => other
  }
})

class WithBoomMemOrderCounters extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableMemOrderCounters = true
    )))
    case other => other
  }
})

// Enable DPI-C based TMA counter dump at simulation end.
// Only use in Verilator/VCS simulation configs — not for FPGA, FireSim, or ASIC.
class WithBoomTMASimDump extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTMASimDump = true
    )))
    case other => other
  }
})

// Undo WithBoomTMASimDump for flows that can't host the DPI-C blackbox
// (e.g. FireSim configs derived from Verilator configs that enable it).
class WithoutBoomTMASimDump extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTMASimDump = false
    )))
    case other => other
  }
})

class WithNBoomPerfCounters(n: Int) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      nPerfCounters = n
    )))
    case other => other
  }
})

/** ExecuteRedirect (ooo): mispredict recovery. The two oldest conditional branches / JALRs in register read on the
 *  ALU ports read their FTQ PC, entry and ghist on two extra FTQ read ports (get_pc(2)/(3)). execute: in the branch's
 *  execute cycle E, the oldest mispredicting conditional candidate redirects fetch to its other direction (precomputed
 *  from the registered FTQ data; the ALU compare only selects it). JALRs and conditional candidates not fired at E
 *  redirect at b1 (EarlyRedirect); anything else at the stock b2. The frontend gets its own b2 view (fe_b2) so the FTQ
 *  rewrites the redirected entry in the redirect cycle; rename/ROB/LSU/IQs keep the stock b1/b2.
 *  Fallbacks: WithBoomExecuteRedirect(execute = false) (b1 only) / (enable = false) (stock b2). */
class WithBoomExecuteRedirect(execute: Boolean = true, enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableEarlyRedirect = enable,
      enableExecuteRedirect = enable && execute
    )))
    case other => other
  }
})

/** EarlyPredict (branch_predictor): the f1/f2 predictions agree with f3 more often. btbAtF1: BTB hits supply the f1
 *  target/type and the BIM the f1 direction (the FA-uBTB covers BTB misses). tageAtF2: TAGE's provider/alt-on-weak
 *  direction overrides branch slots at f2 (1 bubble instead of 2 at f3). earlyRAS: BTB-predicted returns take their
 *  f1/f2 target from an early RAS copy at the stage's ghist.ras_idx; predicted calls push into it; every f3 RAS write
 *  (push, and the Tage8RasCkpt redirect repair of the checkpointed entries) is mirrored into it, and f1/f2 never write
 *  the f3 RAS. With Tage8RasCkpt's TAGE8 the f2 direction uses TAGE8's alt-on-new-allocation rule, as f3 does.
 *  btbOffsetSz: BTB target offsets (13 -> 21 bits). It does not set branchPredictor, so it composes with any BPD mixin.
 *  WithBoomEarlyPredict(false, false, false, 13) builds the parent. */
class WithBoomEarlyPredict(btbAtF1: Boolean = true, tageAtF2: Boolean = true, earlyRAS: Boolean = true,
                           btbOffsetSz: Int = 21) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdBtbAtF1 = btbAtF1,
      bpdTageAtF2 = tageAtF2,
      enableEarlyRAS = earlyRAS,
      btbOffsetSz = btbOffsetSz
    )))
    case other => other
  }
})

/** TranslationReach (dcache_dtlb): data-translation reach. The shared L2 TLB (rocket PTW) grows from 512 direct-mapped
 *  to 2048 4-way base-page entries and gains a 256-entry 4-way section for 2 MiB leaves (nL2TLBSuperpageEntries; a
 *  hit answers with level pgLevels-2, so the L1 TLBs insert a superpage entry); the PTE cache grows 8 -> 32.
 *  Merge: TranslationReach's L1 DTLB geometry (64 unsectored + 32 superpage entries) and refill-cycle miss_rdy
 *  (enableDTLBEarlyRetry) are the same as DTLBReach64's and are owned by WithBoomDTLBReach; this fragment keeps only
 *  the L2 TLB and PTE cache. WithBoomTranslationReach(enable = false) restores the parent's L2 TLB and PTE cache. */
// WalkOverlap (dcache_dtlb, DSE v2 iter 34): l2tlbWays / pteCacheEntries size the base-page section's associativity
// (same 2048 entries) and the non-leaf PTE cache; (4, 32) are TranslationReach's own values
class WithBoomTranslationReach(enable: Boolean = true, l2tlbWays: Int = 4, pteCacheEntries: Int = 32) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      nL2TLBEntries          = if (enable) 2048 else 512,
      nL2TLBWays             = if (enable) l2tlbWays else 1,
      nL2TLBSuperpageEntries = if (enable) 256 else 0,
      nL2TLBSuperpageWays    = 4,
      nPTECacheEntries       = if (enable) pteCacheEntries else 8
    )))
    case other => other
  }
})

/** OrderGuard2 (lsu): memory-ordering speculation. guard: a load whose STQ search finds an older store with a
 *  still-virtual address (its STA missed the DTLB) and the same page-offset dword sleeps until that store translates
 *  or drains, then re-fires and forwards or reads the cache. fastStaRetry: STA retries are scheduled before load
 *  retries, and an untranslated store may retry while the walker is busy, once per DTLB refill (tlb_retry_wait).
 *  storeSets: a 1024-entry SSIT + 128-entry LFST store-set predictor, trained on store->load ordering failures; a
 *  predicted load waits for its set's last store to translate. Ordering checks and the refetch flush are unchanged.
 *  LDQ/STQ grow 32/32 -> 48/64 where they were already set, in WithNMegaBoomsBigCaches (LSQRelief then takes the LDQ
 *  to 64 through BoomLdqEntriesKey, WithBoomLSQRelief).
 *  Attribution: WithBoomOrderGuard2(guard = false) / (fastStaRetry = false) / (storeSets = false). */
class WithBoomOrderGuard2(guard: Boolean = true, fastStaRetry: Boolean = true, storeSets: Boolean = true)
  extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableUntranslatedStoreGuard = guard,
      enableFastStaRetry           = fastStaRetry,
      enableStoreSets              = storeSets
    )))
    case other => other
  }
})

/** FastIssue (issue): removes the bubbles between "value / port available" and "uop issues" in the int and mem IQs.
 *  dispatchIssue (intIQ / memIQ): a dispatching uop whose operands are ready in the registered rename busy table is a
 *  select candidate in its dispatch cycle, on the ports left after the slot scan, and is never written into the
 *  queue; rename drops the same-cycle re-busy of a pdst whose fast wakeup it broadcast (JALRs, fences, AMOs, unique
 *  uops and SFB uops excluded). jmpFastWakeup: AUIPC/JAL/JALR are bypassable (fast wakeup at issue). drainSteer:
 *  while >= drainDepth committed stores wait to fire, the mem IQ offers loads the highest free port, leaving pipe 0
 *  (the only store-commit pipe) to the drain. (Merge: the early miss wakeup needs SpecLoadWakeup's registered cancel,
 *  which ConfirmedLoadWake replaces here, so it is not built.)
 *  Fallbacks: drainSteer = false, memIQ = false (int-only DC), dispatchIssue = false. */
class WithBoomFastIssue(dispatchIssue: Boolean = true, intIQ: Boolean = true, memIQ: Boolean = true,
                        jmpFastWakeup: Boolean = true, drainSteer: Boolean = true, drainDepth: Int = 4)
  extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDispatchIssue   = dispatchIssue,
      dispatchIssueIntIQ    = intIQ,
      dispatchIssueMemIQ    = memIQ,
      enableJmpFastWakeup   = jmpFastWakeup,
      enableStoreDrainSteer = drainSteer,
      storeDrainSteerDepth  = drainDepth
    )))
    case other => other
  }
})

/** DispatchPack (decode): the decode->dispatch handoff charges capacity per uop, not per lane. rowPack: a decode group
 *  that fired only part of the fetch-buffer head row (the row was not dequeued) asserts rob.io.enq_partial_stall when
 *  it dispatches, so the ROB keeps its tail row open and the rest of that fetch-buffer row (the next decode group, in
 *  the following lanes) fills the same ROB row: one ROB row per fetch-buffer row. rankAdmit: lane w is ready when each
 *  IQ it uses has more free entries than the valid earlier lanes of its rename-2 group that use that IQ (was: w+1 free
 *  entries in every IQ); ports stay lane-aligned. No structure changes size. WithBoomDispatchPack(false, false)
 *  builds the parent. */
class WithBoomDispatchPack(rowPack: Boolean = true, rankAdmit: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRowPack   = rowPack,
      enableRankAdmit = rankAdmit
    )))
    case other => other
  }
})

/** ReplayWake (lsu): cheaper load re-fires; ordering checks, the forwarding data path and the dcache are unchanged.
 *  ldld: a younger load is not killed by an older overlapping load executing in s1 in the same cycle (the release
 *  search's `observed` backstop covers it, as for the opposite case). fwdWake: a load whose youngest matching older
 *  store has no data sleeps on it (no LDQ re-fire polling) until the data is written; fwdFirst: it then takes the LDQ
 *  re-fire select ahead of the oldest-first choice. (Merge: the STD-issue hint and the re-fire speculative wakeups
 *  need SpecLoadWakeup, which ConfirmedLoadWake replaces here, so they are not built.)
 *  Fallbacks: (ldld = false), (fwdWake = false), (fwdFirst = false). */
class WithBoomReplayWake(ldld: Boolean = true, fwdWake: Boolean = true, fwdFirst: Boolean = true)
  extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLdLdParallel = ldld,
      enableFwdWake      = fwdWake,
      fwdWakeFirst       = fwdFirst
    )))
    case other => other
  }
})


class WithSynchronousBoomTiles extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(crossingParams = tp.crossingParams.copy(
      crossingType = SynchronousCrossing()
    ))
    case other => other
  }
})

class WithAsynchronousBoomTiles extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(crossingParams = tp.crossingParams.copy(
      crossingType = AsynchronousCrossing()
    ))
    case other => other
  }
})

class WithRationalBoomTiles extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(crossingParams = tp.crossingParams.copy(
      crossingType = RationalCrossing()
    ))
    case other => other
  }
})

/**
 * 1-wide BOOM.
 */
class WithNSmallBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 4,
              decodeWidth = 1,
              numRobEntries = 32,
              issueParams = Seq(
                IssueParams(issueWidth=1, numEntries=8, iqType=IQT_MEM.litValue, dispatchWidth=1),
                IssueParams(issueWidth=1, numEntries=8, iqType=IQT_INT.litValue, dispatchWidth=1),
                IssueParams(issueWidth=1, numEntries=8, iqType=IQT_FP.litValue , dispatchWidth=1)),
              numIntPhysRegisters = 52,
              numFpPhysRegisters = 48,
              numLdqEntries = 8,
              numStqEntries = 8,
              maxBrCount = 8,
              numFetchBufferEntries = 8,
              ftq = FtqParameters(nEntries=16),
              nPerfCounters = 2,
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 64, nSets=64, nWays=4, nMSHRs=2, nTLBWays=8)
            ),
            icache = Some(
              ICacheParams(rowBits = 64, nSets=64, nWays=4, fetchBytes=2*4)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

/**
 * 2-wide BOOM.
 */
class WithNMediumBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 4,
              decodeWidth = 2,
              numRobEntries = 64,
              issueParams = Seq(
                IssueParams(issueWidth=1, numEntries=12, iqType=IQT_MEM.litValue, dispatchWidth=2),
                IssueParams(issueWidth=2, numEntries=20, iqType=IQT_INT.litValue, dispatchWidth=2),
                IssueParams(issueWidth=1, numEntries=16, iqType=IQT_FP.litValue , dispatchWidth=2)),
              numIntPhysRegisters = 80,
              numFpPhysRegisters = 64,
              numLdqEntries = 16,
              numStqEntries = 16,
              maxBrCount = 12,
              numFetchBufferEntries = 16,
              ftq = FtqParameters(nEntries=32),
              nPerfCounters = 6,
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 64, nSets=64, nWays=4, nMSHRs=2, nTLBWays=8)
            ),
            icache = Some(
              ICacheParams(rowBits = 64, nSets=64, nWays=4, fetchBytes=2*4)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)
// DOC include start: LargeBoomConfig
/**
 * 3-wide BOOM. Try to match the Cortex-A15.
 */
class WithNLargeBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 8,
              decodeWidth = 3,
              numRobEntries = 96,
              issueParams = Seq(
                IssueParams(issueWidth=1, numEntries=16, iqType=IQT_MEM.litValue, dispatchWidth=3),
                IssueParams(issueWidth=3, numEntries=32, iqType=IQT_INT.litValue, dispatchWidth=3),
                IssueParams(issueWidth=1, numEntries=24, iqType=IQT_FP.litValue , dispatchWidth=3)),
              numIntPhysRegisters = 100,
              numFpPhysRegisters = 96,
              numLdqEntries = 24,
              numStqEntries = 24,
              maxBrCount = 16,
              numFetchBufferEntries = 24,
              ftq = FtqParameters(nEntries=32),
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 128, nSets=64, nWays=8, nMSHRs=4, nTLBWays=16)
            ),
            icache = Some(
              ICacheParams(rowBits = 128, nSets=64, nWays=8, fetchBytes=4*4)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)
// DOC include end: LargeBoomConfig

/**
 * 4-wide BOOM.
 */
class WithNMegaBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 8,
              decodeWidth = 4,
              numRobEntries = 128,
              issueParams = Seq(
                IssueParams(issueWidth=2, numEntries=24, iqType=IQT_MEM.litValue, dispatchWidth=4),
                IssueParams(issueWidth=4, numEntries=40, iqType=IQT_INT.litValue, dispatchWidth=4),
                IssueParams(issueWidth=2, numEntries=32, iqType=IQT_FP.litValue , dispatchWidth=4)),
              numIntPhysRegisters = 128,
              numFpPhysRegisters = 128,
              numLdqEntries = 32,
              numStqEntries = 32,
              maxBrCount = 20,
              numFetchBufferEntries = 32,
              enablePrefetching = true,
              ftq = FtqParameters(nEntries=40),
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 128, nSets=64, nWays=8, nMSHRs=8, nTLBWays=32)
            ),
            icache = Some(
              ICacheParams(rowBits = 128, nSets=64, nWays=8, fetchBytes=4*4)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

// DTLBReach64 geometry is selected here, at the existing DCacheParams owner.
case object BoomDTLBReachKey extends Field[Boolean](false)
// IntRename180 selects capacity at the existing Mega BOOM core-parameter owner.
case object BoomIntRenameEntriesKey extends Field[Int](128)
// ICacheStreamFill selects the 2-beat 256-bit L1I refill (rowBits) at the existing ICacheParams owner.
case object BoomICacheStreamFillKey extends Field[Boolean](false)
// LSQRelief selects the LDQ size at the existing Mega BOOM core-parameter owner (OrderGuard2's 48 by default).
case object BoomLdqEntriesKey extends Field[Int](48)
// BranchTags32 selects the number of in-flight branch tags (maxBrCount) at the existing Mega BOOM owner (20 by default).
case object BoomBranchTagsKey extends Field[Int](20)
// Rob192 selects the ROB size at the existing Mega BOOM core-parameter owner (128 by default).
case object BoomRobEntriesKey extends Field[Int](128)

class WithNMegaBoomsBigCaches(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 16,                  // WideFetch32: 32 B fetch packets (was 8 = 16 B)
              decodeWidth = 4,
              numRobEntries = site(BoomRobEntriesKey), // Rob192 (ooo): 128 -> 192 (48 rows x 4) through WithBoomRob192
              issueParams = Seq(
                IssueParams(issueWidth=2, numEntries=24, iqType=IQT_MEM.litValue, dispatchWidth=4),
                IssueParams(issueWidth=4, numEntries=40, iqType=IQT_INT.litValue, dispatchWidth=4),
                IssueParams(issueWidth=2, numEntries=32, iqType=IQT_FP.litValue , dispatchWidth=4)),
              numIntPhysRegisters = site(BoomIntRenameEntriesKey),
              numFpPhysRegisters = 128,
              numLdqEntries = site(BoomLdqEntriesKey), // OrderGuard2 (lsu): 32 -> 48 (47 usable); LSQRelief (lsu): 48 -> 64 (WithBoomLSQRelief)
              numStqEntries = 64,               // OrderGuard2 (lsu): 32 -> 64 (63 usable)
              maxBrCount = site(BoomBranchTagsKey), // BranchTags32 (decode): 20 -> 32 in-flight branch tags (WithBoomBranchTags32)
              numFetchBufferEntries = 64,       // WideFetch32: 48 instructions of backlog at 16 free slots per enqueue (perf_opt 0: 48 -> 64; was 32)
              enablePrefetching = true,
              enableFastLoadUse = false,        // timing: disable spec load wakeup (incompatible with registered load writeback below)
              numDCacheBanks = 1,
              ftq = FtqParameters(nEntries=40),
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 256, nSets=64, nWays=8, nMSHRs=16,
                nTLBSets = 1,
                nTLBWays = if (site(BoomDTLBReachKey)) 64 else 32,
                nTLBBasePageSectors = if (site(BoomDTLBReachKey)) 1 else 4,
                nTLBSuperpages = if (site(BoomDTLBReachKey)) 32 else 4)
            ),
            icache = Some(
              // ICache64K8wPLRU: 128 sets = 64 KiB 8-way, index {VA[12], PA[11:6]} (was nSets=64)
              // WideFetch32: 32 B fetch = two 16 B banks of the 128-bit rows (was fetchBytes=4*4)
              // ICacheStreamFill: rowBits 128 -> 256 (a 64 B line in 2 refill beats, each writing both banks; WithBoomICacheStreamFill)
              ICacheParams(rowBits = if (site(BoomICacheStreamFillKey)) 256 else 128, nSets=128, nWays=8, fetchBytes=2*16)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

/**
 * 5-wide BOOM.
  */
class WithNGigaBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 8,
              decodeWidth = 5,
              numRobEntries = 130,
              issueParams = Seq(
                IssueParams(issueWidth=2, numEntries=24, iqType=IQT_MEM.litValue, dispatchWidth=5),
                IssueParams(issueWidth=5, numEntries=40, iqType=IQT_INT.litValue, dispatchWidth=5),
                IssueParams(issueWidth=2, numEntries=32, iqType=IQT_FP.litValue , dispatchWidth=5)),
              numIntPhysRegisters = 128,
              numFpPhysRegisters = 128,
              numLdqEntries = 32,
              numStqEntries = 32,
              maxBrCount = 20,
              numFetchBufferEntries = 35,
              enablePrefetching = true,
              numDCacheBanks = 1,
              ftq = FtqParameters(nEntries=40),
              fpu = Some(freechips.rocketchip.tile.FPUParams(sfmaLatency=4, dfmaLatency=4, divSqrt=true))
            ),
            dcache = Some(
              DCacheParams(rowBits = 128, nSets=64, nWays=8, nMSHRs=8, nTLBWays=32)
            ),
            icache = Some(
              ICacheParams(rowBits = 128, nSets=64, nWays=8, fetchBytes=4*4)
            ),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

class WithCloneBoomTiles(
  n: Int = 1,
  cloneTileId: Int = 0,
  location: HierarchicalLocation = InSubsystem,
  cloneLocation: HierarchicalLocation = InSubsystem
) extends Config((site, here, up) => {
  case TilesLocated(`location`) => {
    val prev = up(TilesLocated(location), site)
    val idOffset = up(NumTiles)
    val tileAttachParams = up(TilesLocated(cloneLocation)).find(_.tileParams.tileId == cloneTileId)
      .get.asInstanceOf[BoomTileAttachParams]
    require(tileAttachParams.tileParams.pmu.isEmpty, "BOOM PMU requires independently elaborated tiles; cloning is not supported")
    (0 until n).map { i =>
      CloneTileAttachParams(cloneTileId, tileAttachParams.copy(
        tileParams = tileAttachParams.tileParams.copy(tileId = i + idOffset)
      ))
    } ++ prev
  }
  case NumTiles => up(NumTiles) + n
})

/**
  * BOOM Configs for CS152 lab
  */
class WithNCS152BaselineBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        val coreWidth = 1                     // CS152: Change me (1 to 4)
        val memWidth = 1                      // CS152: Change me (1 or 2)
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 4,                   // CS152: Change me (4 or 8)
              numRobEntries = 4,                // CS152: Change me (2+)
              numIntPhysRegisters = 33,         // CS152: Change me (33+)
              numLdqEntries = 8,                // CS152: Change me (2+)
              numStqEntries = 8,                // CS152: Change me (2+)
              maxBrCount = 8,                   // CS152: Change me (2+)
              enableBranchPrediction = false,   // CS152: Change me
              numRasEntries = 0,                // CS152: Change me

              // DO NOT CHANGE BELOW
              enableBranchPrintf = true,
              decodeWidth = coreWidth,
              numFetchBufferEntries = coreWidth * 8,
              numDCacheBanks = memWidth,
              issueParams = Seq(
                IssueParams(issueWidth=memWidth,  numEntries=8,  iqType=IQT_MEM.litValue, dispatchWidth=coreWidth),
                IssueParams(issueWidth=coreWidth, numEntries=32, iqType=IQT_INT.litValue, dispatchWidth=coreWidth),
                IssueParams(issueWidth=1,         numEntries=4,  iqType=IQT_FP.litValue , dispatchWidth=coreWidth))
                // DO NOT CHANGE ABOVE
            ),
            dcache = Some(DCacheParams(
              rowBits=64,
              nSets=64, // CS152: Change me (must be pow2, 2-64)
              nWays=4,  // CS152: Change me (1-8)
              nMSHRs=2  // CS152: Change me (1+)
            )),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

class WithNCS152DefaultBooms(n: Int = 1) extends Config(
  new WithTAGELBPD ++ // Default to TAGE-L BPD
  new Config((site, here, up) => {
    case TilesLocated(InSubsystem) => {
      val prev = up(TilesLocated(InSubsystem), site)
      val idOffset = up(NumTiles)
      (0 until n).map { i =>
        val coreWidth = 3                     // CS152: Change me (1 to 4)
        val memWidth = 1                      // CS152: Change me (1 or 2)
        val nIssueSlots = 32                  // CS152: Change me (2+)
        BoomTileAttachParams(
          tileParams = BoomTileParams(
            core = BoomCoreParams(
              fetchWidth = 4,                   // CS152: Change me (4 or 8)
              numRobEntries = 96,               // CS152: Change me (2+)
              numIntPhysRegisters = 96,         // CS152: Change me (33+)
              numLdqEntries = 16,               // CS152: Change me (2+)
              numStqEntries = 16,               // CS152: Change me (2+)
              maxBrCount = 12,                  // CS152: Change me (2+)
              enableBranchPrediction = true,    // CS152: Change me
              numRasEntries = 16,               // CS152: Change me

              // DO NOT CHANGE BELOW
              enableBranchPrintf = true,
              decodeWidth = coreWidth,
              numFetchBufferEntries = coreWidth * 8,
              numDCacheBanks = memWidth,
              issueParams = Seq(
                IssueParams(issueWidth=memWidth,  numEntries=nIssueSlots, iqType=IQT_MEM.litValue, dispatchWidth=coreWidth),
                IssueParams(issueWidth=coreWidth, numEntries=nIssueSlots, iqType=IQT_INT.litValue, dispatchWidth=coreWidth),
                IssueParams(issueWidth=1,         numEntries=nIssueSlots, iqType=IQT_FP.litValue , dispatchWidth=coreWidth))
                // DO NOT CHANGE ABOVE
            ),
            dcache = Some(DCacheParams(
              rowBits=64,
              nSets=64, // CS152: Change me (must be pow2, 2-64)
              nWays=4,  // CS152: Change me (1-8)
              nMSHRs=2  // CS152: Change me (1+)
            )),
            tileId = i + idOffset
          ),
          crossingParams = RocketCrossingParams()
        )
      } ++ prev
    }
    case NumTiles => up(NumTiles) + n
  })
)

/**
  *  Branch prediction configs below
  */

class WithTAGELBPD extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      // WideFetch32: 8-slot banks (fetchWidth 16) need ~221 meta bits (TAGE 112, loop 80, BIM 16, uBTB 12, BTB 1)
      // Tage8RasCkpt: TAGE8 meta is 26 b/slot (allocate2, alt, alt_ctr, alt_pred): 8-slot banks need 317 bits
      // (TAGE 208, loop 80, BIM 16, uBTB 12, BTB 1), 4-slot banks 161; its longest table uses 100 history bits.
      // TageSC: +2 b/slot (sc_pred, sc_low): 8-slot banks need 333 bits (TAGE 224; 336 still holds them), 4-slot banks
      // 169 (the composer requires the sum to stay below bpdMaxMetaLength, so 176 there)
      // SlotWay8-TAGE: +12 b/slot (provider / alt / two allocation ways, 3 b each), loop predictor removed: 8-slot banks
      // need 349 bits (TAGE 320, BIM 16, uBTB 12, BTB 1), 4-slot banks 177 (184). Both also hold the flag-off meta.
      bpdMaxMetaLength = if (tp.tileParams.core.fetchWidth > 8) {
                           if (tp.tileParams.core.enableTage8) { if (tp.tileParams.core.enableSlotWayTage8) 352 else 336 } else 256 }
                         else { if (tp.tileParams.core.enableTage8) {
                           if (tp.tileParams.core.enableSlotWayTage8) 184 else if (tp.tileParams.core.enableTageSC) 176 else 168 }
                           else 120 },
      globalHistoryLength = if (tp.tileParams.core.enableTage8) 128 else 64,
      // TageSC: the corrector's L4 / L11 tables read BOOM's block-local history (LocalBranchPredictorBank, saved per FTQ
      // entry and restored on mispredict / repair updates): 256 sets x 11 bits per bank (was off: 1 bit, 0 sets)
      localHistoryLength = if (tp.tileParams.core.enableTageSC) 11 else 1,
      localHistoryNSets = if (tp.tileParams.core.enableTageSC) 256 else 0,
      branchPredictor = ((resp_in: BranchPredictionBankResponse, p: Parameters) => {
        // Tage8RasCkpt: read the final tile parameters (like enableCompactITTAGE below). TAGE8: 8 tables of 128 rows
        // (16,384 tagged entries, as the 6 stock tables), histories 2..100; BIM 2048 -> 1024 sets pays for the tags.
        val enableTage8 = p(TileKey).core.asInstanceOf[BoomCoreParams].enableTage8
        // TageSC: the statistical corrector in the TAGE8 bank (final tile parameters, as above)
        val enableTageSC = p(TileKey).core.asInstanceOf[BoomCoreParams].enableTageSC
        // SlotWay8-TAGE: the TAGE8 tables become 128 rows x 8 slot-tagged ways (same 16,384 entries, same histories),
        // tags +2 with the ITTAGE-form hash, and the loop predictor leaves the composition (final tile parameters)
        val enableSlotWay = enableTage8 && p(TileKey).core.asInstanceOf[BoomCoreParams].enableSlotWayTage8
        // TageWayVictim: the way tables' spread allocation victim (final tile parameters, as above)
        val wayVictim = enableSlotWay && p(TileKey).core.asInstanceOf[BoomCoreParams].enableTageWayVictim
        val loop = if (enableSlotWay) None else Some(Module(new LoopBranchPredictorBank()(p)))
        val tage = Module(new TageBranchPredictorBank(
          if (enableSlotWay) BoomTageParams(tableInfo = Seq((128,   2,  9), (128,   4,  9), (128,   7, 10), (128,  12, 10),
                                                            (128,  20, 11), (128,  34, 11), (128,  58, 12), (128, 100, 12)),
                                            tage8 = true, sc = enableTageSC, slotWays = 8, ittageTagHash = true,
                                            wayVictim = wayVictim)
          else if (enableTage8) BoomTageParams(tableInfo = Seq((128,   2,  7), (128,   4,  7), (128,   7,  8), (128,  12,  8),
                                                          (128,  20,  9), (128,  34,  9), (128,  58, 10), (128, 100, 10)),
                                          tage8 = true, sc = enableTageSC)
          else BoomTageParams())(p))
        val btb = Module(new BTBBranchPredictorBank()(p))
        val bim = Module(new BIMBranchPredictorBank(BoomBIMParams(nSets = if (enableTage8) 1024 else 2048))(p))
        val ubtb = Module(new FAMicroBTBBranchPredictorBank()(p))
        val preds: Seq[BranchPredictorBank] = loop.toSeq ++ Seq(tage, btb, ubtb, bim)
        preds.map(_.io := DontCare)

        ubtb.io.resp_in(0)  := resp_in
        bim.io.resp_in(0)   := ubtb.io.resp
        btb.io.resp_in(0)   := bim.io.resp
        tage.io.resp_in(0)  := btb.io.resp
        loop.foreach(_.io.resp_in(0) := tage.io.resp)
        val last_resp = loop.map(_.io.resp).getOrElse(tage.io.resp)

        // Read the final tile parameters so the feature can be disabled by a mixin.
        if (p(TileKey).core.asInstanceOf[BoomCoreParams].enableCompactITTAGE) {
          val indirect = Module(new IndirectTageBranchPredictorBank()(p))
          indirect.io := DontCare
          indirect.io.resp_in(0) := last_resp
          (preds :+ indirect, indirect.io.resp)
        } else {
          (preds, last_resp)
        }
      })
    )))
    case other => other
  }
})

class WithBoom2BPD extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdMaxMetaLength = 45,
      globalHistoryLength = 16,
      localHistoryLength = 1,
      localHistoryNSets = 0,
      branchPredictor = ((resp_in: BranchPredictionBankResponse, p: Parameters) => {
        // gshare is just variant of TAGE with 1 table
        val gshare = Module(new TageBranchPredictorBank(
          BoomTageParams(tableInfo = Seq((256, 16, 7)))
        )(p))
        val btb = Module(new BTBBranchPredictorBank()(p))
        val bim = Module(new BIMBranchPredictorBank()(p))
        val preds = Seq(bim, btb, gshare)
        preds.map(_.io := DontCare)

        bim.io.resp_in(0)  := resp_in
        btb.io.resp_in(0)  := bim.io.resp
        gshare.io.resp_in(0) := btb.io.resp
        (preds, gshare.io.resp)
      })
    )))
    case other => other
  }
})

class WithAlpha21264BPD extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdMaxMetaLength = 64,
      globalHistoryLength = 32,
      localHistoryLength = 32,
      localHistoryNSets = 128,
      branchPredictor = ((resp_in: BranchPredictionBankResponse, p: Parameters) => {
        val btb = Module(new BTBBranchPredictorBank()(p))
        val gbim = Module(new HBIMBranchPredictorBank()(p))
        val lbim = Module(new HBIMBranchPredictorBank(BoomHBIMParams(useLocal=true))(p))
        val tourney = Module(new TourneyBranchPredictorBank()(p))
        val preds = Seq(lbim, btb, gbim, tourney)
        preds.map(_.io := DontCare)

        gbim.io.resp_in(0) := resp_in
        lbim.io.resp_in(0) := resp_in
        tourney.io.resp_in(0) := gbim.io.resp
        tourney.io.resp_in(1) := lbim.io.resp
        btb.io.resp_in(0)  := tourney.io.resp

        (preds, btb.io.resp)
      })
    )))
    case other => other
  }
})


class WithSWBPD extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdMaxMetaLength = 1,
      globalHistoryLength = 32,
      localHistoryLength = 1,
      localHistoryNSets = 0,
      branchPredictor = ((resp_in: BranchPredictionBankResponse, p: Parameters) => {
        val sw = Module(new SwBranchPredictorBank()(p))

        sw.io.resp_in(0) := resp_in

        (Seq(sw), sw.io.resp)
      })
    )))
    case other => other
  }
})

// Keep the TAGE-L composition in its existing owner; this fragment only selects
// the independent indirect-target component, which contributes no FTQ metadata.
class WithBoomCompactITTAGE extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableCompactITTAGE = true
    )))
    case other => other
  }
})

class WithBoomFetchBufferForwarding extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFetchBufferForwarding = true
    )))
    case other => other
  }
})

class WithBoom64EntryUnsectoredITLB extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(
      icache = tp.tileParams.icache.map(_.copy(
        nTLBSets = 1,
        nTLBWays = 64,
        nTLBBasePageSectors = 1,
        nTLBSuperpages = 4))))
    case other => other
  }
})

// WideFetch32 (struct design, fetch): 8 B-grained global history for the 16 B predictor banks of a
// 32 B fetch packet. The fetch geometry itself is edited where it is already set: fetchWidth 16,
// numFetchBufferEntries 64 and ICache fetchBytes 32 in WithNMegaBoomsBigCaches, bpdMaxMetaLength 256
// (8-slot banks) in WithTAGELBPD. fineGHist = false A/Bs the history change.
class WithBoomWideFetch(fineGHist: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFineGHist = fineGHist
    )))
    case other => other
  }
})

// Selective SFB (struct design, decode): BOOM's short-forward-branch predication, with the parent's
// flow-through F4 kept (only packets whose SFB shadow reaches the next packet are held), a guard that
// keeps constant-return-code hammocks (li/c.li/lui a0 in the shadow) as normal branches, and a cap on
// the branch offset that keeps the 32 B shadow window the design was argued on under 32 B fetch.
class WithBoomSelectiveSFB(guardConstReturn: Boolean = true, maxOffsetBytes: Int = 32) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableSFBOpt        = true,
      sfbGuardConstReturn = guardConstReturn,
      sfbMaxOffsetBytes   = maxOffsetBytes
    )))
    case other => other
  }
})

// ICache64K8wPLRU (struct design, icache_itlb): tree-PLRU L1I replacement (victim: an invalid way,
// else the PLRU way; touched on every hit and fill). The 64 KiB capacity (128 sets x 8 ways x 64 B,
// virtual set index {VA[12], PA[11:6]}, physical tags) is set in WithNMegaBoomsBigCaches.
class WithBoomICache64KPLRU extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableICachePLRU = true
    )))
    case other => other
  }
})

// FastMulDiv-R4 (struct design, function_units): iterative divider with a zero-quotient early-out and a
// 1-entry divide issue latch, and a 2-stage multiplier whose pdst is announced on the MUL unit's
// slow-wakeup port in its first execute cycle (MUL-to-dependent issue 6 -> 3 cycles).
// perf_opt 0: divUnroll 2 -> 4 (radix-16, 4 quotient bits per cycle): leela's 9-12-bit-quotient divides
// still keep the divider busy 3-10% of cycles at radix-4.
class WithBoomFastMulDiv(divUnroll: Int = 4, divLatch: Boolean = true, fastMul: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFastIntDiv    = true,
      fastDivUnroll       = divUnroll,
      enableDivIssueLatch = divLatch,
      enableFastMul       = fastMul,
      imulLatency         = if (fastMul) 2 else tp.tileParams.core.imulLatency
    )))
    case other => other
  }
})

/** FastRecovery (struct design, ooo): both recovery paths made faster. (A) ExecuteRedirect: the two oldest conditional
 *  branches / JALRs in register read read their FTQ PC, entry and ghist on two extra FTQ read ports; in the execute cycle
 *  E the oldest mispredicting conditional candidate redirects fetch to its other direction (precomputed; the ALU compare
 *  only selects it); JALRs and branches not fired at E redirect at b1; anything else at the stock b2. The frontend gets
 *  its own b2 view. (B) FastFlushRestore: committed rename map + committed allocation list per register class; a ROB
 *  flush restores map/free list/busy table and snaps the ROB tail to its head in one cycle (no s_rollback walk).
 *  Merge: (A) is the same mechanism and code as ExecuteRedirect (DSE v2 iter 2), whose WithBoomExecuteRedirect owns
 *  enableEarlyRedirect / enableExecuteRedirect; this fragment sets only (B). Fallback: (fastFlush = false). */
class WithBoomFastRecovery(fastFlush: Boolean = true)
  extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFastFlushRestore = fastFlush
    )))
    case other => other
  }
})

/** LightFence (struct design, ooo): FENCE is neither unique nor flush-on-commit; the LSU orders it (an uncleared fence
 *  STQ entry kills every younger load's STQ search and holds every younger store; the fence clears once committed, at
 *  the STQ head, with dmem.ordered). AMOs stay unique (they execute alone, non-speculatively) but the uops held behind
 *  them at dispatch are no longer flushed and refetched. FENCE.I, SFENCE.VMA, LR/SC, CSRs and xRET are unchanged.
 *  nonUnique = false keeps FENCE unique and drops only its refetch; (enable = false) builds the parent. */
class WithBoomLightFence(enable: Boolean = true, nonUnique: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLightFence = enable, lightFenceNonUnique = nonUnique)))
    case other => other
  }
})

/** RelaxedAmoStore (struct design, ooo): AMOSWAP.W/D with rd = x0 and aq = rl = 0 (a relaxed atomic store; glibc's
 *  atomic_store_relaxed in _int_free) decodes as SW/SD rs2, 0(rs1): no ROB / STQ drain, no unique wait.
 *  WithBoomRelaxedAmoStore(false) builds the parent. */
class WithBoomRelaxedAmoStore(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRelaxedAmoStore = enable)))
    case other => other
  }
})

/** RetHold (struct design, ooo): a return (jalr, rd = x0, rs1 = x1 / x5) that is the youngest uop in rename-2 while
 *  decode is empty waits at dispatch up to `cycles` cycles for its successor packet. The jump unit then sees the
 *  successor's FTQ entry (next_val) and does not fire a false recovery on a correctly predicted return.
 *  WithBoomRetHold(0) builds the parent. */
class WithBoomRetHold(cycles: Int = 4) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      retHoldCycles = cycles)))
    case other => other
  }
})

/** SafeLoadPick (struct design, issue): the mem IQ's two AGU picks. Pick A is the oldest AGU request of any kind (age
 *  order kept on one port); pick B is the oldest other load not predicted to depend on an older store, else the oldest
 *  other request that is not such a dependent load behind an older store / AMO / fence request. The prediction: a
 *  load's LDQ bit no_jump, set at dispatch from a PC-indexed 2-bit counter table (the SSIT hash; +2 on an aliasing STQ
 *  search or a store-set sleep, -1 otherwise, 3 on an ordering failure, cleared with the SSIT) or the store-set wait.
 *  The picks are parallel prefixes over the slots and dispatch-cycle lanes. (enable = false) builds the parent. */
class WithBoomSafeLoadPick(enable: Boolean = true, entries: Int = 1024) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableSafeLoadPick = enable, safeLoadPickEntries = entries)))
    case other => other
  }
})

/** Tage8RasCkpt (struct design, branch_predictor): (A) TAGE8: 8 tagged tables of 128 rows x 8 slots (16,384 entries, as
 *  the 6 stock tables) with histories (2,4,7,12,20,34,58,100) on a 128-bit global history, two-entry allocation on a
 *  mispredict, alt-entry training when the provider is newly allocated, alt-on-new-allocation through a per-bank 4-bit
 *  counter, BIM 1024 sets. (B) RasCkpt: the top rasCkpt RAS entries are checkpointed per FTQ entry and all restored on
 *  every redirect; a mispredicted call also rewrites its own push. The TAGE8 tables, BIM size, history length (128) and
 *  meta length (336) are set where the parameters already live, in WithTAGELBPD, keyed on enableTage8.
 *  Fallbacks: (tage8 = false) = stock TAGE-L; (rasCkpt = 1) = the parent's top-only RAS repair. */
class WithBoomTage8RasCkpt(tage8: Boolean = true, rasCkpt: Int = 8) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTage8       = tage8,
      numRasCkptEntries = rasCkpt
    )))
    case other => other
  }
})

/** TageSC (struct design, branch_predictor): (A) a statistical corrector in each TAGE8 bank: six 64-row SRAM tables of
 *  6-bit signed counters (B0 bias, B1 bias x TAGE confidence, G6 / G16 on the bank's 6 / 16 youngest global-history
 *  bits, L4 / L11 on its 4 / 11-bit block-local history; a row holds (slot pair, TAGE prediction[, confidence]) entries)
 *  plus ten confidence-bias flop counters; S = sum(2c+1) overrides TAGE when it disagrees with |S| >= 3*theta/4
 *  (confident provider) or theta/4, theta from a per-bank adaptive threshold. Read at f1; the final bit is precomputed
 *  for every TAGE outcome and selected by the f2 (EarlyPredict) and f3 TAGE decisions; trained at commit through
 *  mirrored training copies. (B) BOOM's block-local history (256 x 11 b per bank) is switched on for it: those two
 *  parameters (and the meta length) stay in WithTAGELBPD, keyed on enableTageSC like Tage8RasCkpt's. (C) the global
 *  history takes one bit per ghistSubBankBytes = 4 B of a bank (WideFetch32: 8 B), still 128 bits long.
 *  Fallbacks: WithBoomTageSC(sc = false) (no corrector; the block-local history stays built) /
 *  (ghistSubBankBytes = 8) (WideFetch32's history granularity). */
class WithBoomTageSC(sc: Boolean = true, ghistSubBankBytes: Int = 4) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTageSC      = sc,
      ghistSubBankBytes = ghistSubBankBytes
    )))
    case other => other
  }
})

// SeamlessFetch (struct design, fetch): 32 B packets may continue into the next 64 B line (same page, next line
// must hit), and a drained partial fetch-buffer row is retired so the next packet starts at decode lane 0.
class WithBoomSeamlessFetch(lineCross: Boolean = true, fbRealign: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLineCrossFetch = lineCross,
      enableFBRealign      = fbRealign)))
    case other => other
  }
})

/** L0FetchCache (struct design, fetch): a virtually tagged L0 instruction store (2 arrays of even / odd 16 B banks x sets
 *  x ways, tag VA + privilege, true LRU; 4 KiB at 32 x 4) looked up with the L1I and filled from its responses. From
 *  every frontend restart until the first L0 miss, a hit enters F3 from s1 (s0 -> s1 -> f3) with the predictor's f2
 *  response; the f3-only parts arrive a cycle later: the predictor meta (FTQ late write, or patched in F3/F4), and a
 *  non-return JALR whose ITTAGE target differs redirects fetch then (loop-predictor flips are not applied). fence.i and
 *  sfence.vma flush it. Fallback: WithBoomL0Fetch(enable = false) builds the parent. */
class WithBoomL0Fetch(enable: Boolean = true, sets: Int = 32, ways: Int = 4) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableL0Fetch = enable,
      l0FetchSets   = sets,
      l0FetchWays   = ways)))
    case other => other
  }
})

// DTLBReach64: 64 independent base-page tags, 32 superpages, and refill-cycle retry readiness.
// Geometry is supplied to WithNMegaBoomsBigCaches instead of overriding its cache parameters.
class WithBoomDTLBReach(enable: Boolean = true, earlyRetry: Boolean = true) extends Config((site, here, up) => {
  case BoomDTLBReachKey => enable
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDTLBEarlyRetry = enable && earlyRetry)))
    case other => other
  }
})

// ConfirmedLoadWake: early unpoisoned tags; registered load data and mature wakeups are retained.
class WithBoomConfirmedLoadWake(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableConfirmedLoadWake = enable)))
    case other => other
  }
})

/** SpecHitWake-F (struct design, issue): speculative s1 load-hit wakeup with a per-PC hit filter. A first-try integer
 *  load whose 2-bit counter (hitPredEntries, PC-hashed, reset 2) predicts a hit announces its pdst at D-cache s1 (load
 *  issue + 3, from s1 flops) on a per-pipe wakeup port into the int / mem IQs. A speculation-safe slot (no stores, AMOs,
 *  SFB, CSR, fences, unique uops or FP destinations: the filter is applied at the announce compare) wakes with a "next"
 *  poison bit and may issue a cycle before the confirmed s2 wakeup, holding its slot for one cycle; the registered per-
 *  pipe miss (no s2 response for the announced load) kills it in register read and clears the operand, so it re-issues
 *  on the normal wakeup. One level of chained speculation (a speculative ALU uop's fast wakeup is "now"-poisoned); the
 *  rename busy table is cleared only by a survivor's register-read confirm. Needs ConfirmedLoadWake and no
 *  FastLoadUse. hitPredEntries = 0 announces every eligible load; (enable = false) builds the parent. */
class WithBoomSpecHitWake(enable: Boolean = true, hitPredEntries: Int = 256) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableSpecHitWake = enable, shwHitPredEntries = hitPredEntries)))
    case other => other
  }
})

// IntRename180: enough integer destinations for the existing 128-entry ROB and preselectors.
// Keep the assignment in WithNMegaBoomsBigCaches; disable restores its parent 128 entries.
class WithBoomIntRename180(enable: Boolean = true) extends Config((site, here, up) => {
  case BoomIntRenameEntriesKey => if (enable) 180 else 128
})

/** ICacheStreamFill (struct design, icache_itlb): a new L1I refill engine; array organization, set index, tags and the
 *  frontend interface are unchanged. A 64 B line arrives in 2 beats of 256 bits (rowBits 128 -> 256 through
 *  BoomICacheStreamFillKey in WithNMegaBoomsBigCaches; the TLWidthWidget on the 256-bit system bus is then a pass-through),
 *  each beat writing both banks of only its victim way, so s0 keeps fetching from the other ways during fills (a lookup
 *  that hits a way written in its s0 cycle replays). nFillBufs non-blocking fill buffers (TileLink sources 0..n-1): a
 *  demand miss takes any free buffer, a prefetch only while >= 2 are free, and a miss to a line a buffer already holds
 *  waits for it. nextLine: a demand Get for line X makes X+1 a prefetch candidate when it is in X's 4 KiB page, absent
 *  from the cache (the parity-split tag arrays already read set X+1) and in no buffer; the stream continues on the first
 *  response for its next line; prefetch fills do not touch the PLRU (LRU insertion). earlyRestart: an s2 lookup that
 *  misses the arrays but finds its bytes in the restart buffer (the beats of the fill being received) is answered from it.
 *  WithBoomICacheStreamFill(nFillBufs = 1) builds the parent (128-bit rows, one blocking refill). */
class WithBoomICacheStreamFill(nFillBufs: Int = 4, nextLine: Boolean = true, earlyRestart: Boolean = true)
  extends Config((site, here, up) => {
  case BoomICacheStreamFillKey => nFillBufs > 1
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      icacheFillBufs           = nFillBufs,
      enableICacheNextLinePF   = nextLine,
      enableICacheEarlyRestart = earlyRestart)))
    case other => other
  }
})

/** ICacheFillBypass (struct design, icache_itlb): L1I fills never stall fetch. The parity-split tag arrays are also read
 *  in a fill's completion cycle (1R1W; a lookup of the row being written takes the new tag in the written way), so
 *  io.req.ready stays high and no s0 fetch is dropped; the early restart matches the restart buffer at s2 (registered
 *  state, no first-beat exclusion) and, with dBypass, also takes the D beat arriving in that cycle for a fill buffer
 *  holding s2's line. Needs ICacheStreamFill with earlyRestart (silently off without it).
 *  Fallbacks: WithBoomICacheFillBypass(dBypass = false) (registered forward only) / (enable = false) (the parent). */
class WithBoomICacheFillBypass(enable: Boolean = true, dBypass: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableICacheFillBypass  = enable,
      enableICacheFillDBypass = enable && dBypass)))
    case other => other
  }
})

/** StoreDataPort-Split (struct design, function_units): one integer store-data unit (StoreDataExeUnit, 1 IRF read port,
 *  no writeback) on a third mem-IQ issue port after the two AGU ports. A split integer store sends its data half there
 *  (FU_STD: after its STA issued, or when its data is ready before its address); a store whose address and data are
 *  both ready still issues once as STAD on an AGU port. The unit writes the STQ data in the cycle an AGU-port STD would;
 *  the LSU clears the store's ROB busy bit one cycle later from the live STQ entry (the FP store-data protocol), so
 *  exactly one of the STA and STD clears fire. memWidth, the LSU / DTLB / D-cache pipes and all issueParams are
 *  unchanged. Fallback: WithBoomStoreDataPort(enable = false) builds the parent. */
class WithBoomStoreDataPort(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableStoreDataPort = enable)))
    case other => other
  }
})

/** SfbPort3 (struct design, function_units): SFB predicate setters (is_sfb_br) decode to FU_SFB, which only the int ALU
 *  unit on issue port `port` accepts (was FU_JMP: the jump unit's port 0, every ALU uop's first-choice port, so setters
 *  waited 2.5-3.5 cycles on xz while p3 was free). That unit becomes the source of the predicate fast wakeup, the
 *  predicate bypass and the predicate-RF write port (one each, as before); JAL / JALR / AUIPC stay on the jump unit.
 *  Needs SFB (enableSFBOpt). (enable = false) builds the parent. */
class WithBoomSfbPort(enable: Boolean = true, port: Int = 3) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableSfbPort = enable, sfbPort = port)))
    case other => other
  }
})

/** LSQRelief (struct design, lsu): (A) LDQ 48 -> 64 (63 usable) through BoomLdqEntriesKey in WithNMegaBoomsBigCaches.
 *  (B) storePair: when the committed store at stq_execute_head fires on pipe 0, the next STQ entry joins the same D-cache
 *  write if it is a committed plain store, both addresses are translated and cacheable, both lie in one aligned 8-byte
 *  word and the union of their byte masks is a naturally aligned 1/2/4/8-byte block; the response marks both succeeded.
 *  (C) drainPriority: while >= threshold STQ entries are valid (registered) and no store was nacked in the last
 *  nackCooldown cycles, an incoming load on pipe 0 leaves the D-cache slot to the store commit; it still translates and
 *  searches, forwards at s2 if it can, else re-fires by LDQ wakeup on pipe 1.
 *  perf_opt 0: threshold 48 -> 56. A yielded load that does not forward re-fires only in a cycle with no incoming op on
 *  pipe 1 (16% of exchange2's cycles), so it waits ~24 cycles: at 48, yielded loads blocked the ROB head in 8.5% of
 *  exchange2 c10's cycles (0.6% before) while its STQ never filled. At 56 half as many yields (a quarter on perlbench
 *  c5) keep the STQ full in < 0.2% of cycles (drain replay of the c10 / perlbench c5 traces).
 *  Fallbacks: WithBoomLSQRelief(ldq = 48) / (storePair = false) / (drainPriority = false). */
class WithBoomLSQRelief(ldq: Int = 64, storePair: Boolean = true, drainPriority: Boolean = true, threshold: Int = 56,
                        nackCooldown: Int = 8) extends Config((site, here, up) => {
  case BoomLdqEntriesKey => ldq
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableStorePair        = storePair,
      enableDrainPriority    = drainPriority,
      drainPriorityThreshold = threshold,
      drainNackCooldown      = nackCooldown)))
    case other => other
  }
})

/** RefireSlot (struct design, lsu): LDQ re-fires (wakeups) and DTLB retries use only LSU pipe memWidth-1 and rank below
 *  every incoming op, so while the mem IQ issues two ops a cycle an old load that must re-fire waits until the IQ runs
 *  dry (perlbench / exchange2: 4-6% of cycles). When the LSU's registered re-fire (or retry) select is among the `depth`
 *  oldest LDQ entries, is ready, has not had a hold yet and was not nacked, and pipe memWidth-1 has an incoming op, the
 *  LSU raises a registered one-cycle refire_hold; the core then gives the mem IQ's AGU port memWidth-1 fu_types 0 for
 *  that cycle (as pause_mem), so that pipe has no incoming op two cycles later and lsu_sched fires the re-fire there.
 *  (depth = 1) holds only for the LDQ head; (enable = false) builds the parent. */
class WithBoomRefireSlot(enable: Boolean = true, depth: Int = 8) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRefireSlot = enable, refireSlotDepth = depth)))
    case other => other
  }
})

/** DTLBMissQueue (struct design, dcache_dtlb): a non-blocking L1 DTLB with the one walker. Every genuine DTLB miss (a
 *  lookup that hits no entry and is not covered by this cycle's refill) from any pipe merges into a pending entry for its
 *  VPN or allocates one of `entries` (at most one allocation per cycle); the queue feeds the PTW requestor port oldest
 *  first, one walk in flight, the next request one cycle after each response. A refill also completes queued entries
 *  it covers (superpages). Each LDQ/STQ entry with a virtual address waits on its pending entry (or, when the queue was
 *  full, on any completion) and becomes a retry candidate only then; the RegNext(miss_rdy) retry gate is dropped.
 *  refillBypass: in the refill cycle a lookup of the refilling translation hits on the refill data, and the oldest load
 *  waiting on the in-flight entry retries in that cycle. WithBoomDTLBMissQueue(entries = 0) builds the parent. */
class WithBoomDTLBMissQueue(entries: Int = 4, refillBypass: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      dtlbMissQueueEntries   = entries,
      enableDTLBRefillBypass = refillBypass && entries > 0)))
    case other => other
  }
})

/** FastInstall-R (struct design, dcache_dtlb): a clean-victim plain-load / L1DStreamFill refill writes each grant beat
 *  into the data array as it arrives (fast beats win the refill port over line-buffer commits) and writes its tag in the
 *  first s_drain_rpq_loads cycle; its MSHR's block_hit is then masked, so the line hits ~3 cycles after its grant
 *  (parent: 12-16). Probes are not held off; a line with a written beat is never parked. (enable = false) builds the
 *  parent. */
class WithBoomFastInstall(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFastInstall = enable)))
    case other => other
  }
})

/** L1DStreamFill (struct design, dcache_dtlb): a confirmed-stream engine in the L1D prefetcher whose prefetches are
 *  filled into the cache at grant time, like a demand refill with an empty RPQ (meta read, victim writeback, data
 *  commit, meta write, GrantAck), so later loads to the line are ordinary hits. A per-line "prefetched" mark (512 bits)
 *  is set by such a fill and cleared by the first demand load hit on the line (a P-hit, which trains the stream like a
 *  miss) or by any other metadata write (unused). Streams: `entries`, fully associative by 4 KiB physical page,
 *  StreamAhead's confirm / continue / page-move rules; distance nearDistance at conf 2 and maxDistance at conf 3
 *  (conservative: max / 2 at conf 3); one fill request register ahead of the next-line slot, held while fewer than
 *  minFreeMshrs MSHRs are free and dropped on a fence; an accuracy throttle every `epoch` used + unused outcomes.
 *  Needs enablePrefetching; (enable = false) builds the parent. */
class WithBoomL1DStreamFill(enable: Boolean = true, entries: Int = 8, nearDistance: Int = 1, maxDistance: Int = 4,
  window: Int = 4, minFreeMshrs: Int = 4, epoch: Int = 64) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableL1DStreamFill   = enable,
      l1dStreamEntries      = entries,
      l1dStreamNearDistance = nearDistance,
      l1dStreamMaxDistance  = maxDistance,
      l1dStreamWindow       = window,
      l1dStreamMinFreeMshrs = minFreeMshrs,
      l1dStreamEpoch        = epoch)))
    case other => other
  }
})

/** StreamFillPort (struct design, dcache_dtlb): L1DStreamFill's confirmed-stream fills probe a private third copy of the
 *  L1D tags (P0 read, P1 compare, P2 MSHR request) and enter the MSHR file through a lowest-priority input, granted only
 *  in cycles in which no s2 lane can allocate an MSHR (a register-only test), instead of waiting for a metaReadArb cycle
 *  with no LSU request. The next-line slot is unchanged (metaReadArb.in(5)). Requires WithBoomL1DStreamFill (and the
 *  L1D prefetcher). (enable = false) builds the parent. */
class WithBoomStreamFillPort(enable: Boolean = true, retries: Int = 16) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableStreamFillPort = enable, streamFillPortRetries = retries)))
    case other => other
  }
})

/** BranchTags32 (struct design, decode): n in-flight branch tags (maxBrCount 20 -> n). A tag is held by every non-SFB
 *  conditional branch and every JALR from decode to resolution; with all tags held, decode stalls at the next such
 *  branch. maxBrCount stays set where it lives, in WithNMegaBoomsBigCaches, through BoomBranchTagsKey; it sizes the
 *  rename map / free-list branch snapshots and every uop's br_mask (brTagSz stays 5 bits). No logic changes.
 *  WithBoomBranchTags32(n = 20) builds the parent. */
class WithBoomBranchTags32(n: Int = 32) extends Config((site, here, up) => {
  case BoomBranchTagsKey => n
})

/** Rob192 (struct design, ooo): the reorder buffer grows 128 -> n entries (n / coreWidth rows of coreWidth banks).
 *  The one window limit of the parent: at 128 its integer PRF and LDQ still have room when the ROB fills. No logic
 *  change: the ROB, its row pointers (WrapInc/WrapDec take the non-power-of-2 path), ExecuteRedirect's IsOlder
 *  compares and FastFlushRestore's squash loop are parameterised by numRobEntries/numRobRows/robAddrSz.
 *  WithBoomRob192(128) builds the parent. */
class WithBoomRob192(n: Int = 192) extends Config((site, here, up) => {
  case BoomRobEntriesKey => n
})

// ---------------------
// Timing fragments (timing_guide): each one shortens a critical path of the MegaBoomMGBigCacheConfig lineage. Put them
// LEFT of every fragment they override (they map over the tiles and win over the fragments to their right).
// ---------------------

/** TimingFrontend (timing): no same-cycle F3 -> decode path and no predictor SRAM -> f2 TAGE override -> s0 path.
 *  fbForward = false: F4 is a registered queue and the fetch buffer no longer forwards an enqueuing packet to decode in
 *  its enqueue cycle (the stock F3 -> F4 -> FB -> decode stages). With forwarding, the predictor's TAGE f2 decision (L0
 *  path), F3 predecode / redirect, F4's SFB check, the FB forward mux, decode, the branch-mask allocator and the FB tail,
 *  rename and FTQ read-port registers formed one ~28 ns path. SeamlessFetch's FB realign drains a row only on the
 *  forwarding path, so it is off with it (HasBoomCoreParameters.enableFBRealign).
 *  tageAtF2 = false: EarlyPredict's f2 TAGE override is off (BTB + BIM at f1 and the early RAS stay). With it, the TAGE
 *  SRAM read, tag compare, provider chain and SC select fed the f2 redirect (target select, 40-bit next-PC compare,
 *  128-bit ghist update and compare) into s0's PC / ghist muxes and the I-cache / BTB / BIM SRAM addresses in one cycle;
 *  without it the f2 direction is the registered BIM's and TAGE overrides at f3.
 *  The L0 fetch path is built only when its packets get TAGE's directions (HasBoomFrontendParameters.l0FetchOn): through
 *  that f2 view (tageAtF2), whose TAGE SRAM -> F3 -> F4 / F3 redirect -> s0 path it then rebuilds, or through
 *  L0RegEntry (WithBoomL0RegEntry: registered f1 entry into F3, TAGE's f2 decision only checks it into registers).
 *  Cost: 2 cycles (fbForward) from a frontend restart to decode; 1 more fetch bubble (f3 instead of f2 redirect) when
 *  TAGE overrides the BIM direction. WithBoomTimingFrontend(fbForward = true, tageAtF2 = true) builds the parent. */
class WithBoomTimingFrontend(fbForward: Boolean = false, tageAtF2: Boolean = false)
  extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFetchBufferForwarding = fbForward,
      enableFBRealign             = fbForward && tp.tileParams.core.enableFBRealign,
      bpdTageAtF2                 = tageAtF2)))
    case other => other
  }
})

/** TimingTileCrossing (timing): the tile <-> system-bus crossing goes back to registered 2-entry queues (the stock
 *  SynchronousCrossing(BufferParams.default)) in place of LowLatencyMissPath's flow queues. Through the flow queues the
 *  L1D MSHR allocation (Acquire in the allocation cycle), the sbus crossbar, the zero-latency TLBusTracer control
 *  registers on the sbus (A -> D in the same cycle), the D queue, the MSHR early restart / late drain, the flow response
 *  queue and the LSU's load wakeup formed one ~28 ns path into the issue queues; the flow D queue alone put the L2's D
 *  channel in front of the D-cache -> wakeup path. Registered queues cut it at the tile boundary both ways.
 *  Cost: 1 cycle each way on every L1I / L1D miss, prefetch and MMIO access.
 *  Must sit LEFT of chipyard.config.WithBoomLowLatencyMissPath (it overrides that fragment's crossingType; its MSHR
 *  flags and L2 outer buffers stay). WithBoomTimingTileCrossing(BufferParams(2, true, false)) builds the parent. */
class WithBoomTimingTileCrossing(
  buffer: freechips.rocketchip.diplomacy.BufferParams = freechips.rocketchip.diplomacy.BufferParams.default
) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(crossingParams = tp.crossingParams.copy(
      crossingType = SynchronousCrossing(buffer)))
    case other => other
  }
})

/** TimingRespWake (timing): the LSU's confirmed load wakeup of a D-cache response is formed from the response's own uop
 *  (pdst, register type, uses_* bits, branch mask) instead of the LDQ entry its ldq_idx selects; a store-forward still
 *  wakes from its (registered-index) LDQ entry. The 64-entry LDQ uop mux, which sat between every D-cache response (hit,
 *  MSHR early restart / late drain through the flow response queue) and the int / mem issue-queue wakeup compares,
 *  leaves that path. Same wakeups (the D-cache keeps the mask current and already drops killed and exception responses);
 *  no IPC cost. WithBoomTimingRespWake(false) builds the parent. */
class WithBoomTimingRespWake(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingRespWake = enable)))
    case other => other
  }
})

/** TageF3FromF2 (timing): TAGE's f3 directions are its f2 decision (the f2 block EarlyPredict / L0RegEntry build: the
 *  same provider / alt-on-weak / SC rule on the s2 table outputs) registered, in place of the same decision recomputed at
 *  f3 from the registered table outputs. The f3 recomputation (8 tables, use_alt_on_na, SC select) sat in front of F3's
 *  predecode / redirect / global-history chain into s0 (~3.5 ns of the ~18 ns F3 -> s0 path); the f3 meta (provider,
 *  alt, SC bits) is still computed at f3 and trains as before. The two differ only when use_alt_on_na changes in between.
 */
class WithBoomTimingTageF3FromF2(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdTageF3FromF2 = enable)))
    case other => other
  }
})

/** F3RedirectReg (timing): the F3 redirect (the F3 prediction disagrees with the packet in s2 / s1) is decided in F3 as
 *  before but registered, and steers s0 the cycle after, killing F3 (the packet that moved in behind the redirecting
 *  one), s2 and s1, as L0FetchCache's late JALR fix does. F3's 16-slot predecode / first-taken / global-history update
 *  and compare no longer feed the s0 next-PC mux, the I-cache index or the predictors' s0 / f1 registers (the ~18 ns
 *  F3 -> s0 path); an F3 redirect costs one more fetch bubble.
 */
class WithBoomTimingF3RedirectReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableF3RedirectReg = enable)))
    case other => other
  }
})

/** TimingRasReadF3 (timing): the RAS is read combinationally in F3 from ras_read_idx, the register that holds the F3
 *  packet's ghist.ras_idx, instead of a cycle early from Mux(f3.io.enq.fire, enqueued ras_idx, ras_read_idx) into
 *  registered reads with a same-cycle write bypass. Both return the array after all writes up to the previous cycle at
 *  that index (top and the 7 checkpointed entries below it), so predictions and checkpoints are unchanged. L0RegEntry
 *  makes f3.io.enq.fire late (TAGE's f2 decision -> l0_mis -> f4_ready -> F3 enqueue ready), and it selected the read
 *  index of the eight 32:1 x 39-bit reads (the design's worst path, TAGE SRAM -> io_read_ckpt_*_REG). The F3 read
 *  starts from a register, about 2 ns into F3, where only the return-target mux and the checkpoint enqueue use it.
 *  No IPC cost; the 8 x (bypass + 3 registers) x 39 bits of the registered read go away. (false) builds the parent. */
class WithBoomTimingRasReadF3(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRasReadF3 = enable)))
    case other => other
  }
})

/** TimingDivBusy (timing): with FastMulDiv-R4's DivIssueLatch, FU_DIV leaves the ALU unit's io.fu_types when a divide
 *  in E finds the divider busy, whether or not that divide is killed this cycle (the parent tested the latch-enqueue
 *  valid, which includes IsKilledByBranch on brupdate's b1 mispredict mask). The registered brinfos -> b1 mask ->
 *  kill -> FU_DIV path entered the int issue select's every port chain and reached its grants and the TMA issue
 *  counters (brinfos_*_valid -> tma_ctr_sfb_opt_events / issued_mul / issued_div). FU_DIV now comes from registers
 *  only. Cost: a divide killed in E while the divider is busy blocks divide issue one extra cycle. (false) builds the
 *  parent. */
class WithBoomTimingDivBusy(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDivBusyNoKill = enable)))
    case other => other
  }
})

/** TimingRedirectSplit (timing): ExecuteRedirect's redirect candidates (two E-cycle, one b1) and the stock b2 redirect
 *  each form their (target, global history) in their own RedirectCalc instance (redirect-calc.scala, the same
 *  mispredictRedirectLogic). Flattened into BoomCore, synthesis shared their 135-bit history shifters and target
 *  adders behind the redirect selects, so the E-cycle select (the ALU compare) ran through two to three shared
 *  shifters into the frontend's f1 ghist registers and through a shared adder into the FTQ; separate instances leave
 *  only the final select after the compare. The FTQ's TageSC cut of a flush-redirected entry (a 39-bit redirect_pc
 *  offset subtract into the rewritten entry) is made in the write-back cycle from the registered redirect PC / index.
 *  Same redirects, same FTQ contents; no IPC cost. (false) builds the parent. */
class WithBoomTimingRedirectSplit(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRedirectSplit = enable)))
    case other => other
  }
})

/** TimingDispatchKill (timing): ExecuteRedirect's E-cycle redirect (xr_fire, from the ALU compare) reaches dispatch
 *  through io.ifu.redirect_flush -> dis_hazards -> dis_stalls -> dis_fire, and with FastIssue the int / mem IQs' dispatch-
 *  cycle (DC) candidates sit at the end of the issue select chain behind dis_fire: ALU compare -> xr_fire -> dis_fire ->
 *  DC chain -> iss_valids -> the TMA issue counters' popcount / 64-bit add, the fast wakeups and register read.
 *  xr_fire stalls every lane at once (a hazard of the first valid lane, then the prefix), so dis_fire = (the fire with the
 *  other hazards) && !xr_fire for every consumer. The IQs get that early fire (dis_early_valids) and xr_fire
 *  (dis_late_kill) next to dis_uops: the DC candidates select on the early fire, and xr_fire kills their grants after the
 *  chain (a DC candidate only takes ports the slot scan left, and nothing follows it). Same dispatch, same grants (both
 *  asserted); no IPC cost. Needs a lane-w -> port-w dispatcher (Basic / RankAdmit). (false) builds the parent. */
class WithBoomTimingDispatchKill(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDisLateKill = enable)))
    case other => other
  }
})

/** TimingXrBranch (timing): ExecuteRedirect's E-cycle fire (xr_fire) takes a conditional branch's mispredict as its
 *  resolved direction against its predicted one ((pc_sel === PC_BRJMP) =/= uop.taken), the value the ALU's
 *  brinfo.mispredict has for a valid non-SFB conditional branch. The jump unit's brinfo.mispredict also carries the JALR
 *  target add (rs1 + imm) and its compare against the FTQ's next PC, which STA cannot tell apart: imm_sel -> JALR adder
 *  -> compare -> xr_fire -> dispatch / issue-queue DC candidates, issue-slot p*_now, dis_ready and the TMA issue
 *  counters (~4.5 ns of the ~13.2 ns path). Same redirects; no IPC cost. (false) builds the parent. */
class WithBoomTimingXrBranch(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableXrBranchOnly = enable)))
    case other => other
  }
})

/** TimingMshrRawHead (timing): an MSHR answers a load from the line buffer (drain, late drain) or from the grant beat
 *  (early restart) using its RPQ head before this cycle's branch kill / exception flush, its uop carrying the stored
 *  branch mask. The kill (registered brinfos -> b1 mask -> BranchKillableQueue deq.valid) gated the line-buffer read
 *  request, so it sat in front of the read arbiter, the line-buffer read, LoadGen, the response arbiter and the flow
 *  response queue into the LSU, the PTW (hella responses) and the issue-queue wakeups. A killed answer now goes out
 *  and is dropped by the D-cache's io.lsu.resp filter (the flow response queue passes the stored mask through; a
 *  queued one is dropped at enqueue). A killed head may hold the line-buffer port / response lane for one cycle;
 *  ~no IPC cost. (false) builds the parent. */
class WithBoomTimingMshrRawHead(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableMshrRawHead = enable)))
    case other => other
  }
})

/** TimingFwdRetryReg (timing): DTLBMissQueue's refill-bypass retry (the oldest load waiting on the in-flight PTQ entry
 *  retries in that entry's refill cycle) is chosen a cycle ahead: the PTW exports its next-cycle response (valid, VPN;
 *  resp_valid's next value, a leaf slot's grant), the DTLB matches it against the in-flight entry (ptq_inflight_done_next)
 *  and the LSU registers the choice with the candidate. The retry slot's LDQ index then selects from flops; the PTW
 *  response -> ptq_inflight_done -> fire_fwd_retry -> 64-entry LDQ reads (OrderGuard2 sleep shifter, block masks) ->
 *  DTLB request -> DTLB lookup -> STQ / LDQ / D-cache s1 chain (300 of the 500 worst paths) is gone. The load still
 *  retries in the refill cycle; when the chosen load is not retry-ready then, the slot idles that cycle instead of
 *  falling back to the oldest-first retry (rare). (false) builds the parent. */
class WithBoomTimingFwdRetryReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFwdRetryReg = enable)))
    case other => other
  }
})

/** TimingB1Kill (timing): brupdate.b1's resolve / mispredict masks are registered from the ALUs' E-cycle resolutions
 *  (the values the registered brinfos produced a cycle later: same masks, from a flop instead of after the valid /
 *  mispredict AND and the 4-way OR), and register read precomputes, per port, whether the next b1 kills the uop entering
 *  execute. The LSU's incoming request valid comes from those flops (register-read valid, FU_MEM, precomputed kill) in
 *  place of the AGU's IsKilledByBranch on the live b1 mask (brinfos -> b1 mask -> AGU kill -> LSU will_fire -> DTLB
 *  request -> DTLB lookup -> STQ tlb_wait / address chain). Same valid; no IPC cost. (false) builds the parent. */
class WithBoomTimingB1Kill(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableB1KillReg = enable)))
    case other => other
  }
})

/** TimingLsuXcpt (timing): the LSU's memory-ordering-failure report drops failing loads killed by this cycle's branch
 *  resolution per LDQ entry (each entry's registered br_mask against the b1 mask) before the age select, so the report's
 *  valid needs no kill check of the selected uop: the store search -> failed_loads -> 128-bit age select -> 64-entry
 *  uop mux -> IsOlder -> kill OR-reduce -> r_xcpt_valid chain (~13.2 ns from an s1 flop) loses its last ~1 ns. If the
 *  oldest failing load is killed, so are every younger failing load and the younger exception source: same reports.
 *  No IPC cost. (false) builds the parent. */
class WithBoomTimingLsuXcpt(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLsuXcptKill = enable)))
    case other => other
  }
})

/** TimingRespPort (timing): the D-cache gives an MSHR response a load-response lane only when that lane holds no s2
 *  request that may answer (s2_valid && a response-or-nack request: flops), instead of when the s2 request does not
 *  answer (cache_resp.valid: s2 hit / nack, which waits on the MSHR file's index / tag match and allocation readiness).
 *  The response mux select of every data / uop bit, and the MSHRs' backpressure, then come from flops (the s2 address ->
 *  MSHR match -> nack -> response select fanout -> LSU chain). Cost: an MSHR response waits a cycle when both lanes hold
 *  such a request and one of them misses or nacks. (false) builds the parent. */
class WithBoomTimingRespPort(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDcacheRespPort = enable)))
    case other => other
  }
})

/** TimingStldNack (timing): the LSU's s1 store-to-load forward search no longer waits on this cycle's D-cache nack (s2
 *  address -> MSHR index / tag match -> allocation readiness -> nack). An older overlapping load nacked this cycle
 *  still kills the searching load's D-cache access and keeps it unexecuted (short paths), but its forward is now
 *  dropped at writeback (a registered kill on wb_forward_valid) instead of by can_forward in s1, so the nack leaves the
 *  ForwardingAgeLogic -> STQ mux -> wait_st / fwd_wait cone. ldst_addr_matches is built without can_forward (a full
 *  byte-mask match always overlaps), and OrderGuard2's sleep update uses the address matches directly (its youngest
 *  match is a virtual store, which never forwards). Same behavior, no IPC cost. (false) builds the parent. */
class WithBoomTimingStldNack(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableStldNackWb = enable)))
    case other => other
  }
})

/** SlotWay8-TAGE (struct design, branch_predictor): every TAGE8 table becomes 128 rows x 8 slot-tagged ways per bank
 *  (TageWayTable: {valid, slot, tag, ctr} per way, u in the hi / lo arrays; same 16,384 entries, same 128-row SRAM
 *  depth and histories), tags +2 (9..12) with the ITTAGE-form hash, allocation into the row's lowest invalid / u == 0
 *  way, provider / alt / allocation ways in the meta (40 b per slot), and the loop predictor removed from the
 *  composition. The f2 way select is one-hot; TAGE8's rules, TageSC and EarlyPredict consume per-slot hit/ctr/u as
 *  before. The tables, the composition and bpdMaxMetaLength (352 / 184) are set in WithTAGELBPD, keyed on the flag.
 *  WithBoomSlotWayTAGE8(false) builds the parent's TAGE. */
class WithBoomSlotWayTAGE8(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableSlotWayTage8 = enable)))
    case other => other
  }
})

/** TageWayVictim (struct design, branch_predictor): a slot-way TAGE row's allocation victim is its lowest invalid
 *  way, else a u == 0 way with a weak counter (3 / 4), else any u == 0 way, each the first such way at or after a
 *  per-table LFSR start way (was: the lowest invalid / u == 0 way). (false) builds the parent bit for bit. */
class WithBoomTageWayVictim(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTageWayVictim = enable)))
    case other => other
  }
})

/** L0RegEntry (struct design, fetch): the L0 restart path enters F3 on the registered f1 prediction. An L0 packet's
 *  first F3 cycle takes the f2 response with its directions replaced by RegNext(f1) (targets and types are already f2's
 *  registered f1 copies), so F3's predecode / redirect / ghist logic for it starts at flops; TAGE's combinational f2
 *  decision (TAGE + SC) only checks those directions on the packet's conditional branches up to its first taken CFI,
 *  and a mismatch holds the packet in F3 one cycle for the full f3 response (the L0 block's refresh), so every packet
 *  leaves F3 with TAGE's directions. The check ends in registers (F3 / F4 queue controls, RAS push, prev-half, BTB
 *  corrections); the s0 select, the F2 block's F3-ready and the F3 redirect into s0 do not wait for it. With the
 *  registered F3 -> F4 -> FB pipeline (WithBoomTimingFrontend) an L0-resident restart reaches decode a cycle before
 *  an L1-path one. ways: the L0's associativity (4 -> 8 ways, 8 KiB). WithBoomL0RegEntry(false) builds the
 *  timing-edited parent (no L0 path without EarlyPredict's f2 view). */
class WithBoomL0RegEntry(enable: Boolean = true, ways: Int = 8) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableL0RegEntry = enable,
      l0FetchWays      = if (enable) ways else tp.tileParams.core.l0FetchWays)))
    case other => other
  }
})

/** ParallelWalk (struct design, memory_system): split-transaction data-side page walks. The PTW hands a walk's leaf-PTE
 *  read to one of `leafSlots` slots (own HellaCache port each) past its L2-TLB check and accepts the next request; a
 *  slot completes the walk (response with the walk's VPN, base-page L2-TLB refill) while the FSM is idle; a request
 *  whose VPN a slot still walks waits. The DTLB PTQ keeps up to 1 + leafSlots walks in flight and matches responses by
 *  VPN; the LSU hella port keeps 1 + leafSlots contexts (a context waiting on an L1D miss no longer blocks the next PTE
 *  read). Needs WithBoomDTLBMissQueue (PTQ) for the DTLB's concurrency. Fallbacks: leafSlots = 1 (2 walks), 0 (one). */
class WithBoomParallelWalk(leafSlots: Int = 2) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      nPTWLeafSlots = leafSlots)))
    case other => other
  }
})

/** TimingRobEmpty (timing): dispatch's wait for an empty pipeline (unique uops, disableOOO) reads a registered copy of
 *  the ROB's empty state, set when the ROB was empty and nothing was enqueued last cycle. That is conservative (a ROB
 *  that empties by commit is seen one cycle later) and drops the head-row valid mux (rob_head -> 48:1 rob_val read ->
 *  empty) from the dispatch-hazard -> dis_fire cone. io.empty itself (trace, free-list debug) stays exact. */
class WithBoomTimingRobEmpty(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRobEmptyReg = enable)))
    case other => other
  }
})

/** TimingRenameBypass (timing): the int / fp rename stages' output bypass of an older same-group allocation (prs*,
 *  prs*_busy, stale_pdst) and the predicate rename stage's SFB-branch bypass (ppred, ppred_busy) are gated by the
 *  rename-2 valids instead of dis_fire. A dispatching lane's older valid lanes all dispatch with it (the dispatch stalls
 *  are a prefix OR), so every dispatched uop is unchanged; only a stalled lane's (unused) output differs. The state
 *  updates (free list, map table, busy table, the rename-2 register bypass, the SFB busy table) keep dis_fire. Removes
 *  dis_fire (ROB / LSQ / IQ hazards, xr_fire) from the busy bits the IQs' dispatch-cycle candidates read. */
class WithBoomTimingRenameBypass(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRenBypassValid = enable)))
    case other => other
  }
})

/** TimingDispatchCand (timing): the int / mem IQs compute their dispatch logic (FastIssue's dispatch-cycle candidates
 *  and the collapse vacancies / insert positions of the dispatching uops) from the pre-hazard rename-2 valids, and each
 *  lane's dis_fire gates only the ends: the DC grants' iss_valids / dis_issued and the slot write (in_uop.valid). The
 *  dispatch stalls are a prefix OR, so the lanes that do not fire are a suffix: they never move an older lane's slot or
 *  take a port an older lane wanted, and the result equals the parent's. Generalizes TimingDispatchKill (xr_fire) to
 *  every dispatch hazard (ROB empty / ready, LSQ full, IQ ready, mispredict kills). */
class WithBoomTimingDispatchCand(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDisCand = enable)))
    case other => other
  }
})

/** TimingIssueMux1H (timing): each issue port's uop is a one-hot AND-OR of its grants (a port has at most one: from the
 *  slot scan, a store-data pick or a dispatch-cycle pick) instead of a priority chain of when blocks over every slot
 *  (44 mux levels in the int IQ). The issued uop feeds the fast wakeup to every IQ slot and the TMA issue counters. */
class WithBoomTimingIssueMux1H(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableIssueMux1H = enable)))
    case other => other
  }
})

/** TimingI2FBusy (timing): FU_I2F (int IQ port 0) is busy from a register: the I2F result queue was not empty or took
 *  an entry last cycle. Conservative (an I2F waits one more cycle after the queue drains); drops the queue's pointer
 *  compare from the front of the int IQ select scan (fu_types -> can_allocate of every slot). */
class WithBoomTimingI2FBusy(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableI2FBusyReg = enable)))
    case other => other
  }
})

/** TimingFrontendCones (timing): zero-IPC restructurings of the frontend's three critical cones (DSE v2 iter 27):
 *  - ghistNoFixup (TimingGHistNoFixup): F2's / F3's "successor matches" copies of the predicted global history into s2,
 *    the F3 enqueue and the L0 enqueue are dropped. With stall repair and the early RAS they are equal in every compared
 *    field, and current_saw_branch_not_taken is false in both (only a core redirect sets it, on the oldest packet), so
 *    they change nothing; they ran F3's predecode -> target / history compare -> 136-bit history mux into the F3
 *    queue's history bits.
 *  - f3CheckLate (TimingF3CheckLate): F3RedirectReg's successor compare (s2 / s1 vpc and history against F3's predicted
 *    target and history) runs the cycle after, on registered operands; the redirect and its kills act in the same cycle
 *    as before, and the BSRC_3 mark reaches the packet in F4. Needs ghistNoFixup and F3RedirectReg.
 *  - s0NextBank (TimingS0NextBank): the f2 fall-throughs are registered from s1 (no adder shared with f1's behind the s0
 *    select), and nextBank(s0_vpc) is muxed from per-source precomputed values for the predictors' bank-0 index and the
 *    L0's second-bank address (no incrementer behind the s0 select).
 *  - f1GhistLate (TimingF1GhistLate): the predictors' f1 view of bank 1's history (a shift by the pending length) is
 *    formed behind the f0 -> f1 register.
 *  - f1GhistOH (TimingF1GhistOH): the f1 history update, call / return bits and target select from the one-hot first
 *    redirect, with one shift level for the two-bank choice.
 *  - rasPushOH (TimingRasPushOH): the f1 and F3 RAS push addresses per slot from flops, one-hot selected.
 */
class WithBoomTimingFrontendCones(ghistNoFixup: Boolean = true, f3CheckLate: Boolean = true,
                                  s0NextBank: Boolean = true, f1GhistLate: Boolean = true,
                                  f1GhistOH: Boolean = true, rasPushOH: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingGHistNoFixup = ghistNoFixup,
      enableTimingF3CheckLate  = f3CheckLate,
      enableTimingS0NextBank   = s0NextBank,
      enableTimingF1GhistLate  = f1GhistLate,
      enableTimingF1GhistOH    = f1GhistOH,
      enableTimingRasPushOH    = rasPushOH)))
    case other => other
  }
})

/** TimingRpqHead (timing): each MSHR's replay queue keeps its head entry and the head's valid in registers, updated with
 *  the queue's own enqueue / dequeue / kill / flush / branch-mask rules (BranchKillableQueue headReg), so the line-buffer
 *  drain / late drain / early-restart request and answer start from flops instead of the deq_ptr-indexed 16-entry RPQ
 *  read (1.5 ns at the head of the MSHR answer -> line-buffer arbiter -> response arbiter -> flow respq -> D-cache
 *  response -> LSU -> IQ wakeup cone). Same values cycle for cycle: no IPC change. (false) builds the parent. */
class WithBoomTimingRpqHead(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableRpqHeadReg = enable)))
    case other => other
  }
})

/** TimingLcamReg (timing): the LSU's s1 search address (LDQ ordering search, STQ forwarding search) is registered at the
 *  end of the exe stage from the same choice (a store / STA retry / yielding load: the translated address, else the
 *  D-cache request's), instead of a mem-stage mux selected by the high-fanout fired_* flops with the release address
 *  as a third input; the release search compares its registered line address per LDQ entry on its own. The comparators
 *  then start from one flop per bit (~2 ns earlier). Same values whenever a search uses them: no IPC change. */
class WithBoomTimingLcamReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLcamReg = enable)))
    case other => other
  }
})

/** TimingWakeSel (timing): the registered LDQ wakeup / retry / refill-bypass selections exclude this cycle's re-fire
 *  candidates by their registered indices instead of block_load_mask's will_fire terms, and ReplayWake's store-data
 *  wake takes this cycle's STQ data writes from the incoming ops' can_fire (they always fire), so neither depends on
 *  the exe_req -> lsu_sched chain. An incoming load has no valid address yet and a retried load a virtual one, so the
 *  only change is that a candidate losing lsu_sched to an incoming op is re-picked a cycle later (~0 IPC). */
class WithBoomTimingWakeSel(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableWakeSelEarly = enable)))
    case other => other
  }
})

/** TimingXcptSearcher (timing): no age select of the failing loads behind the LDQ search. A non-AMO store whose search
 *  fails loads is reported itself (mini-exception: the ROB refetches from the uncommitted store, flushing the failing
 *  loads); load-load and AMO-store failures are registered per LDQ entry and the oldest live one is reported a cycle
 *  later (the older searcher commits >= 2 cycles after the search, so the failing load is still uncommitted); memory
 *  exceptions as before, winning a tie. Store-set training reads its failing load a cycle later. ~0 IPC (ordering
 *  failures are rare; a store-search failure refetches a few more instructions). */
class WithBoomTimingXcptSearcher(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableXcptSearcher = enable)))
    case other => other
  }
})

/** OPTIONAL fallback, NOT in the config by default: TimingRespQReg -- the MSHR response queue registered (the existing
 *  mshrFlowResp param = false). Cuts the whole MSHR answer -> LSU -> IQ cone at the respq flops (~-5 ns) but every
 *  MSHR-answered load (L1D primary / secondary miss) answers a cycle later: est. -0.4..-0.6% geomean IPC. */
class WithBoomTimingRespQReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      mshrFlowResp = !enable)))
    case other => other
  }
})

/** TimingIqCredit (timing): each collapsing IQ's dispatch credit (RegNext(num_available > w)) is computed by
 *  conservation: next cycle's free slots = free slots now + held speculative grants that confirm + slot grants that
 *  vacate - dispatching uops that enter (the collapse moves entries without creating or dropping one). The first two
 *  counts come from flops; only the per-port OR of "the grant vacates" and the four dispatch lanes are late, instead
 *  of a 40-input saturating popcount of every slot's will_be_available behind the select scan (the int IQ's worst
 *  internal path: scan -> grant -> will_be_valid -> collapse -> popcount -> ready_REG). Same credit as the parent. */
class WithBoomTimingIqCredit(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableIqCredit = enable)))
    case other => other
  }
})

/** TimingPrefixSelect (timing): each collapsing IQ assigns its ports with the same oldest-first rule as the serial
 *  per-candidate chain (slots in age order, then the dispatch-cycle candidates; each takes the first free port it can
 *  use in its order), computed in log depth. Fixed port order (int / FP IQs): port w is taken before candidate k iff an
 *  older candidate could use it and took no lower port, an exclusive prefix OR per port. The mem IQ's two AGU ports
 *  with the per-candidate steer order: each candidate maps the taken pair (T0, T1) to (T0 | a0 | a1 T1, T1 | b0 | b1 T0),
 *  closed under composition, so the pair before each candidate is a parallel prefix of those maps. The serial chain
 *  remains as a simulation-only assert reference. Same grants as the parent: no IPC change. */
class WithBoomTimingPrefixSelect(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enablePrefixSelect = enable)))
    case other => other
  }
})

/** TimingMshrFastArb (timing): the MSHR file's line-buffer read arbiter (16 MSHRs) and response arbiter (16 MSHRs + IO
 *  MSHRs) are FastPriorityArbiters: chisel3.util.Arbiter's function (lowest index wins, same readies, same idle output)
 *  with a log-depth grant and a one-hot data mux instead of a serial valid scan and a priority mux chain. Both sit on
 *  the MSHR answer -> line-buffer read -> response arbiter -> flow respq -> D-cache response -> LSU -> IQ wakeup cone. */
class WithBoomTimingMshrFastArb(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableMshrFastArb = enable)))
    case other => other
  }
})

/** TimingDivR4 (timing): FastMulDiv-R4's divider (4 quotient bits per cycle) did four restoring steps in series, each a
 *  65-bit subtraction whose sign picks the next step's input (divisor_reg -> 4 subtractors -> remainder_reg, 11.5 ns in
 *  DigitalTop). Each pair of steps is now one radix-4 digit: X - d, X - 2d and X - 3d side by side (3d registered with
 *  the divisor) and a one-hot select on their signs, so a cycle is two subtractions deep. Same quotient bits per cycle,
 *  same latency and bit-identical results; no IPC cost. (false) builds the parent. */
class WithBoomTimingDivR4(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingDivR4 = enable)))
    case other => other
  }
})

/** TimingLbPrivRead (timing): the MSHR line buffer (16 MSHRs x 2 rows x 256 bits; lb_32x256 was already a 1W1R flop
 *  array) as registers, and every MSHR reads its own two rows on a private 2:1 mux, always ready. The shared
 *  line-buffer read arbiter, its address mux, the 32:1 x 256-bit read mux and the rule that no read goes in a
 *  grant-beat write cycle are gone. That rule put the D channel (tile-crossing queue -> D-cache -> MSHR -> lb_write_arb
 *  fire -> lb read ready) in front of every line-buffer answer (resp valid -> resp_arb -> flow respq -> LSU -> IQ
 *  wakeup / LDQ succeeded, -2221 ps), and the read arbiter + 32:1 mux + LoadGen sat on the PTW's response data
 *  (sl_data / mem_resp_data, -2215 ps). An MSHR writes its rows only in s_refill_resp, where it never reads them, so no
 *  read meets a same-row write. No IPC cost (answers and line commits also go on in grant-beat cycles now). */
class WithBoomTimingLbPrivRead(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingLbPrivRead = enable)))
    case other => other
  }
})

/** TimingLdNackPrev (timing): in the LSU's s1 LD-LD search, a searcher is killed (s1_set_execute / D-cache s1 kill) for
 *  an older overlapping load that is pending or was nacked before (older_nacked_prev), no longer for one the D-cache
 *  nacks this cycle. That nack (s2 address -> MSHR index / tag match -> MSHR accept -> s2_nack -> io.lsu.nack) went
 *  through all 2 x 64 search terms into every LDQ entry's executed bit (-2220 ps). The searcher proceeds as beside an
 *  older load executing in s1 (ReplayWake's older_parallel): when the nacked load re-executes, its own search fails
 *  this one if the line was observed in between. Store forwarding is still stopped for it. ~0 IPC (a younger load
 *  that hits completes instead of re-executing; an extra ordering replay needs a release of the line in between). */
class WithBoomTimingLdNackPrev(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingLdNackPrev = enable)))
    case other => other
  }
})

/** TimingLsuDisEarly (timing): the LSU's dispatch loop advanced each slot's LDQ / STQ indices, live store mask and LFST
 *  view on the older slots' dis_fire, which is late through ExecuteRedirect's E-cycle fire (ALU compare -> xr_fire ->
 *  dis_fire): ALU -> 4-slot LFST / store-mask chain -> 128:1 LFST read -> 64-bit store-mask shift -> wait_st_valid of
 *  every LDQ entry (-2204 ps, ~30 endpoints). They now advance on the pre-stall valids (dis_uops_valid_early), as the
 *  queue-full check already does: dispatch fires a prefix, so a firing slot's views are unchanged, and dis_fire only
 *  enables each slot's own writes. The queue tails, the live store mask and the LFST keep dispatched chains. Same
 *  behavior, no IPC cost. (false) builds the parent. */
class WithBoomTimingLsuDisEarly(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingLsuDisEarly = enable)))
    case other => other
  }
})

/** TimingTlbWaitReg (timing): DTLBMissQueue's wait (exe_tlb_wait / _full and the PTQ entry, from the DTLB lookup ->
 *  miss -> PTQ merge / allocate chain across the pipes, 8.2 ns) was written into every LDQ / STQ entry in the lookup
 *  cycle (mem_cmd -> AGU -> LSU select -> DTLB -> stq_N tlb_wait, -2203 ps, ~22 endpoints). It is now registered and
 *  written a cycle later, with that cycle's completion / sfence applied as tlbWaiting does. In between, a missed load
 *  is already out of every selection (its p1 block mask) and a missed store is kept out of the STA retry selection
 *  while its registered wait holds (stq_tw_pend); an entry killed in between is invalid and not written. Same retry
 *  timing, no IPC cost. (false) builds the parent. */
class WithBoomTimingTlbWaitReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTlbWaitReg = enable)))
    case other => other
  }
})

/** TimingLsuAgeSel (timing): the LSU's registered age selections (LDQ wakeup, oldest-first retry, refill-bypass retry,
 *  STA retry) used AgePriorityEncoder, a 2n-deep priority-mux chain (~30 gate levels, 6.5 ns for the 64-entry LDQ in
 *  DigitalTop). agePE computes the same index (the lowest candidate at or above the head, else the lowest; n-1 with
 *  none) from log-depth prefix ORs and a one-hot encode. Same choices, no IPC cost. (false) builds the parent. */
class WithBoomTimingLsuAgeSel(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingLsuAgeSel = enable)))
    case other => other
  }
})

/** TimingFwdSelBlock (timing): with TimingFwdRetryReg / TimingWakeSel, the LDQ selections' block of the retry slot's
 *  entry decoded ldq_retry_idx = Mux(fire_fwd_retry, ldq_fwd_idx, ldq_retry_idx_q), so the high-fanout ldq_fwd_go flop
 *  (3.6 ns of buffering) led every candidate mask into the age selections (ldq_fwd_go -> ldq_fwd_idx, -2216 ps). Both
 *  registered retry candidates are now blocked (the oldest-first one also in a refill-bypass cycle, where it loses the
 *  slot and is picked a cycle later): ~0 IPC (once per completed walk with a waiting load). (false) builds the parent. */
class WithBoomTimingFwdSelBlock(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingFwdSelBlock = enable)))
    case other => other
  }
})

/** TimingPredWakeSlot (timing): the predicate rename stage's outgoing ppred_busy cleared on this cycle's SFB predicate
 *  wakeup (unbusy), which comes from the SFB port's issue (rename busy table -> int IQ dispatch-cycle grants ->
 *  iss_valids -> pred_wakeup, 8.3 ns) and then went through the predicate rename stage into the int IQ slots' ppred
 *  (-2218 ps). The int IQ slot already applies the same-cycle predicate wakeup to the uop it takes (issue-slot.scala,
 *  pred_wakeup_port against next_uop), so the bypass is dropped from the output (the busy table still clears on it).
 *  SFB shadows are ALU ops (int IQ only). Same ppred bits, no IPC cost. (false) builds the parent. */
class WithBoomTimingPredWakeSlot(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingPredWakeSlot = enable)))
    case other => other
  }
})

/** TimingUbtbOH (timing): the FA-uBTB's hit way is read as a one-hot AND-OR of the tag matches (no PriorityEncoder +
 *  16:1 index mux behind the 16-way CAM) and its target added as a carry select on s1_pc + 2w. A duplicate allocation
 *  (two ways matching one slot) ORs their fields: a wrong f1 guess, corrected by the BTB's f1 override, F3's predecode
 *  or the branch unit like any uBTB miss. ~0 IPC. (false) builds the parent. */
class WithBoomTimingUbtbOH(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingUbtbOH = enable)))
    case other => other
  }
})

/** TimingBtbWayTarget (timing): the BTB forms each way's f1 target (offset + s1_pc + 2w as a carry select, or the ebtb
 *  target) from its row read beside the tag compare; the hit way only selects it, instead of the selected offset going
 *  through a 40-bit adder after the compare. Same value. (false) builds the parent. */
class WithBoomTimingBtbWayTarget(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingBtbWayTarget = enable)))
    case other => other
  }
})

/** TimingRasPushLast (timing): EarlyPredict's early RAS takes the f1 call push (whose valid follows the late f1
 *  prediction) as each entry's last write select; the writes that win over it (F3 push / repairs, f2 push) give the
 *  entry an early hit and data. Same priority, same values. (false) builds the parent. */
class WithBoomTimingRasPushLast(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingRasPushLast = enable)))
    case other => other
  }
})

/** TimingS0F1Last (timing): f1's next PC and next bank enter the s0 select at the last frontend level, below only the
 *  sfence / core redirect, behind an early "f1 takes s0" select (the f1 condition with every later frontend source
 *  cleared). Same s0 values. (false) builds the parent. */
class WithBoomTimingS0F1Last(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingS0F1Last = enable)))
    case other => other
  }
})

/** TimingF2CheckEq (timing): F2's successor check (does s1 hold f2's next PC with f2's history?) from equalities formed
 *  on flops for every candidate first redirect (each slot's target / the f2 RAS read / the fall-through against s1_vpc,
 *  s2's history updated for that candidate against s1's), selected by the f2 first redirect as a one-hot: no priority
 *  encode -> target mux / history update -> 40- / 128-bit compare behind it. Same decision. (false) builds the parent. */
class WithBoomTimingF2CheckEq(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingF2CheckEq = enable)))
    case other => other
  }
})

/** TimingF3MaskFast (timing): F3's slot mask (instruction starts in the packet before its first taken CFI) from a
 *  redirect-free RVC boundary chain on flops plus a prefix OR of the starts' taken CFIs, instead of the serial
 *  slot-by-slot predecode -> redirect chain (~7 ns across 16 slots into F3's redirects, SFB shadow masks, branch mask,
 *  and F4's SFB conversion into the fetch buffer); F4's first SFB one-hot. Same values. (false) builds the parent. */
class WithBoomTimingF3MaskFast(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingF3MaskFast = enable)))
    case other => other
  }
})

/** TimingTageF2Fast (timing): TAGE's f2 direction (L0RegEntry's F3 check, TageF3FromF2's f3 direction) with the provider
 *  chosen last: each table's candidate final bit (alt-on-weak from the altpred below it, the corrector at its own
 *  confidence class) is formed beside the hits and the longest hit selects it, instead of the provider-counter chain ->
 *  confidence class -> 10:1 SC select. Same value. (false) builds the parent. */
class WithBoomTimingTageF2Fast(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTageF2Fast = enable)))
    case other => other
  }
})

/** TimingRasPushNoHold (timing, perf_opt 0): the F3 RAS call push follows F4's readiness without L0RegEntry's L0 hold
 *  (f4_enq_ready, as the F3 redirect already does), so TAGE's f2 check of an L0 packet's first F3 cycle (l0_mis: TAGE
 *  table -> provider select -> mismatch vs the registered f1 directions) no longer reaches every RAS and early-RAS
 *  entry through the push (the implement version's 271 worst paths, -2122 ps). A held packet pushes again next cycle
 *  from its f3 prediction (the same entry and address if its call is still its first CFI); a push its f3 prediction
 *  drops lands above the RAS top and is overwritten by the next push. ~0 IPC. (false) builds the implement version. */
class WithBoomTimingRasPushNoHold(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingRasPushNoHold = enable)))
    case other => other
  }
})

/** F4DecodeBypass (struct design, fetch): while the fetch buffer holds less than one row, the packet enqueued from the
 *  registered F4 also fills the head row's free lanes at decode (F3-computed one-hot ranks + the FB tail lane, a one-hot
 *  select from flops into a 2:1 mux at the decode input; packets whose SFB conversion reads F3 take the stored path).
 *  Restarts decode at E+3 (L0) / E+4 (L1) instead of E+4 / E+5. Needs WithBoomTimingFrontend(fbForward = false).
 *  WithBoomF4DecodeBypass(false) builds the parent. */
class WithBoomF4DecodeBypass(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFBDecodeBypass = enable)))
    case other => other
  }
})

/** TimingICacheCrossReg: reduce next-line hits and choose bank 0's way before the existing S1->S2 registers.
 *  The response crossing bit also includes the registered primary hit; no latency or fetch-policy change.
 *  Positive-latency TileLink edges use registered refill metadata, removing an unreachable same-cycle A-to-D bypass.
 *  WithBoomTimingICacheCrossReg(false) restores the parent's combinational S2 crossing logic. */
class WithBoomTimingICacheCrossReg(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingICacheCrossReg = enable)))
    case other => other
  }
})

/** TimingTageSelect: explicit prefix one-hot selects for the lowest matching way, longest provider and each
 *  provider's longest lower alternate. Keeps duplicate-way priority, no-hit defaults, SC and F2/F3 latency.
 *  WithBoomTimingTageSelect(false) restores the parent's priority muxes. */
class WithBoomTimingTageSelect(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTageSelect = enable)))
    case other => other
  }
})

/** TimingTageSC: same seven signed counters and thresholds, with one carry-propagate sum and no absolute-value mux. */
class WithBoomTimingTageSC(enable: Boolean = true, fuseThreshold: Boolean = true, prefixCarry: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTageSC = enable, enableTimingTageSCFused = enable && fuseThreshold,
      enableTimingTageSCPrefix = enable && fuseThreshold && prefixCarry)))
    case other => other
  }
})

/** TimingTageUpdateHash: calculate each table's update index/tag before its existing input register.
 *  Training masks, data, hash and row bypass all stay at S2; no update or prediction latency change. */
class WithBoomTimingTageUpdateHash(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTageUpdateHash = enable)))
    case other => other
  }
})

/** ITLB128x8: 128 base-page translations, 16 sets of 8 ways; four superpage entries stay unchanged. */
class WithBoomITLB128x8(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(
      icache = tp.tileParams.icache.map(_.copy(
        nTLBSets = if (enable) 16 else 1,
        nTLBWays = if (enable) 8 else 64,
        nTLBBasePageSectors = 1,
        nTLBSuperpages = 4))))
    case other => other
  }
})

/** TimingDivR4Select: select the final radix-4 digit data and quotient bit with two mux levels. */
class WithBoomTimingDivR4Select(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingDivR4Select = enable)))
    case other => other
  }
})

/** DivAlignNoTail: early word / +/-2 response; the iterative engine retains its original busy interval. */
class WithBoomDivAlignNoTail(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableDivAlignNoTail = enable)))
    case other => other
  }
})

/** BoundForwardRefire: preserve the LDQ / ROB identity of an existing store-data-wait refire reservation. */
class WithBoomBoundForwardRefire(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableBoundForwardRefire = enable)))
    case other => other
  }
})

/** MSHRRotate: choose another ready MSHR ahead of the next cycle, without a live allocation-fire dependency. */
class WithBoomMshrRotate(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableMshrRotate = enable)))
    case other => other
  }
})

// ---- DSE iter 34 timing pass: each flag is a separable, zero-or-low-IPC-cost critical-path cut ----

/** TimingL0MisFanout (frontend): TAGE's L0 check (l0_mis) no longer selects the F3 enqueue data or gates its enables. */
class WithBoomTimingL0MisFanout(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingL0MisFanout = enable)))
    case other => other
  }
})

/** TimingSfbLate (frontend): F4's SFB conversion takes the F3-dependent terms last (same choice). */
class WithBoomTimingSfbLate(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingSfbLate = enable)))
    case other => other
  }
})

/** TimingFbEnqSel (fetch buffer): enqueue positions from the packet mask, one-hot entry writes. */
class WithBoomTimingFbEnqSel(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingFbEnqSel = enable)))
    case other => other
  }
})

/** TimingTageBypCmp (tage): the table write-bypass row / tag equalities registered from the S1 hash. */
class WithBoomTimingTageBypCmp(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingTageBypCmp = enable)))
    case other => other
  }
})

/** TimingRasCallAddr (ftq): the RAS repair call address without the brupdate-indexed adder. */
class WithBoomTimingRasCallAddr(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingRasCallAddr = enable)))
    case other => other
  }
})

/** TimingXcptOH (lsu): the ordering-failure report as a registered one-hot, its LDQ uop read a cycle later. */
class WithBoomTimingXcptOH(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingXcptOH = enable)))
    case other => other
  }
})

/** TimingSsWaitLfst (lsu): a dispatching load's store-set wait without the next-live-store-mask shift. */
class WithBoomTimingSsWaitLfst(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingSsWaitLfst = enable)))
    case other => other
  }
})

/** TimingRawWake (lsu / dcache): the load-response wakeup formed before the D-cache response's b1 kill. */
class WithBoomTimingRawWake(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingRawWake = enable)))
    case other => other
  }
})

/** TimingBusyOH (rename): busy-table reads through one-hot prs decodes (no shift / 180:1 mux). */
class WithBoomTimingBusyOH(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingBusyOH = enable)))
    case other => other
  }
})

/** TimingFastWake (issue): the int IQ fast-wakeup valid formed beside the grant. */
class WithBoomTimingFastWake(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingFastWake = enable)))
    case other => other
  }
})

/** TimingSlotP3 (issue): int / mem IQ slots carry no p3 (FP-only operand); ppred woken per candidate. */
class WithBoomTimingSlotP3(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingSlotP3 = enable)))
    case other => other
  }
})

/** TimingIssFuMask (core): TMA issued-mul / div counter terms from the issue units' registered FU masks. */
class WithBoomTimingIssFuMask(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingIssFuMask = enable)))
    case other => other
  }
})

/** TimingStdWake (core): the int STD wakeup valid without the STD unit's dead branch-kill chain. */
class WithBoomTimingStdWake(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableTimingStdWake = enable)))
    case other => other
  }
})

// ---- DSE iter 34 struct designs ----

/** MulDivChain (struct design, function_units). (A) mulUse2: multiply-to-use 2 -- the product is a bypass source in E+1
 *  from the multiplier's first output register (it is computed in E), and the MUL's slow-wakeup port announces it from
 *  register read, so a dependent issues 2 cycles after the MUL instead of 3. (B) divNoBubble: the divider without
 *  control bubbles -- an early-out alignment also takes the always-zero first restoring step (no 1-bit tail cycle),
 *  the next divide enters in the cycle the response leaves, and a word divide by +/-2 frees the divider at its early
 *  answer. (false, false) builds the parent. */
class WithBoomMulDivChain(mulUse2: Boolean = true, divNoBubble: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableMulUse2     = mulUse2,
      enableDivNoBubble = divNoBubble)))
    case other => other
  }
})

/** WalkOverlap (struct design, dcache_dtlb): a finished PTW leaf slot completes (response + base-page L2-TLB refill) in
 *  any cycle the walker FSM can neither respond nor refill (s_ready; s_req / s_wait1 without an L2-TLB result or GPA
 *  fault; s_wait3 without the FSM's PTE response), not only in s_ready. The design's sizes are set where the chain
 *  already sets them: WithBoomParallelWalk(leafSlots = 3) and WithBoomTranslationReach(l2tlbWays = 8,
 *  pteCacheEntries = 64). (enable = false) builds the parent's grant. */
class WithBoomWalkOverlap(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      ptwEarlyGrant = enable)))
    case other => other
  }
})
