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
 *  target/type and the BIM the f1 direction (the FA-uBTB covers BTB misses); the f2 direction is the registered BIM's
 *  and TAGE overrides at f3. earlyRAS: BTB-predicted returns take their
 *  f1/f2 target from an early RAS copy at the stage's ghist.ras_idx; predicted calls push into it; every f3 RAS write
 *  (push, and the Tage8RasCkpt redirect repair of the checkpointed entries) is mirrored into it, and f1/f2 never write
 *  the f3 RAS.
 *  btbOffsetSz: BTB target offsets (13 -> 21 bits). It does not set branchPredictor, so it composes with any BPD mixin.
 *  WithBoomEarlyPredict(false, false, 13) builds the parent. */
class WithBoomEarlyPredict(btbAtF1: Boolean = true, earlyRAS: Boolean = true,
                           btbOffsetSz: Int = 21) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      bpdBtbAtF1 = btbAtF1,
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
 *  to 64, also set there).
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
              numRobEntries = 192,              // Rob192 (ooo): 128 -> 192 (48 rows x 4; WrapInc/WrapDec take the non-power-of-2 path)
              issueParams = Seq(
                IssueParams(issueWidth=2, numEntries=24, iqType=IQT_MEM.litValue, dispatchWidth=4),
                IssueParams(issueWidth=4, numEntries=40, iqType=IQT_INT.litValue, dispatchWidth=4),
                IssueParams(issueWidth=2, numEntries=32, iqType=IQT_FP.litValue , dispatchWidth=4)),
              numIntPhysRegisters = 180,        // IntRename180 (ooo): 128 -> 180
              numFpPhysRegisters = 128,
              numLdqEntries = 64,               // OrderGuard2 (lsu): 32 -> 48; LSQRelief (lsu): 48 -> 64 (63 usable)
              numStqEntries = 64,               // OrderGuard2 (lsu): 32 -> 64 (63 usable)
              maxBrCount = 32,                  // BranchTags32 (decode): 20 -> 32 in-flight branch tags (brTagSz stays 5 bits)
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
                nTLBWays = 64,                  // DTLBReach64: 64 independent base-page tags (was 32 x 4 sectors)
                nTLBBasePageSectors = 1,
                nTLBSuperpages = 32)            // DTLBReach64: 32 superpages (was 4)
            ),
            icache = Some(
              // ICache64K8wPLRU: 128 sets = 64 KiB 8-way, index {VA[12], PA[11:6]} (was nSets=64)
              // WideFetch32: 32 B fetch = two 16 B banks of the 128-bit rows (was fetchBytes=4*4)
              // ICacheStreamFill: rowBits 128 -> 256 (a 64 B line in 2 refill beats, each writing both banks)
              // ITLB128x8: 128 base-page translations in 16 sets of 8 ways, 4 superpage entries
              ICacheParams(rowBits = 256, nSets=128, nWays=8, fetchBytes=2*16,
                nTLBSets = 16, nTLBWays = 8, nTLBBasePageSectors = 1, nTLBSuperpages = 4)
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
      // WideFetch32: 8-slot banks (fetchWidth 16) need ~221 meta bits (TAGE 112, loop 80, BIM 16, uBTB 12, BTB 1).
      // WithBoomTage8RasCkpt raises this and globalHistoryLength; WithBoomTageSC sets the local history.
      bpdMaxMetaLength = if (tp.tileParams.core.fetchWidth > 8) 256 else 120,
      globalHistoryLength = 64,
      localHistoryLength = 1,
      localHistoryNSets = 0,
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

// Selective SFB (struct design, decode): BOOM's short-forward-branch predication (only packets whose SFB shadow
// reaches the next packet are held in F4), a guard that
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
      numRasCkptEntries = rasCkpt,
      // TAGE8 meta is 26 b/slot (allocate2, alt, alt_ctr, alt_pred): 8-slot banks need 317 bits (TAGE 208, loop 80, BIM 16,
      // uBTB 12, BTB 1), 4-slot banks 161. TageSC adds 2 b/slot (333 / 169); SlotWay8-TAGE adds 12 b/slot and drops the
      // loop predictor (349 / 177). The composer requires the sum to stay below bpdMaxMetaLength: 352 / 184 hold all three.
      bpdMaxMetaLength    = if (!tage8) tp.tileParams.core.bpdMaxMetaLength
                            else if (tp.tileParams.core.fetchWidth > 8) 352 else 184,
      // the longest TAGE8 table uses 100 history bits
      globalHistoryLength = if (tage8) 128 else tp.tileParams.core.globalHistoryLength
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
      ghistSubBankBytes = ghistSubBankBytes,
      // the corrector's L4 / L11 tables read BOOM's block-local history (LocalBranchPredictorBank, saved per FTQ entry and
      // restored on mispredict / repair updates): 256 sets x 11 bits per bank (WithTAGELBPD: 1 bit, 0 sets)
      localHistoryLength = if (sc) 11 else tp.tileParams.core.localHistoryLength,
      localHistoryNSets  = if (sc) 256 else tp.tileParams.core.localHistoryNSets
    )))
    case other => other
  }
})

// SeamlessFetch (struct design, fetch): 32 B packets may continue into the next 64 B line (same page, next line
// must hit).
class WithBoomSeamlessFetch(lineCross: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableLineCrossFetch = lineCross)))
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
// The geometry (64 base-page ways, 32 superpages) is set in WithNMegaBoomsBigCaches; this sets the early retry.
class WithBoomDTLBReach(enable: Boolean = true, earlyRetry: Boolean = true) extends Config((site, here, up) => {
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

/** ICacheStreamFill (struct design, icache_itlb): a new L1I refill engine; array organization, set index, tags and the
 *  frontend interface are unchanged. A 64 B line arrives in 2 beats of 256 bits (rowBits 128 -> 256, set in
 *  WithNMegaBoomsBigCaches; the TLWidthWidget on the 256-bit system bus is then a pass-through),
 *  each beat writing both banks of only its victim way, so s0 keeps fetching from the other ways during fills (a lookup
 *  that hits a way written in its s0 cycle replays). nFillBufs non-blocking fill buffers (TileLink sources 0..n-1): a
 *  demand miss takes any free buffer, a prefetch only while >= 2 are free, and a miss to a line a buffer already holds
 *  waits for it. nextLine: a demand Get for line X makes X+1 a prefetch candidate when it is in X's 4 KiB page, absent
 *  from the cache (the parity-split tag arrays already read set X+1) and in no buffer; the stream continues on the first
 *  response for its next line; prefetch fills do not touch the PLRU (LRU insertion). earlyRestart: an s2 lookup that
 *  misses the arrays but finds its bytes in the restart buffer (the beats of the fill being received) is answered from it.
 *  WithBoomICacheStreamFill(nFillBufs = 1) gives one blocking refill (the rows stay 256-bit). */
class WithBoomICacheStreamFill(nFillBufs: Int = 4, nextLine: Boolean = true, earlyRestart: Boolean = true)
  extends Config((site, here, up) => {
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

/** LSQRelief (struct design, lsu): (A) LDQ 48 -> 64 (63 usable), set in WithNMegaBoomsBigCaches.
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
 *  Fallbacks: WithBoomLSQRelief(storePair = false) / (drainPriority = false). */
class WithBoomLSQRelief(storePair: Boolean = true, drainPriority: Boolean = true, threshold: Int = 56,
                        nackCooldown: Int = 8) extends Config((site, here, up) => {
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

/** SlotWay8-TAGE (struct design, branch_predictor): every TAGE8 table becomes 128 rows x 8 slot-tagged ways per bank
 *  (TageWayTable: {valid, slot, tag, ctr} per way, u in the hi / lo arrays; same 16,384 entries, same 128-row SRAM
 *  depth and histories), tags +2 (9..12) with the ITTAGE-form hash, allocation into the row's lowest invalid / u == 0
 *  way, provider / alt / allocation ways in the meta (40 b per slot), and the loop predictor removed from the
 *  composition. The f2 way select is one-hot; TAGE8's rules, TageSC and EarlyPredict consume per-slot hit/ctr/u as
 *  before. The tables and the composition are set in WithTAGELBPD, keyed on the flag; bpdMaxMetaLength (352 / 184) in
 *  WithBoomTage8RasCkpt.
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
 *  registered F3 -> F4 -> FB pipeline an L0-resident restart reaches decode a cycle before
 *  an L1-path one. ways: the L0's associativity (4 -> 8 ways, 8 KiB). WithBoomL0RegEntry(false) builds the
 *  parent (no L0 path). */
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

/** F4DecodeBypass (struct design, fetch): while the fetch buffer holds less than one row, the packet enqueued from the
 *  registered F4 also fills the head row's free lanes at decode (F3-computed one-hot ranks + the FB tail lane, a one-hot
 *  select from flops into a 2:1 mux at the decode input; packets whose SFB conversion reads F3 take the stored path).
 *  Restarts decode at E+3 (L0) / E+4 (L1) instead of E+4 / E+5.
 *  WithBoomF4DecodeBypass(false) builds the parent. */
class WithBoomF4DecodeBypass(enable: Boolean = true) extends Config((site, here, up) => {
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site) map {
    case tp: BoomTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(core = tp.tileParams.core.copy(
      enableFBDecodeBypass = enable)))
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

/** WithMiracleGro: every BOOM v5 core optimization found by the MiracleGro design-space exploration (struct designs
 *  and parameter choices; the timing fixes are built unconditionally). Leaves out the TMA, counter and tracing
 *  fragments. The L2 / memory-system half is chipyard.config.WithMiracleGro. Put it LEFT of WithNMegaBoomsBigCaches
 *  (its fragments map over the tiles that builds); the fragments keep their order from MegaBoomMGBigCacheConfig
 *  (WithBoomL0RegEntry's 8-way L0 must stay left of WithBoomL0Fetch). */
class WithMiracleGro extends Config(
  new WithBoomMulDivChain ++                                            // MulDivChain (function_units): MUL-to-use 2 (E+1 product bypass, register-read wakeup); divider without tail / response gap; +/-2 shortcut frees the divider
  new WithBoomWalkOverlap ++                                            // WalkOverlap (dcache_dtlb): finished PTW leaf slots complete while the walker FSM is busy (sizes: ParallelWalk 3 slots, TranslationReach 8-way / PTE$ 64 below)
  new WithBoomMshrRotate ++                                             // struct: remove the stale registered allocation candidate bubble
  new WithBoomBoundForwardRefire ++                                     // struct: owned H+3 refire service, effective LDQ index registered
  new WithBoomDivAlignNoTail ++                                         // struct: early word / +/-2 response; iterative busy interval retained
  new WithBoomF4DecodeBypass ++                                         // F4DecodeBypass (fetch): registered F4 packet fills the FB head row's free lanes at decode
  new WithBoomRefireSlot ++                                             // RefireSlot (lsu): mem-IQ port-1 hold for old LDQ re-fires blocked by incoming ops
  new WithBoomSpecHitWake ++                                            // SpecHitWake-F (issue): s1 load-hit announce wakeup with a 256 x 2-bit per-PC hit filter, registered per-pipe cancel
  new WithBoomFastInstall ++                                            // FastInstall-R (dcache_dtlb): clean-victim refills written at beat time, tag after the last beat (hit at grant + ~3)
  new WithBoomStreamFillPort ++                                         // StreamFillPort (dcache_dtlb): stream fills probe a private L1D tag copy and take a lowest-priority MSHR input (no metaReadArb.in(5) wait)
  new WithBoomL1DStreamFill ++                                          // L1DStreamFill (dcache_dtlb): confirmed-stream L1D prefetch filled into the cache (P-hit trained, 8 streams, <= 4 lines ahead)
  new WithBoomLightFence ++                                             // LightFence (ooo): FENCE not unique / no refetch, no refetch after AMOs
  new WithBoomSafeLoadPick ++                                           // SafeLoadPick (issue): 2nd AGU pick = oldest ready load not predicted to depend on an older store
  new WithBoomRetHold ++                                                // RetHold (ooo): returns wait at dispatch for their successor packet (no false JALR recovery)
  new WithBoomRelaxedAmoStore ++                                        // RelaxedAmoStore (ooo): relaxed amoswap rd=x0 decodes as a plain store (no unique ROB drain)
  new WithBoomL0RegEntry ++                                             // L0RegEntry (fetch): L0 restart path enters F3 on registered f1 directions, TAGE-checked hold; 8-way L0
  new WithBoomParallelWalk(leafSlots = 3) ++                            // ParallelWalk (memory_system): PTW leaf slots, 1 + leafSlots walks / hella reads in flight (WalkOverlap: 2 -> 3)
  new WithBoomICacheFillBypass ++                                       // ICacheFillBypass (icache_itlb): 1R1W L1I tags (no fetch dropped at fill completion), s2-time early restart + D-beat bypass
  new WithBoomICacheStreamFill ++                                       // ICacheStreamFill (icache_itlb): 2-beat 256-bit L1I refill, 4 fill buffers, next-line PF, early restart
  new WithBoomConfirmedLoadWake ++                                      // ConfirmedLoadWake (issue)
  new WithBoomDTLBMissQueue ++                                          // DTLBMissQueue (dcache_dtlb): 4-entry DTLB miss queue + refill bypass
  new WithBoomDTLBReach ++                                              // DTLBReach64 (dcache_dtlb)
  new WithBoomFastRecovery ++                                           // FastRecovery (ooo): FastFlushRestore (its ExecuteRedirect half is WithBoomExecuteRedirect below)
  new WithBoomTageWayVictim ++                                          // TageWayVictim (branch_predictor): slot-way TAGE victim spread over weak / u == 0 ways from an LFSR start
  new WithBoomSlotWayTAGE8 ++                                           // SlotWay8-TAGE (branch_predictor): TAGE8 128 rows x 8 slot-tagged ways, no loop predictor
  new WithBoomTageSC ++                                                 // TageSC (branch_predictor): statistical corrector on TAGE8 + block-local history + 4 B ghist granularity
  new WithBoomTage8RasCkpt ++                                           // Tage8RasCkpt (branch_predictor)
  new WithBoomL0Fetch ++                                                // L0FetchCache (fetch): 4 KiB L0 instruction store, s1 -> f3 fetch path after restarts
  new WithBoomSeamlessFetch ++                                          // SeamlessFetch (fetch)
  new WithBoomWideFetch ++                                              // WideFetch32 (fetch)
  new WithBoomSelectiveSFB ++                                           // Selective SFB (decode)
  new WithBoomICache64KPLRU ++                                          // ICache64K8wPLRU (icache_itlb)
  new WithBoomSfbPort ++                                                // SfbPort3 (function_units): SFB predicate setters issue on int port 3 (predicate wakeup / bypass / write from it)
  new WithBoomStoreDataPort ++                                          // StoreDataPort-Split (function_units): store-data issue port for split stores' data halves
  new WithBoomFastMulDiv ++                                             // FastMulDiv-R4 (function_units)
  new WithBoomCompactITTAGE ++
  new WithBoomDispatchPack ++                                           // decode: DispatchPack (RowPack: one ROB row per fetch-buffer row; RankAdmit: rank-based IQ admission)
  new WithBoomReplayWake ++                                             // lsu: ReplayWake (same-cycle ld-ld pairs, store-data sleep; no STD-issue hint / re-fire spec wakeup without SpecLoadWakeup)
  new WithBoomFastIssue ++                                              // issue: FastIssue (dispatch-cycle issue, JMP fast wakeup, drain-aware load ports)
  new WithBoomExecuteRedirect ++                                        // ooo: ExecuteRedirect (E-cycle / b1 mispredict redirect)
  new WithBoomEarlyPredict ++                                           // branch_predictor: EarlyPredict (BTB+BIM at f1, TAGE at f2, early RAS)
  new WithBoomTranslationReach(l2tlbWays = 8, pteCacheEntries = 64) ++  // dcache_dtlb: TranslationReach (L2 TLB 2048 entries + 2 MiB section; WalkOverlap: 4 -> 8 ways, PTE cache 32 -> 64; L1 DTLB from WithBoomDTLBReach)
  new WithBoomLSQRelief ++                                              // lsu: LSQRelief (LDQ 64, store-pair commit, drain priority)
  new WithBoomOrderGuard2                                               // lsu: OrderGuard2 (untranslated-store guard, fast STA retry, store sets; LDQ/STQ 48/64 in WithNMegaBoomsBigCaches)
)
