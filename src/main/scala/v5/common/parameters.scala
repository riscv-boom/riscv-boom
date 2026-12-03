//******************************************************************************
// Copyright (c) 2015 - 2018, The Regents of the University of California (Regents).
// All Rights Reserved. See LICENSE and LICENSE.SiFive for license details.
//------------------------------------------------------------------------------

package boom.v5.common

import chisel3._
import chisel3.util._

import freechips.rocketchip.rocket._
import freechips.rocketchip.tile._
import freechips.rocketchip.util._
import freechips.rocketchip.subsystem.{MemoryPortParams}
import org.chipsalliance.cde.config.{Parameters, Field}
import freechips.rocketchip.devices.tilelink.{BootROMParams, CLINTParams, PLICParams}

import boom.v5.ifu._
import boom.v5.exu._
import boom.v5.lsu._

/**
 * Default BOOM core parameters
 */
case class BoomCoreParams(
// DOC include start: BOOM Parameters
  pgLevels: Int = 3,
  fetchWidth: Int = 1,
  decodeWidth: Int = 1,
  numRobEntries: Int = 64,
  issueParams: Seq[IssueParams] = Seq(
    IssueParams(issueWidth=1, numEntries=16, iqType=IQT_MEM.litValue, dispatchWidth=1),
    IssueParams(issueWidth=2, numEntries=16, iqType=IQT_INT.litValue, dispatchWidth=1),
    IssueParams(issueWidth=1, numEntries=16, iqType=IQT_FP.litValue , dispatchWidth=1)),
  numLdqEntries: Int = 16,
  numStqEntries: Int = 16,
  numIntPhysRegisters: Int = 96,
  numFpPhysRegisters: Int = 64,
  maxBrCount: Int = 4,
  numFetchBufferEntries: Int = 16,
  enableFetchBufferForwarding: Boolean = true,
  enableLineCrossFetch: Boolean = true,  // SeamlessFetch: 32 B packets may cross the 64 B line (same page, next line must hit)
  enableFBRealign: Boolean = true,       // SeamlessFetch: retire a drained partial FB row, next packet at decode lane 0
  enableFBDecodeBypass: Boolean = true, // F4DecodeBypass (fetch): the registered F4 packet fills the FB head row's free
                                         // lanes at decode (only without flow-F4 forwarding; WithBoomF4DecodeBypass)
  // L0FetchCache (fetch): a 4 KiB virtually tagged L0 instruction store looked up with the L1I; from a frontend restart
  // until its first miss, hits go s1 -> f3 (a 2-stage fetch path)
  enableL0Fetch: Boolean = true,
  l0FetchSets: Int = 32,                 // L0FetchCache: sets per array (two arrays: even and odd 16 B banks)
  l0FetchWays: Int = 4,                  // L0FetchCache: ways (true LRU)
  // L0RegEntry (fetch): an L0 packet's first F3 cycle uses the registered f1 directions; TAGE's f2 decision checks them
  // and holds the packet in F3 a cycle on a mismatch (WithBoomL0RegEntry; the L0 path needs it or bpdTageAtF2)
  enableL0RegEntry: Boolean = true,
  enableAgePriorityIssue: Boolean = true,
  enablePrefetching: Boolean = false,
  enableMshrRotate: Boolean = true, // State-only next allocation choice excludes the current MSHR when another is ready
  // L1DStreamFill (dcache_dtlb): a confirmed-stream L1D prefetcher whose lines are filled into the cache (with
  // enablePrefetching; the next-line slot stays as the fallback). WithBoomL1DStreamFill
  enableL1DStreamFill: Boolean = true,
  l1dStreamEntries: Int = 8,          // streams, fully associative by 4 KiB physical page
  l1dStreamNearDistance: Int = 1,     // lines ahead at conf 2 (aggressive mode)
  l1dStreamMaxDistance: Int = 4,      // lines ahead at conf 3 (aggressive; conservative: max / 2)
  l1dStreamWindow: Int = 4,           // line distance that continues or confirms a stream
  l1dStreamMinFreeMshrs: Int = 4,     // a fill waits while fewer MSHRs are free
  l1dStreamEpoch: Int = 64,           // used + unused outcomes per accuracy-throttle decision
  // StreamFillPort (dcache_dtlb): L1DStreamFill's confirmed-stream fills probe a private third copy of the L1D tags and
  // enter the MSHR file through a lowest-priority request input (needs enableL1DStreamFill). WithBoomStreamFillPort
  enableStreamFillPort: Boolean = true,
  streamFillPortRetries: Int = 16,    // refused / re-probe P2 cycles before a stream-fill candidate is dropped
  // LowLatencyMissPath (memory_system): shorter L1D miss path (BoomMSHR / BoomMSHRFile)
  mshrAcquireOnAlloc: Boolean = true,  // send the Acquire in the MSHR allocation cycle
  mshrEarlyRestart: Boolean = true,    // answer the RPQ-head load from the arriving grant beat
  mshrFlowResp: Boolean = true,        // flow MSHR response queue (no cycle when empty)
  mshrFastPrefetchHit: Boolean = true, // a demand load hitting a parked next-line prefetch drains from the line buffer
  enableFastInstall: Boolean = true,   // FastInstall-R (dcache_dtlb): a clean-victim load / stream-fill refill writes its
                                       // beats into the data array as they arrive and its tag after the last one
  enableDTLBEarlyRetry: Boolean = true, // DTLBReach64: announce readiness in the refill cycle
  // DTLBMissQueue (dcache_dtlb): non-blocking L1 DTLB misses (pending-translation queue in NBDTLB, one walker)
  dtlbMissQueueEntries: Int = 4,          // pending-translation queue entries (0 = the parent's one-miss-at-a-time DTLB)
  enableDTLBRefillBypass: Boolean = true, // a lookup in the refill cycle hits on the refilling translation; the oldest
                                          // load waiting on it retries in that cycle
  enableConfirmedLoadWake: Boolean = true, // ConfirmedLoadWake: tags from the final successful load response
  // SpecHitWake-F (issue): a first-try integer load predicted to hit announces its pdst at D-cache s1; speculation-safe
  // consumers may issue a cycle before the confirmed wakeup, cancelled by a registered per-pipe miss (WithBoomSpecHitWake)
  enableSpecHitWake: Boolean = true,
  shwHitPredEntries: Int = 256,            // per-PC 2-bit hit counters (0: announce every eligible load)
  enableTimingRespWake: Boolean = false,   // TimingRespWake (timing): a D-cache load response wakes from its own uop, not
                                           // the LDQ entry selected by its ldq_idx (WithBoomTimingRespWake)
  enableF3RedirectReg: Boolean = false,    // F3RedirectReg (timing): the F3 redirect decision is registered and steers s0 the
                                           // cycle after (WithBoomTimingF3RedirectReg)
  bpdTageF3FromF2: Boolean = false,        // TageF3FromF2 (timing): TAGE's f3 directions are its f2 decision registered
                                           // (needs that decision: bpdTageAtF2 or L0RegEntry; WithBoomTimingTageF3FromF2)
  enableRasReadF3: Boolean = false,        // TimingRasReadF3 (timing): the RAS is read in F3 from the registered F3 read
                                           // index, not a cycle early from the F3-enqueue mux (WithBoomTimingRasReadF3)
  // TimingFrontendCones (timing, WithBoomTimingFrontendCones): zero-IPC restructurings of the frontend's critical cones
  enableTimingGHistNoFixup: Boolean = false, // F2 / F3 / L0 "successor matches" history copies dropped (no-ops)
  enableTimingF3CheckLate: Boolean = false,  // F3RedirectReg's successor compare on registered operands, a cycle later
  enableTimingS0NextBank: Boolean = false,   // nextBank(s0_vpc) precomputed per s0 source; f2 fall-through from s1
  enableTimingF1GhistLate: Boolean = false,  // predictors' f1 bank-1 history shift behind the f0 -> f1 register
  enableTimingF1GhistOH: Boolean = false,    // f1 history update / call / ret / target from a one-hot first redirect
  enableTimingRasPushOH: Boolean = false,    // f1 / F3 RAS push addresses per slot from flops, one-hot selected
  enableDivBusyNoKill: Boolean = false,    // TimingDivBusy (timing): DivIssueLatch's FU_DIV busy term without the live
                                           // branch-kill check (WithBoomTimingDivBusy)
  enableRedirectSplit: Boolean = false,    // TimingRedirectSplit (timing): one module per redirect candidate (no shared
                                           // shifters / adders behind the E-cycle select); FTQ cut a cycle later
                                           // (WithBoomTimingRedirectSplit)
  enableDisLateKill: Boolean = false,      // TimingDispatchKill (timing): FastIssue's dispatch-cycle candidates select on
                                           // dispatch-fire without the E-cycle redirect term, which kills their grants
                                           // at the end instead (WithBoomTimingDispatchKill)
  enableXrBranchOnly: Boolean = false,     // TimingXrBranch (timing): ExecuteRedirect's E-cycle fire from the conditional
                                           // branch's direction compare only (no JALR target add / compare in its cone)
                                           // (WithBoomTimingXrBranch)
  enableMshrRawHead: Boolean = false,      // TimingMshrRawHead (timing): MSHR line-buffer drains / early restarts from the
                                           // RPQ head without this cycle's branch kill; the D-cache response filter and
                                           // the response queue's enqueue drop killed answers (WithBoomTimingMshrRawHead)
  enableFwdRetryReg: Boolean = false,      // TimingFwdRetryReg (timing): the DTLB refill-bypass load retry is selected a
                                           // cycle ahead from the PTW's next-cycle response (WithBoomTimingFwdRetryReg)
  enableB1KillReg: Boolean = false,        // TimingB1Kill (timing): b1 masks registered from the ALUs' E-cycle brinfo; the
                                           // AGU's b1 kill precomputed in register read (WithBoomTimingB1Kill)
  enableLsuXcptKill: Boolean = false,      // TimingLsuXcpt (timing): the LSU's ordering-failure report drops killed loads
                                           // per LDQ entry before its age select (WithBoomTimingLsuXcpt)
  enableDcacheRespPort: Boolean = false,   // TimingDcacheRespPort (timing): an MSHR response takes a load-response lane only
                                           // when that lane has no s2 request that may answer (flops; WithBoomTimingRespPort)
  enableStldNackWb: Boolean = false,       // TimingStldNack (timing): this cycle's D-cache nack of an older load no longer
                                           // gates the s1 store-forward search; the forward is dropped at writeback
                                           // (WithBoomTimingStldNack)
  enableRpqHeadReg: Boolean = false,       // TimingRpqHead (timing): each MSHR's RPQ head entry and its valid in registers
                                           // (BranchKillableQueue headReg) (WithBoomTimingRpqHead)
  enableLcamReg: Boolean = false,          // TimingLcamReg (timing): the LSU's s1 LDQ / STQ search address registered at the
                                           // end of the exe stage; the release search compares on its own (WithBoomTimingLcamReg)
  enableWakeSelEarly: Boolean = false,     // TimingWakeSel (timing): the LDQ wakeup / retry selections block their registered
                                           // candidates, not this cycle's will_fire terms (WithBoomTimingWakeSel)
  enableXcptSearcher: Boolean = false,     // TimingXcptSearcher (timing): a store-search ordering failure is reported on the
                                           // store; load-load / AMO failures a cycle later (WithBoomTimingXcptSearcher)
  enableRobEmptyReg: Boolean = false,      // TimingRobEmpty (timing): dispatch's wait for an empty ROB reads a registered,
                                           // conservative copy (empty and nothing enqueued last cycle), not the head-row
                                           // valid mux (WithBoomTimingRobEmpty)
  enableRenBypassValid: Boolean = false,   // TimingRenameBypass (timing): rename's output bypass of older same-group
                                           // allocations is gated by the rename-2 valids, not dis_fire
                                           // (WithBoomTimingRenameBypass)
  enableDisCand: Boolean = false,          // TimingDispatchCand (timing): the int / mem IQs' dispatch logic (DC candidates,
                                           // collapse vacancies) on the pre-hazard rename-2 valids; each lane's dis_fire
                                           // kills at the end (WithBoomTimingDispatchCand)
  enableIssueMux1H: Boolean = false,       // TimingIssueMux1H (timing): each issue port's uop from a one-hot AND-OR of its
                                           // grants, not a priority chain of when blocks (WithBoomTimingIssueMux1H)
  enableI2FBusyReg: Boolean = false,       // TimingI2FBusy (timing): FU_I2F busy from a registered, conservative copy of the
                                           // I2F result queue's state (WithBoomTimingI2FBusy)
  enableIqCredit: Boolean = false,         // TimingIqCredit (timing): the IQs' dispatch credit by conservation (free now +
                                           // confirms + vacating grants - entering uops), not a popcount of every slot's
                                           // late will_be_available (WithBoomTimingIqCredit)
  enablePrefixSelect: Boolean = false,     // TimingPrefixSelect (timing): the IQs' oldest-first port assignment (slots, then
                                           // dispatch-cycle candidates) as parallel prefixes instead of the serial
                                           // per-candidate chain; same grants (WithBoomTimingPrefixSelect)
  enableMshrFastArb: Boolean = false,      // TimingMshrFastArb (timing): the MSHR file's line-buffer read and response
                                           // arbiters with a log-depth grant and a one-hot data mux (WithBoomTimingMshrFastArb)
  enableTimingDivR4: Boolean = false,      // TimingDivR4 (timing): BoomMulDiv's restoring-step pairs as radix-4 digits
                                           // (three parallel subtractions + one-hot select; WithBoomTimingDivR4)
  enableTimingLbPrivRead: Boolean = false, // TimingLbPrivRead (timing): the MSHR line buffer in registers; each MSHR reads
                                           // its own rows on a private mux, always ready: no read arbiter, no reads
                                           // blocked by a grant-beat write (WithBoomTimingLbPrivRead)
  enableTimingLdNackPrev: Boolean = false, // TimingLdNackPrev (timing): the LSU ld-ld search kills a searcher on the
                                           // registered nack of an older load only, not this cycle's D-cache nack
                                           // (WithBoomTimingLdNackPrev)
  enableTimingLsuDisEarly: Boolean = false, // TimingLsuDisEarly (timing): the LSU's per-slot dispatch views (LDQ / STQ
                                            // indices, store mask, LFST) advance on the pre-stall valids; dis_fire only
                                            // enables each slot's writes (WithBoomTimingLsuDisEarly)
  enableTimingTlbWaitReg: Boolean = false,  // TimingTlbWaitReg (timing): a DTLB miss's PTQ wait is written into the LDQ /
                                            // STQ entry a cycle later from registers (WithBoomTimingTlbWaitReg)
  enableTimingLsuAgeSel: Boolean = false,   // TimingLsuAgeSel (timing): the LSU's registered age selections as log-depth
                                            // prefix ORs + one-hot encode (WithBoomTimingLsuAgeSel)
  enableTimingFwdSelBlock: Boolean = false, // TimingFwdSelBlock (timing): the LDQ selections block both registered retry
                                            // candidates, not the fire_fwd_retry-selected one (WithBoomTimingFwdSelBlock)
  enableTimingPredWakeSlot: Boolean = false, // TimingPredWakeSlot (timing): rename's ppred_busy without this cycle's SFB
                                             // predicate wakeup; the int IQ slot applies it (WithBoomTimingPredWakeSlot)
  // TimingFetchLoop (timing): zero-IPC restructurings of the frontend's f1 / f2 / F3 next-PC cones (frontend fork)
  enableTimingUbtbOH: Boolean = false,       // uBTB hit way read one-hot (no priority encode / index mux), target CS add
  enableTimingBtbWayTarget: Boolean = false, // BTB: each way's target formed beside the tag compare, hit way selects
  enableTimingRasPushLast: Boolean = false,  // early RAS: the f1 push is each entry's last write select
  enableTimingS0F1Last: Boolean = false,     // f1's next PC / next bank enter s0 below only the sfence / core redirect
  enableTimingF2CheckEq: Boolean = false,    // F2 successor check from per-candidate equalities (no PE -> compare)
  enableTimingF3MaskFast: Boolean = false,   // F3 slot mask from a redirect-free boundary chain + first-CFI prefix OR
  enableTimingTageF2Fast: Boolean = false,   // TAGE f2 decision: per-provider final bits, longest hit selects last
  enableTimingRasPushNoHold: Boolean = false, // F3 RAS call push on F4's readiness without the L0 hold (no l0_mis in it)
  enableTimingICacheCrossReg: Boolean = true, // crossing reduction / bank-0 way select before the existing S1->S2 flops
  enableTimingTageSelect: Boolean = true,     // TAGE way / provider / alternate priority as parallel prefix selects
  enableTimingTageSC: Boolean = false,        // SC carry-save counter sum and signed threshold tests, same F2/F3 latency
  enableTimingTageSCFused: Boolean = false,   // Fold the SC direction threshold into its carry-save sum
  enableTimingTageSCPrefix: Boolean = false,  // Final SC sign from a parallel carry-generate prefix
  enableTimingTageUpdateHash: Boolean = false, // Fold the update PC/history before the existing S1->S2 registers
  // DSE iter 34 timing pass (one WithBoomTiming<Name> mixin each, config-mixins.scala)
  enableTimingL0MisFanout: Boolean = false, // TimingL0MisFanout (frontend): l0_mis off the F3 enqueue data select / enables
  enableTimingSfbLate: Boolean = false,     // TimingSfbLate (frontend): F4 SFB conversion with the F3 terms last
  enableTimingFbEnqSel: Boolean = false,    // TimingFbEnqSel (fetch buffer): enqueue positions / entry writes one-hot
  enableTimingTageBypCmp: Boolean = false,  // TimingTageBypCmp (tage): write-bypass compares registered from the hash
  enableTimingRasCallAddr: Boolean = false, // TimingRasCallAddr (ftq): RAS repair call address off the brupdate adder
  enableTimingXcptOH: Boolean = false,      // TimingXcptOH (lsu): ordering-failure report one-hot, uop read next cycle
  enableTimingSsWaitLfst: Boolean = false,  // TimingSsWaitLfst (lsu): store-set wait without the live-store shift
  enableTimingRawWake: Boolean = false,     // TimingRawWake (lsu / dcache): load-response wakeup before the b1 kill
  enableTimingBusyOH: Boolean = false,      // TimingBusyOH (rename): busy-table reads by one-hot prs decodes
  enableTimingFastWake: Boolean = false,    // TimingFastWake (issue): int IQ fast-wakeup valid beside the grant
  enableTimingSlotP3: Boolean = false,      // TimingSlotP3 (issue): int / mem IQ slots' p3 tied off, ppred per candidate
  enableTimingIssFuMask: Boolean = false,   // TimingIssFuMask (core): TMA issued-mul / div terms from a registered mask
  enableTimingStdWake: Boolean = false,     // TimingStdWake (core): int STD wakeup valid without the STD kill chain
  enableFastLoadUse: Boolean = false, // ConfirmedLoadWake owns the special load ports by default
  enableCommitMapTable: Boolean = false,
  enableFastPNR: Boolean = false,
  enableSFBOpt: Boolean = false,
  sfbGuardConstReturn: Boolean = true,   // SelectiveSFB: a li/c.li/lui a0 shadow keeps its hammock a normal branch
  sfbMaxOffsetBytes: Int = 32,           // SelectiveSFB: convert only branches whose target is <= this many bytes ahead
  enableGHistStallRepair: Boolean = true,
  enableFineGHist: Boolean = true,       // WideFetch32: one global-history bit per 8 B sub-bank of a 16 B predictor bank
  enableBTBFastRepair: Boolean = true,
  enableEarlyRedirect: Boolean = true,      // ExecuteRedirect: mispredict redirect at b1 (JALRs, uncovered branches) from 2 extra FTQ read ports
  enableExecuteRedirect: Boolean = true,    // ExecuteRedirect: conditional-branch mispredict redirect in the branch's execute cycle (needs the b1 path)
  enableFastFlushRestore: Boolean = true,   // FastRecovery: a ROB flush restores rename state from the committed map in one cycle (no rollback walk)
  enableLightFence: Boolean = true,         // LightFence (ooo): FENCE without empty-ROB wait / refetch, AMOs without refetch
  lightFenceNonUnique: Boolean = true,      // LightFence: false = FENCE stays unique, only its refetch is dropped (fallback)
  enableRelaxedAmoStore: Boolean = true,   // RelaxedAmoStore (ooo): AMOSWAP.W/D with rd = x0, aq = rl = 0 decodes as SW/SD
                                           // rs2, 0(rs1) (no unique wait / ROB drain) (WithBoomRelaxedAmoStore)
  retHoldCycles: Int = 4,                  // RetHold (ooo): max cycles a return waits at dispatch for its successor packet
                                           // (youngest in rename-2, decode empty); 0 = off (WithBoomRetHold)
  // FastIssue (issue): dispatch-cycle issue, jump-unit fast wakeup, drain-aware load ports
  enableDispatchIssue: Boolean = true,      // a dispatching uop whose operands are ready in the busy table may issue in its dispatch cycle
  dispatchIssueIntIQ: Boolean = true,       // ... from the int IQ
  dispatchIssueMemIQ: Boolean = true,       // ... from the mem IQ
  enableJmpFastWakeup: Boolean = true,      // AUIPC/JAL/JALR results wake consumers at issue (fast wakeup), not at writeback
  enableStoreDrainSteer: Boolean = true,    // while committed stores back up, loads take the highest free mem port (pipe 0 drains stores)
  storeDrainSteerDepth: Int = 4,            // ... the number of committed, unfired stores that raises the hint
  // DispatchPack (decode): the decode->dispatch handoff charges ROB rows and IQ entries per uop, not per lane
  enableRowPack: Boolean = true,            // a decode group that fired only part of the fetch-buffer head row keeps the ROB tail row open
  enableRankAdmit: Boolean = true,          // lane w needs rank+1 free entries in each IQ it uses (rank = earlier valid lanes using it), not w+1 in every IQ
  useAtomicsOnlyForIO: Boolean = false,
  ftq: FtqParameters = FtqParameters(),
  intToFpLatency: Int = 2,
  imulLatency: Int = 3,
  enableFastIntDiv: Boolean = true,      // FastMulDiv-R4: BoomMulDiv (fastDivUnroll quotient bits/cycle + zero-quotient early-out)
  enableDivAlignNoTail: Boolean = true, // Registered word divide-by-two response beside the iterative divider
  enableTimingDivR4Select: Boolean = true, // Two-level final radix-4 digit data / quotient selection
  fastDivUnroll: Int = 2,                // FastMulDiv-R4: 2 = radix-4
  enableDivIssueLatch: Boolean = true,   // FastMulDiv-R4: 1-entry divide latch in front of the divider
  enableFastMul: Boolean = true,         // FastMulDiv-R4: multiplier without its input register + early MUL wakeup
  // MulDivChain (function_units, WithBoomMulDivChain): (A) multiply-to-use 2: the product is bypassed from the
  // multiplier's first output register in E+1 and the MUL wakes its dependents from register read; (B) the divider
  // without control bubbles: no 1-bit tail after an early-out alignment, the next divide enters in the response cycle,
  // and a word divide by +/-2 frees the divider at its early answer
  enableMulUse2: Boolean = true,
  enableDivNoBubble: Boolean = true,
  enableStoreDataPort: Boolean = true,   // StoreDataPort-Split: a store-data unit on a 3rd mem-IQ issue port takes the
                                         // data half of a split integer store (FU_STD); STAD/STA keep the AGU ports
  enableSfbPort: Boolean = true,         // SfbPort3: SFB predicate setters (FU_SFB) issue on int ALU port sfbPort, which
  sfbPort: Int = 3,                      // also drives the predicate wakeup / bypass / write (was the jump unit's port 0)
  nPerfCounters: Int = 0,
  numRXQEntries: Int = 4,
  numRCQEntries: Int = 8,
  numDCacheBanks: Int = 1,
  nPMPs: Int = 8,
  enableICacheDelay: Boolean = false,
  enableICachePLRU: Boolean = true,      // ICache64K8wPLRU: tree-PLRU L1I replacement (else LFSR random)
  // ICacheStreamFill (icache_itlb): L1I refill engine; the 2-beat 256-bit refill (rowBits) is set in WithNMegaBoomsBigCaches
  icacheFillBufs: Int = 4,                  // outstanding L1I refills (= TileLink source ids); 1 = the parent's refill path
  enableICacheNextLinePF: Boolean = true,   // next-line stream prefetch into the L1I (LRU insertion)
  enableICacheEarlyRestart: Boolean = true, // answer s2 from the restart buffer (the beats of the fill being received)
  // ICacheFillBypass (icache_itlb): the refill engine never drops a fetch, and early restart from the arriving beat
  enableICacheFillBypass: Boolean = true,   // 1R1W L1I tag arrays (no lookup dropped in a fill's completion cycle) + s2-time restart match
  enableICacheFillDBypass: Boolean = true,  // ... also forward the D beat arriving in the s2 cycle
  enableTMACounters: Boolean = false,
  enableMemOrderCounters: Boolean = false,
  enableDataDepCounters: Boolean = false,
  enableOOOEngineCounters: Boolean = false,
  enableTMASimDump: Boolean = false,

  /* branch prediction */
  enableBranchPrediction: Boolean = true,
  enableCompactITTAGE: Boolean = true,
  branchPredictor: Function2[BranchPredictionBankResponse, Parameters, Tuple2[Seq[BranchPredictorBank], BranchPredictionBankResponse]] = ((resp_in: BranchPredictionBankResponse, p: Parameters) => (Nil, resp_in)),
  globalHistoryLength: Int = 64,
  localHistoryLength: Int = 32,
  localHistoryNSets: Int = 128,
  bpdMaxMetaLength: Int = 120,
  numRasEntries: Int = 32,
  enableRasTopRepair: Boolean = true,
  enableTage8: Boolean = true,           // Tage8RasCkpt: 8-table TAGE (same 16K entries, histories to 100 bits), 2-entry allocation, alt update, adaptive alt-on-new
  numRasCkptEntries: Int = 8,            // Tage8RasCkpt: RAS entries (top + 7 below) checkpointed per FTQ entry and restored on a redirect (1 = top only)
  // TageSC (branch_predictor): statistical corrector on TAGE8 (bias, bias x confidence, 2 global and 2 block-local
  // history tables of 6-bit counters per bank, read at f1, final bit selected at f2/f3) + 4 B global-history granularity
  enableTageSC: Boolean = true,
  // SlotWay8-TAGE (branch_predictor): TAGE8 tables of 128 rows x 8 slot-tagged ways (tags 9..12, ITTAGE-form hash),
  // provider / alt / allocation ways in the meta, no loop predictor (WithTAGELBPD, WithBoomSlotWayTAGE8)
  enableSlotWayTage8: Boolean = true,
  enableTageWayVictim: Boolean = true,      // TageWayVictim (branch_predictor): slot-way TAGE victim = lowest invalid way, else a
                                           // weak u == 0 way, else any u == 0 way, from a per-table LFSR start (WithBoomTageWayVictim)
  ghistSubBankBytes: Int = 4,            // TageSC: one global-history bit per this many bytes of a predictor bank (WideFetch32: 8)
  bpdBtbAtF1: Boolean = true,     // EarlyPredict: BTB hits (+ BIM direction) drive the f1 prediction; the FA-uBTB covers BTB misses
  bpdTageAtF2: Boolean = true,    // EarlyPredict: TAGE provider/alt-on-weak direction overrides branch slots at f2 (f3 unchanged)
  enableEarlyRAS: Boolean = true, // EarlyPredict: BTB-predicted returns read an early RAS copy at f1/f2; predicted calls push into it
  btbOffsetSz: Int = 21,          // EarlyPredict: BTB target-offset width (stock 13); farther targets use the ebtb

  /* more stuff */
  useCompressed: Boolean = true,
  useFetchMonitor: Boolean = true,
  bootFreqHz: BigInt = 0,
  fpu: Option[FPUParams] = Some(FPUParams(sfmaLatency=4, dfmaLatency=4)),
  usingFPU: Boolean = true,
  haveBasicCounters: Boolean = true,
  misaWritable: Boolean = false,
  mtvecInit: Option[BigInt] = Some(BigInt(0)),
  mtvecWritable: Boolean = true,
  haveCFlush: Boolean = false,
  mulDiv: Option[freechips.rocketchip.rocket.MulDivParams] = Some(MulDivParams(divEarlyOut=true)),
  nBreakpoints: Int = 0, // TODO Fix with better frontend breakpoint unit
  nL2TLBEntries: Int = 512,
  val nPTECacheEntries: Int = 8, // TODO: check
  nL2TLBWays: Int = 1,
  // TranslationReach (dcache_dtlb): L2-TLB section for 2 MiB leaves (rocket PTW; 0 = none). The DTLB early retry
  // (enableDTLBEarlyRetry) is DTLBReach64's, above.
  override val nL2TLBSuperpageEntries: Int = 256,
  override val nL2TLBSuperpageWays: Int = 4,
  // ParallelWalk (memory_system): leaf-PTE read slots in the PTW (walks with a PTE read in flight: 1 + slots); the DTLB
  // PTQ keeps that many walks in flight and the LSU that many hella reads (WithBoomParallelWalk; 0 = one walk)
  override val nPTWLeafSlots: Int = 2,
  // WalkOverlap (dcache_dtlb): a finished leaf slot completes while the walker FSM is busy (s_req / s_wait1 without an
  // L2-TLB result or GPA fault, s_wait3 without the FSM's PTE response), not only in s_ready (WithBoomWalkOverlap)
  override val ptwEarlyGrant: Boolean = true,
  // OrderGuard2 (lsu): memory-ordering speculation
  enableUntranslatedStoreGuard: Boolean = true, // a load whose page-offset dword overlaps an older untranslated store sleeps until it translates
  enableFastStaRetry: Boolean = true,           // STA retry before load retry; an untranslated store may retry once per DTLB refill while the walker is busy
  enableStoreSets: Boolean = true,              // store-set dependence predictor (SSIT + LFST): predicted loads sleep until their store translates
  ssitEntries: Int = 1024,                      // store-set ID table entries (PC-indexed, loads and stores)
  numStoreSets: Int = 128,                      // last-fetched-store table entries (= store-set IDs)
  ssitClearCycles: Int = 1 << 22,               // the SSIT valid bits clear every ssitClearCycles cycles
  enableSafeLoadPick: Boolean = true,           // SafeLoadPick (issue): the mem IQ's second AGU pick goes to the oldest ready load
                                                // not predicted to depend on an older store (WithBoomSafeLoadPick)
  safeLoadPickEntries: Int = 1024,              // SafeLoadPick: PC-indexed 2-bit load-store dependence counters (SSIT hash)
  // ReplayWake (lsu): cheaper LSU load re-fires. Its STD-issue hint and (C) re-fire spec wakeups need SpecLoadWakeup,
  // which ConfirmedLoadWake replaces in this design, so only (A) and (B) are built.
  enableLdLdParallel: Boolean = true, // (A) no ld-ld kill by an older overlapping load executing in s1 this cycle
  enableFwdWake: Boolean = true,      // (B) a load waiting on store data sleeps until the data is written
  fwdWakeFirst: Boolean = true,       // (B) a woken forward-waiting load takes the LDQ re-fire select first
  // LSQRelief (lsu): (A) LDQ 48 -> 64 is set in WithNMegaBoomsBigCaches (BoomLdqEntriesKey); (B) and (C) here
  enableStorePair: Boolean = true,      // (B) two committed stores in one aligned 8-byte word commit as one D-cache write
  enableDrainPriority: Boolean = true,  // (C) STQ >= drainPriorityThreshold: a pipe-0 incoming load yields the D-cache slot
                                        //     to the store drain
  drainPriorityThreshold: Int = 56,     // (C) valid STQ entries (perf_opt 0: 48 -> 56)
  drainNackCooldown: Int = 8,           // (C) no yields for this many cycles after a store nack
  // RefireSlot (lsu): a one-cycle mem-IQ port-1 hold for an old, ready LDQ re-fire / DTLB retry blocked by incoming ops
  enableRefireSlot: Boolean = true,
  enableBoundForwardRefire: Boolean = true, // Bind a store-data-wait refire hold to its LDQ / ROB owner
  refireSlotDepth: Int = 8,             // the hold candidate must be among this many oldest LDQ entries
  nLocalInterrupts: Int = 0,
  useNMI: Boolean = false,
  useAtomics: Boolean = true,
  useDebug: Boolean = true,
  useUser: Boolean = true,
  useSupervisor: Boolean = false,
  useHypervisor: Boolean = false,
  useVM: Boolean = true,
  useSCIE: Boolean = false,
  useRVE: Boolean = false,
  useBPWatch: Boolean = false,
  clockGate: Boolean = false,
  mcontextWidth: Int = 0,
  scontextWidth: Int = 0,
  trace: Boolean = false,

  /* debug stuff */
  enableCommitLogPrintf: Boolean = false,
  enableCommitLogHumanReadable: Boolean = false,
  enableBranchPrintf: Boolean = false,
  enableMemtracePrintf: Boolean = false,
  enablePipelineTrace: Boolean = false,
  pipelineTraceEnOnStartup: Boolean = true,
  pipelineTracePeriodicEn: Boolean = false,
  pipelineTraceIntervalPeriod: Int = 0,
  pipelineTraceIntervalLength: Int = 0,
  pipelineTraceStartInstret: BigInt = 0,
  tmaControl32OnStartup: BigInt = 0,  // BoomPerfCounterDevice control32 reset value
  tmaTriggerOnStartup: BigInt = 0     // BoomPerfCounterDevice trigger reset value

// DOC include end: BOOM Parameters
) extends freechips.rocketchip.tile.CoreParams
{
  override def traceCustom = Some(new BoomTraceBundle)
  val xLen = 64
  val haveFSDirty = true
  val pmpGranularity: Int = 4
  val instBits: Int = 16
  val lrscCycles: Int = 80 // worst case is 14 mispredicted branches + slop
  val retireWidth = decodeWidth
  val jumpInFrontend: Boolean = false // unused in boom
  val traceHasWdata = trace
  val useConditionalZero = false
  val useZba = false
  val useZbb = false
  val useZbs = false
  override val useVector = false
  override def customCSRs(implicit p: Parameters) = new BoomCustomCSRs

  // ICacheStreamFill: the new refill engine needs one refill beat per fetch packet over the two banks (rowBits =
  // fetchBytes*8; WithBoomICacheStreamFill sets rowBits 256 through WithNMegaBoomsBigCaches). Other I-cache geometries
  // keep the parent's refill path. Shared by the ICache LazyModule (TileLink source ids) and HasBoomCoreParameters.
  def icacheStreamFillOn(ic: ICacheParams): Boolean =
    icacheFillBufs > 1 && ic.fetchBytes > 8 && ic.rowBits == ic.fetchBytes * 8
}

class BoomTraceBundle extends Bundle {
  val rob_empty = Bool()
}

/**
  * Defines custom BOOM CSRs
  */
class BoomCustomCSRs(implicit p: Parameters) extends freechips.rocketchip.tile.CustomCSRs
  with HasBoomCoreParameters {
  override def chickenCSR = {
    val params = tileParams.core.asInstanceOf[BoomCoreParams]
    val mask = BigInt(
      tileParams.dcache.get.clockGate.toInt << 0 |
      params.clockGate.toInt << 1 |
      params.clockGate.toInt << 2 |
      1 << 3 // Disable OOO when this bit is high
    )
    val init = BigInt(
      tileParams.dcache.get.clockGate.toInt << 0 |
      params.clockGate.toInt << 1 |
      params.clockGate.toInt << 2 |
      0 << 3 // Enable OOO at init
    )
    Some(CustomCSR(chickenCSRId, mask, Some(init)))
  }
  def disableOOO = getOrElse(chickenCSR, _.value(3), true.B)
  def marchid = CustomCSR.constant(CSRs.marchid, BigInt(2))

  override def decls: Seq[CustomCSR] = super.decls :+ marchid
}

/**
 * Mixin trait to add BOOM parameters to expand other traits/objects/etc
 */
trait HasBoomCoreParameters extends freechips.rocketchip.tile.HasCoreParameters
{
  val boomParams: BoomCoreParams = tileParams.core.asInstanceOf[BoomCoreParams]

  // PMU events are collected when the tile's pmu parameter is set.
  val usingPMU: Boolean = tileParams match {
    case t: BoomTileParams => t.pmu.isDefined
    case _ => false
  }

  //************************************
  // Superscalar Widths

  // fetchWidth provided by CoreParams class.
  // decodeWidth provided by CoreParams class.

  // coreWidth is width of decode, width of integer rename, width of ROB, and commit width
  val coreWidth = decodeWidth

  require (isPow2(fetchWidth))
  require (coreWidth <= fetchWidth)

  //************************************
  // Data Structure Sizes
  val numRobEntries = boomParams.numRobEntries       // number of ROB entries (e.g., 32 entries for R10k)
  val numRxqEntries = boomParams.numRXQEntries       // number of RoCC execute queue entries. Keep small since this holds operands and instruction bits
  val numRcqEntries = boomParams.numRCQEntries       // number of RoCC commit queue entries. This can be large since it just keeps a pdst
  val numLdqEntries = boomParams.numLdqEntries       // number of LAQ entries
  val numStqEntries = boomParams.numStqEntries       // number of SAQ/SDQ entries
  val maxBrCount    = boomParams.maxBrCount          // number of branches we can speculate simultaneously
  val ftqSz         = boomParams.ftq.nEntries        // number of FTQ entries
  val numFetchBufferEntries = boomParams.numFetchBufferEntries // number of instructions that stored between fetch&decode
  val enableFetchBufferForwarding = boomParams.enableFetchBufferForwarding
  val enableLineCrossFetch = boomParams.enableLineCrossFetch // SeamlessFetch
  // SeamlessFetch. The fetch buffer drains a partial row only on its forwarding path (WithBoomTimingFrontend), so the
  // core must not signal a drain (dec_drain) without it
  val enableFBRealign      = boomParams.enableFBRealign && boomParams.enableFetchBufferForwarding
  // F4DecodeBypass (fetch): the registered F4 packet fills the FB head row's free lanes at decode (not with flow-F4 forwarding)
  val enableFBDecodeBypass = boomParams.enableFBDecodeBypass && !boomParams.enableFetchBufferForwarding
  require(!enableFBDecodeBypass || !enableFBRealign, "F4DecodeBypass: FB realign must be off")
  // L0FetchCache: a 4 KiB L0 instruction store (2 arrays x l0FetchSets x l0FetchWays x 16 B) giving fetch an s1 -> f3 path
  // after restarts (built only with two 16 B banks per packet: HasBoomFrontendParameters.l0FetchOn)
  val enableL0Fetch = boomParams.enableL0Fetch
  val l0FetchSets   = boomParams.l0FetchSets
  val l0FetchWays   = boomParams.l0FetchWays
  val enableL0RegEntry = boomParams.enableL0RegEntry // L0RegEntry (frontend.scala, tage.scala: l0RegEntryOn)
  val ptwLeafSlots = boomParams.nPTWLeafSlots // ParallelWalk
  val nHellaCtx    = 1 + ptwLeafSlots          // ParallelWalk: LSU hella contexts (one per PTW port)
  require(!enableL0Fetch || (isPow2(l0FetchSets) && l0FetchWays >= 2), "L0FetchCache: power-of-two sets, >= 2 ways")

  val numIntPhysRegs= boomParams.numIntPhysRegisters // size of the integer physical register file
  val numFpPhysRegs = boomParams.numFpPhysRegisters  // size of the floating point physical register file

  //************************************
  // Functional Units
  val usingFDivSqrt = boomParams.fpu.isDefined && boomParams.fpu.get.divSqrt

  val mulDivParams = boomParams.mulDiv.getOrElse(MulDivParams())
  val trace = boomParams.trace
  // TODO: Allow RV32IF
  require(!(xLen == 32 && usingFPU), "RV32 does not support fp")

  //************************************
  // Pipelining

  val imulLatency = boomParams.imulLatency

  // FastMulDiv-R4
  val enableFastIntDiv    = boomParams.enableFastIntDiv
  val fastDivUnroll       = boomParams.fastDivUnroll
  val enableDivIssueLatch = boomParams.enableDivIssueLatch
  val enableFastMul       = boomParams.enableFastMul
  // MulDivChain (function_units): only with the latency-2 FastMul multiplier / the DivIssueLatch divider
  val enableMulUse2       = boomParams.enableMulUse2 && enableFastMul && imulLatency == 2
  val enableDivNoBubble   = boomParams.enableDivNoBubble && enableFastIntDiv && enableDivIssueLatch
  require(fastDivUnroll == 1 || fastDivUnroll == 2 || fastDivUnroll == 4, "fastDivUnroll must be 1, 2 or 4")
  require(!enableFastMul || imulLatency >= 2, "FastMul needs imulLatency >= 2")
  // StoreDataPort-Split: a store-data unit (StoreDataExeUnit) on a mem-IQ issue port after the memWidth AGU ports takes the
  // data half of a split integer store (FU_STD: after its STA issued, or when the data is ready before the address) and
  // writes the STQ directly. memWidth (LSU / DTLB / D-cache pipes) and every issueParams are unchanged; the mem IQ is
  // built numStdPorts ports wider in core.scala.
  val enableStoreDataPort = boomParams.enableStoreDataPort
  val numStdPorts         = if (enableStoreDataPort) 1 else 0
  // SfbPort3: SFB predicate setters (is_sfb_br) decode to FU_SFB, which only the int ALU unit on issue port sfbPort
  // accepts; that unit is the source of the predicate fast wakeup, predicate bypass and predicate-RF write port
  val enableSfbPort       = boomParams.enableSfbPort && boomParams.enableSFBOpt
  val sfbPort             = boomParams.sfbPort
  val dfmaLatency = if (boomParams.fpu.isDefined) boomParams.fpu.get.dfmaLatency else 3
  val sfmaLatency = if (boomParams.fpu.isDefined) boomParams.fpu.get.sfmaLatency else 3
  // All FPU ops padded out to same delay for writeport scheduling.
  require (sfmaLatency == dfmaLatency)

  val intToFpLatency = boomParams.intToFpLatency

  //************************************
  // Issue Units

  val issueParams: Seq[IssueParams] = boomParams.issueParams
  val enableAgePriorityIssue = boomParams.enableAgePriorityIssue

  // currently, only support one of each.
  require (issueParams.count(_.iqType == IQT_FP.litValue) == 1 || !usingFPU)
  require (issueParams.count(_.iqType == IQT_MEM.litValue) == 1)
  require (issueParams.count(_.iqType == IQT_INT.litValue) == 1)

  val intIssueParam = issueParams.find(_.iqType == IQT_INT.litValue).get
  val memIssueParam = issueParams.find(_.iqType == IQT_MEM.litValue).get

  val intWidth = intIssueParam.issueWidth
  val memWidth = memIssueParam.issueWidth

  issueParams.map(x => require(x.dispatchWidth <= coreWidth && x.dispatchWidth > 0))

  //************************************
  // Load/Store Unit
  val dcacheParams: DCacheParams = tileParams.dcache.get
  val icacheParams: ICacheParams = tileParams.icache.get
  val icBlockBytes = icacheParams.blockBytes
  // SeamlessFetch: uop.pc_lob is the PC's offset from the FTQ PC's 64 B line base; 64..95 for an instruction of a
  // line-crossing packet that lies in the next line. A PC is AlignPCToBoundary(ftq_pc, icBlockBytes) + pc_lob (never |).
  val pcLobBits = log2Ceil(icBlockBytes) + (if (enableLineCrossFetch) 1 else 0)

  // ICache64K8wPLRU: the I-cache indexes its tag, data and valid arrays with the virtual set index and
  // tags with every physical bit above the page offset, so aliases are exact; at most one set-index bit
  // may lie above the page offset (was nSets <= 64, "Handling aliases in the ICache is buggy.").
  require(icacheParams.nSets * icacheParams.blockBytes <= (2 << pgIdxBits),
    "ICache: at most one set-index bit above the page offset")

  // ICacheStreamFill: 2-beat 256-bit refill with way-masked fill writes, icacheFillBufs non-blocking fill buffers (TileLink
  // sources 0 .. icacheFillBufs-1), next-line stream prefetch (needs SeamlessFetch's parity-split tag arrays) and early
  // restart. Off (the parent's refill path, 1 fill buffer) unless BoomCoreParams.icacheStreamFillOn holds for this I-cache.
  val icacheStreamFill         = boomParams.icacheStreamFillOn(icacheParams)
  val icacheFillBufs           = if (icacheStreamFill) boomParams.icacheFillBufs else 1
  val enableICacheNextLinePF   = icacheStreamFill && boomParams.enableICacheNextLinePF && enableLineCrossFetch
  val enableICacheEarlyRestart = icacheStreamFill && boomParams.enableICacheEarlyRestart
  // ICacheFillBypass: 1R1W L1I tags (io.req.ready stays high in a fill's completion cycle) and an s2-time early-restart
  // match (+ the D beat arriving at s2); built on ICacheStreamFill's early restart, off without it (icache.scala reads
  // the same BoomCoreParams flags)
  val enableICacheFillBypass  = enableICacheEarlyRestart && boomParams.enableICacheFillBypass
  val enableICacheFillDBypass = enableICacheFillBypass && boomParams.enableICacheFillDBypass
  require(boomParams.icacheFillBufs >= 1)

  val enableDTLBEarlyRetry = boomParams.enableDTLBEarlyRetry
  // DTLBMissQueue: every genuine DTLB miss merges into (or allocates) one of dtlbPtqEntries pending translations in
  // NBDTLB, which feeds the walker oldest first; an LDQ/STQ entry with a virtual address waits on its pending entry
  // (or on any completion when the queue was full) instead of on an idle walker. Refill bypass: a lookup in the refill
  // cycle hits on the refilling translation, and the oldest load waiting on it retries in that cycle.
  val dtlbPtqEntries         = boomParams.dtlbMissQueueEntries
  val dtlbPtqIdxBits         = log2Ceil(dtlbPtqEntries max 1) max 1 // PTQ entry index (LDQ/STQ tlb_wait_idx)
  val enableDTLBRefillBypass = boomParams.enableDTLBRefillBypass && dtlbPtqEntries > 0
  require(dtlbPtqEntries == 0 || (isPow2(dtlbPtqEntries) && dtlbPtqEntries >= 2 && dtlbPtqEntries <= 8),
    "DTLBMissQueue: 0 (off) or a power of two in 2..8 pending-translation entries")
  val enableFastLoadUse = boomParams.enableFastLoadUse
  val enableConfirmedLoadWake = boomParams.enableConfirmedLoadWake
  // SpecHitWake-F (lsu.scala announce / cancel / hit filter; issue slots; register read; core wakeups)
  val enableSpecHitWake = boomParams.enableSpecHitWake && boomParams.enableConfirmedLoadWake && !boomParams.enableFastLoadUse
  val shwHitPredEntries = boomParams.shwHitPredEntries
  val shwIdxBits        = log2Ceil(shwHitPredEntries max 2)  // LDQEntry.shw_idx
  require(shwHitPredEntries == 0 || (isPow2(shwHitPredEntries) && shwHitPredEntries >= 2),
    "SpecHitWake: 0 or a power-of-two number of hit counters")
  val enableTimingRespWake    = boomParams.enableTimingRespWake // TimingRespWake (lsu.scala, ConfirmedLoadWake block)
  val enableF3RedirectReg     = boomParams.enableF3RedirectReg  // F3RedirectReg (frontend.scala, F3 redirect block)
  val enableRasReadF3         = boomParams.enableRasReadF3      // TimingRasReadF3 (ras.scala, frontend.scala F3 block)
  val enableDivBusyNoKill     = boomParams.enableDivBusyNoKill  // TimingDivBusy (execution-unit.scala, DivIssueLatch)
  val enableRedirectSplit     = boomParams.enableRedirectSplit  // TimingRedirectSplit (core.scala, fetch-target-queue.scala)
  val enableDisLateKill       = boomParams.enableDisLateKill    // TimingDispatchKill (core.scala, issue-unit-age-ordered.scala)
  val enableXrBranchOnly      = boomParams.enableXrBranchOnly   // TimingXrBranch (core.scala, ExecuteRedirect block)
  val enableMshrRawHead       = boomParams.enableMshrRawHead    // TimingMshrRawHead (mshrs.scala, util.scala BranchKillableQueue)
  val enableFwdRetryReg       = boomParams.enableFwdRetryReg && dtlbPtqEntries > 0 && usingVM // TimingFwdRetryReg (lsu.scala,
                                                                // tlb.scala, tile.scala; rocket PTW resp_next)
  val enableB1KillReg         = boomParams.enableB1KillReg      // TimingB1Kill (core.scala, register-read.scala,
                                                                // functional-unit.scala MemAddrCalcUnit)
  val enableLsuXcptKill       = boomParams.enableLsuXcptKill    // TimingLsuXcpt (lsu.scala, ordering-failure report)
  val enableDcacheRespPort    = boomParams.enableDcacheRespPort // TimingDcacheRespPort (dcache.scala, response lanes)
  val enableStldNackWb        = boomParams.enableStldNackWb     // TimingStldNack (lsu.scala, s1 forward search / writeback)
  val enableRpqHeadReg        = boomParams.enableRpqHeadReg     // TimingRpqHead (mshrs.scala, util.scala BranchKillableQueue)
  val enableLcamReg           = boomParams.enableLcamReg        // TimingLcamReg (lsu.scala, s1 LDQ / STQ searches)
  val enableWakeSelEarly      = boomParams.enableWakeSelEarly   // TimingWakeSel (lsu.scala, LDQ wakeup / retry selections)
  val enableXcptSearcher      = boomParams.enableXcptSearcher   // TimingXcptSearcher (lsu.scala, ordering-failure report)
  val enableRobEmptyReg       = boomParams.enableRobEmptyReg    // TimingRobEmpty (rob.scala, core.scala dispatch)
  val enableRenBypassValid    = boomParams.enableRenBypassValid // TimingRenameBypass (rename-stage.scala outputs)
  val enableDisCand           = boomParams.enableDisCand        // TimingDispatchCand (core.scala, issue-unit-age-ordered.scala)
  val enableIssueMux1H        = boomParams.enableIssueMux1H     // TimingIssueMux1H (issue-unit-age-ordered.scala select)
  val enableI2FBusyReg        = boomParams.enableI2FBusyReg     // TimingI2FBusy (execution-unit.scala, I2F queue)
  val enableIqCredit          = boomParams.enableIqCredit       // TimingIqCredit (issue-unit-age-ordered.scala, issue-slot.scala)
  val enablePrefixSelect      = boomParams.enablePrefixSelect   // TimingPrefixSelect (issue-unit-age-ordered.scala select)
  val enableMshrFastArb       = boomParams.enableMshrFastArb    // TimingMshrFastArb (mshrs.scala, util.scala FastPriorityArbiter)
  val enableTimingDivR4       = boomParams.enableTimingDivR4    // TimingDivR4 (divider.scala, functional-unit.scala DivUnit)
  val enableTimingDivR4Select = boomParams.enableTimingDivR4Select && enableTimingDivR4 &&
                                enableFastIntDiv && fastDivUnroll == 4 && xLen == 64
  // DivAlignNoTail is defined for the 64-bit, four-bit-per-cycle radix-4 fast divider.
  val enableDivAlignNoTail = boomParams.enableDivAlignNoTail && enableFastIntDiv &&
                            fastDivUnroll == 4 && enableTimingDivR4 && xLen == 64
  val enableTimingLbPrivRead  = boomParams.enableTimingLbPrivRead // TimingLbPrivRead (mshrs.scala BoomMSHRFile line buffer)
  val enableTimingLdNackPrev  = boomParams.enableTimingLdNackPrev // TimingLdNackPrev (lsu.scala ld-ld search kill)
  val enableTimingLsuDisEarly  = boomParams.enableTimingLsuDisEarly  // TimingLsuDisEarly (lsu.scala dispatch loop)
  val enableTimingTlbWaitReg   = boomParams.enableTimingTlbWaitReg   // TimingTlbWaitReg (lsu.scala PTQ wait writes)
  val enableTimingLsuAgeSel    = boomParams.enableTimingLsuAgeSel    // TimingLsuAgeSel (lsu.scala agePE)
  val enableTimingFwdSelBlock  = boomParams.enableTimingFwdSelBlock  // TimingFwdSelBlock (lsu.scala sel_block)
  val enableTimingPredWakeSlot = boomParams.enableTimingPredWakeSlot // TimingPredWakeSlot (rename-stage.scala PredRenameStage)
  // TimingFetchLoop (frontend.scala, bpd/faubtb.scala, bpd/btb.scala, bpd/ras.scala, bpd/tage.scala)
  val enableTimingUbtbOH       = boomParams.enableTimingUbtbOH
  val enableTimingBtbWayTarget = boomParams.enableTimingBtbWayTarget
  val enableTimingRasPushLast  = boomParams.enableTimingRasPushLast
  val enableTimingS0F1Last     = boomParams.enableTimingS0F1Last
  val enableTimingF2CheckEq    = boomParams.enableTimingF2CheckEq
  val enableTimingF3MaskFast   = boomParams.enableTimingF3MaskFast
  val enableTimingTageF2Fast   = boomParams.enableTimingTageF2Fast
  val enableTimingRasPushNoHold = boomParams.enableTimingRasPushNoHold
  val enableTimingICacheCrossReg = boomParams.enableTimingICacheCrossReg
  val enableTimingTageSelect   = boomParams.enableTimingTageSelect
  val enableTimingTageSC       = boomParams.enableTimingTageSC
  val enableTimingTageSCFused  = enableTimingTageSC && boomParams.enableTimingTageSCFused
  val enableTimingTageSCPrefix = enableTimingTageSCFused && boomParams.enableTimingTageSCPrefix
  val enableTimingTageUpdateHash = boomParams.enableTimingTageUpdateHash
  // DSE iter 34 timing pass
  val enableTimingL0MisFanout = boomParams.enableTimingL0MisFanout // frontend.scala, bpd/predictor.scala
  val enableTimingSfbLate     = boomParams.enableTimingSfbLate     // frontend.scala (F4 SFB)
  val enableTimingFbEnqSel    = boomParams.enableTimingFbEnqSel    // fetch-buffer.scala
  val enableTimingTageBypCmp  = boomParams.enableTimingTageBypCmp  // bpd/tage.scala
  val enableTimingRasCallAddr = boomParams.enableTimingRasCallAddr // fetch-target-queue.scala
  val enableTimingXcptOH      = boomParams.enableTimingXcptOH      // lsu.scala
  val enableTimingSsWaitLfst  = boomParams.enableTimingSsWaitLfst  // lsu.scala
  val enableTimingRawWake     = boomParams.enableTimingRawWake     // lsu.scala / dcache.scala
  val enableTimingBusyOH      = boomParams.enableTimingBusyOH      // rename-busytable.scala / rename-stage.scala
  val enableTimingFastWake    = boomParams.enableTimingFastWake    // issue units / core.scala
  val enableTimingSlotP3      = boomParams.enableTimingSlotP3      // issue-slot.scala / issue units
  val enableTimingIssFuMask   = boomParams.enableTimingIssFuMask   // core.scala (TMA counter sources)
  val enableTimingStdWake     = boomParams.enableTimingStdWake     // core.scala
  require(!enableConfirmedLoadWake || !enableFastLoadUse,
    "ConfirmedLoadWake and speculative fast load wakeup share the same issue ports")
  // FastIssue: dispatch-cycle issue (int / mem IQs: a uop whose registered busy-table operands are ready is a
  // select candidate in its dispatch cycle), jump-unit fast wakeup, and drain-aware mem port order (loads take the
  // highest free port while >= storeDrainSteerDepth committed stores wait to fire). Its early miss wakeup needs
  // SpecLoadWakeup's registered cancel and is not built (ConfirmedLoadWake owns the load wakeup ports).
  val dispatchIssueIntIQ    = boomParams.enableDispatchIssue && boomParams.dispatchIssueIntIQ
  val dispatchIssueMemIQ    = boomParams.enableDispatchIssue && boomParams.dispatchIssueMemIQ
  val enableJmpFastWakeup   = boomParams.enableJmpFastWakeup
  val enableStoreDrainSteer = boomParams.enableStoreDrainSteer
  val storeDrainSteerDepth  = boomParams.storeDrainSteerDepth
  require(!enableStoreDrainSteer || (storeDrainSteerDepth >= 1 && storeDrainSteerDepth < numStqEntries))
  // DispatchPack: RowPack keeps the ROB tail row open (rob.io.enq_partial_stall) when a decode group fired only part
  // of the fetch-buffer head row, so the rest of that row (the next decode group, in the following lanes) fills the
  // same ROB row; RankAdmit admits lane w when every IQ it uses has more free entries than the number of valid
  // earlier lanes of the rename-2 group that use that IQ (port w = lane w; IssueUnitCollapsing shifts a valid port
  // past invalid lower ports)
  val enableRowPack   = boomParams.enableRowPack
  val enableRankAdmit = boomParams.enableRankAdmit
  val enablePrefetching = boomParams.enablePrefetching
  // L1DStreamFill (prefetcher.scala, mshrs.scala, dcache.scala); only with the L1D prefetcher
  val enableL1DStreamFill   = boomParams.enableL1DStreamFill && enablePrefetching
  val l1dStreamEntries      = boomParams.l1dStreamEntries
  val l1dStreamNearDistance = boomParams.l1dStreamNearDistance
  val l1dStreamMaxDistance  = boomParams.l1dStreamMaxDistance
  val l1dStreamWindow       = boomParams.l1dStreamWindow
  val l1dStreamMinFreeMshrs = boomParams.l1dStreamMinFreeMshrs
  val l1dStreamEpoch        = boomParams.l1dStreamEpoch
  require(!enableL1DStreamFill || (isPow2(l1dStreamEntries) && l1dStreamEntries >= 2),
    "L1DStreamFill: a power-of-two number (>= 2) of streams")
  require(!enableL1DStreamFill || (l1dStreamNearDistance >= 1 && l1dStreamNearDistance <= l1dStreamMaxDistance &&
    l1dStreamMaxDistance < 64), "L1DStreamFill: 1 <= near <= max < 64 lines")
  require(!enableL1DStreamFill || (l1dStreamWindow >= 1 && l1dStreamWindow < 64), "L1DStreamFill: 1 <= window < 64")
  require(!enableL1DStreamFill || (l1dStreamEpoch >= 2 && l1dStreamEpoch + 8 < 256), "L1DStreamFill: epoch fits 8 bits")
  // StreamFillPort (dcache.scala, mshrs.scala, prefetcher.scala); only with L1DStreamFill (and so the L1D prefetcher)
  val enableStreamFillPort  = boomParams.enableStreamFillPort && enableL1DStreamFill
  val streamFillPortRetries = boomParams.streamFillPortRetries
  require(!enableStreamFillPort || (streamFillPortRetries >= 1 && streamFillPortRetries < 256),
    "StreamFillPort: 1 <= streamFillPortRetries < 256")
  val nLBEntries = dcacheParams.nMSHRs
  val enableMshrRotate = boomParams.enableMshrRotate && nLBEntries >= 2
  // LowLatencyMissPath
  val mshrAcquireOnAlloc  = boomParams.mshrAcquireOnAlloc
  val mshrEarlyRestart    = boomParams.mshrEarlyRestart
  val mshrFlowResp        = boomParams.mshrFlowResp
  val enableFastInstall   = boomParams.enableFastInstall // FastInstall-R (mshrs.scala)
  val mshrFastPrefetchHit = boomParams.mshrFastPrefetchHit
  // OrderGuard2: untranslated-store guard, fast STA retry and store sets in the LSU (ordering checks unchanged)
  val enableUntranslatedStoreGuard = boomParams.enableUntranslatedStoreGuard
  val enableFastStaRetry           = boomParams.enableFastStaRetry
  val enableStoreSets              = boomParams.enableStoreSets
  val ssitEntries                  = boomParams.ssitEntries
  val numStoreSets                 = boomParams.numStoreSets
  val ssitClearCycles              = boomParams.ssitClearCycles
  require(isPow2(ssitEntries) && isPow2(numStoreSets) && isPow2(ssitClearCycles))
  require(ssitEntries >= numStoreSets)
  val enableSafeLoadPick           = boomParams.enableSafeLoadPick // SafeLoadPick (lsu.scala, issue-unit-age-ordered.scala)
  val safeLoadPickEntries          = boomParams.safeLoadPickEntries
  require(!enableSafeLoadPick || (memWidth == 2 && isPow2(safeLoadPickEntries) && safeLoadPickEntries <= ssitEntries),
    "SafeLoadPick: two AGU pipes, a power-of-two counter table no larger than the SSIT")
  // ReplayWake: (A) a younger load is not killed by an older overlapping load that executes in s1 in the same cycle
  // (the release-search `observed` backstop covers it, as for the opposite case); (B) FwdWake: a load waiting on store
  // data sleeps until the data is written to its STQ entry and then re-fires first. (Its STD-issue hint and (C)
  // re-fire spec wakeups need SpecLoadWakeup's registered cancel and are not built here.)
  val enableLdLdParallel = boomParams.enableLdLdParallel
  val enableFwdWake      = boomParams.enableFwdWake
  val fwdWakeFirst       = boomParams.fwdWakeFirst && enableFwdWake
  // LSQRelief: (A) LDQ 64 (WithNMegaBoomsBigCaches); (B) store-pair commit: when the committed store at stq_execute_head
  // fires on pipe 0, the next committed plain store joins the request if both are in one aligned 8-byte word and their
  // byte-mask union is a naturally aligned 1/2/4/8-byte block; (C) drain priority: while >= drainPriorityThreshold STQ
  // entries are valid (registered) and no store was nacked in the last drainNackCooldown cycles, an incoming load on
  // pipe 0 leaves the D-cache slot to the store commit (it still translates and searches; it forwards or re-fires by
  // LDQ wakeup on pipe 1). (C) is defined for the 2-pipe LSU with a power-of-two STQ larger than the threshold; other
  // geometries keep the parent's drain.
  val enableStorePair        = boomParams.enableStorePair
  val drainPriorityThreshold = boomParams.drainPriorityThreshold
  val drainNackCooldown      = boomParams.drainNackCooldown
  val enableDrainPriority    = boomParams.enableDrainPriority && memWidth == 2 && isPow2(numStqEntries) &&
                               drainPriorityThreshold < numStqEntries
  require(drainPriorityThreshold > coreWidth && drainNackCooldown >= 1)
  // RefireSlot: LDQ re-fires / DTLB retries use only LSU pipe memWidth-1 and rank below every incoming op; when the
  // registered re-fire (or retry) select is old, ready and blocked by an incoming op on that pipe, the LSU raises a
  // registered one-cycle refire_hold and the core gives the mem IQ's AGU port memWidth-1 no fu_types that cycle
  val enableRefireSlot = boomParams.enableRefireSlot && memWidth == 2 && isPow2(numLdqEntries)
  val refireSlotDepth  = boomParams.refireSlotDepth
  require(!enableRefireSlot || (refireSlotDepth >= 1 && refireSlotDepth <= numLdqEntries))
  val enableBoundForwardRefire = boomParams.enableBoundForwardRefire && enableRefireSlot
  require(!enableBoundForwardRefire || (enableFwdWake && fwdWakeFirst && memWidth == 2),
    "BoundForwardRefire requires RefireSlot, FwdWakeFirst and two memory pipes")

  //************************************
  // Branch Prediction
  val globalHistoryLength = boomParams.globalHistoryLength
  val localHistoryLength = boomParams.localHistoryLength
  val localHistoryNSets = boomParams.localHistoryNSets
  val bpdMaxMetaLength = boomParams.bpdMaxMetaLength

  def getBPDComponents(resp_in: BranchPredictionBankResponse, p: Parameters) = {
    boomParams.branchPredictor(resp_in, p)
  }

  val nRasEntries = boomParams.numRasEntries max 2
  val useRAS = boomParams.numRasEntries > 0
  val enableRasTopRepair = boomParams.enableRasTopRepair
  // Tage8RasCkpt: TAGE8 direction predictor (tables, BIM size, history and meta lengths are set in WithTAGELBPD), and the
  // number of RAS entries restored from an FTQ entry's checkpoint on a redirect (1 = the parent's top-only repair; at most
  // nRasEntries-1 so the mispredicted call's own push slot never aliases a checkpointed entry)
  val enableTage8 = boomParams.enableTage8
  require(boomParams.numRasCkptEntries >= 1)
  val numRasCkptEntries = (boomParams.numRasCkptEntries min (nRasEntries - 1)) max 1
  // TageSC: statistical corrector in the TAGE8 bank (WithTAGELBPD passes it to BoomTageParams.sc and keys the block-local
  // history, 256 sets x 11 bits per bank, on it); ghistSubBankBytes: the global-history sub-bank size (GlobalHistory)
  val enableTageSC      = boomParams.enableTageSC
  val ghistSubBankBytes = boomParams.ghistSubBankBytes
  require(isPow2(ghistSubBankBytes) && ghistSubBankBytes >= 2, "ghistSubBankBytes: a power of two >= 2")

  // EarlyPredict: the BTB (+ BIM direction) predicts at f1, TAGE's direction at f2, and returns predicted at f1/f2 take
  // their target from an early RAS copy (written by f1/f2 call pushes and mirroring every f3 RAS write). The call/ret
  // bits come from the BTB, which learns them at commit. f3 (predecode, TAGE, loop, f3 RAS) stays authoritative.
  val bpdBtbAtF1     = boomParams.bpdBtbAtF1
  val bpdTageAtF2    = boomParams.bpdTageAtF2
  val bpdTageF3FromF2 = boomParams.bpdTageF3FromF2 // TageF3FromF2 (tage.scala, f3 directions)
  val enableSlotWayTage8 = boomParams.enableSlotWayTage8 // SlotWay8-TAGE
  require(!enableSlotWayTage8 || boomParams.enableTage8, "SlotWay8-TAGE needs TAGE8 (Tage8RasCkpt)")
  val enableTageWayVictim = boomParams.enableTageWayVictim && enableSlotWayTage8 // TageWayVictim (tage.scala TageWayTable)
  val enableEarlyRAS = boomParams.enableEarlyRAS && useRAS
  val btbOffsetSz    = boomParams.btbOffsetSz

  val useBPD = boomParams.enableBranchPrediction
  val enableCompactITTAGE = boomParams.enableCompactITTAGE

  val useLHist = localHistoryNSets > 1 && localHistoryLength > 1

  //************************************
  // Extra Knobs and Features
  val enableCommitMapTable = boomParams.enableCommitMapTable
  require(!enableCommitMapTable) // TODO Fix the commit map table.
  val enableFastPNR = boomParams.enableFastPNR
  val enableSFBOpt = boomParams.enableSFBOpt
  val sfbGuardConstReturn = boomParams.sfbGuardConstReturn // SelectiveSFB
  val sfbMaxOffsetBytes = boomParams.sfbMaxOffsetBytes     // SelectiveSFB
  val enableGHistStallRepair = boomParams.enableGHistStallRepair
  val enableFineGHist = boomParams.enableFineGHist         // WideFetch32
  val enableBTBFastRepair = boomParams.enableBTBFastRepair
  // TimingFrontendCones (frontend.scala, bpd/predictor.scala, l0-fetch-cache.scala). GHistNoFixup's no-op argument
  // needs stall repair and the early RAS (ghDiff compares ras_idx); F3CheckLate needs it and F3RedirectReg.
  val enableTimingGHistNoFixup = boomParams.enableTimingGHistNoFixup && enableGHistStallRepair && enableEarlyRAS
  val enableTimingF3CheckLate  = boomParams.enableTimingF3CheckLate && enableTimingGHistNoFixup &&
                                 boomParams.enableF3RedirectReg
  val enableTimingS0NextBank   = boomParams.enableTimingS0NextBank
  val enableTimingF1GhistLate  = boomParams.enableTimingF1GhistLate
  val enableTimingF1GhistOH    = boomParams.enableTimingF1GhistOH
  val enableTimingRasPushOH    = boomParams.enableTimingRasPushOH
  // ExecuteRedirect: E-cycle redirect for conditional mispredicts, b1 for JALRs and uncovered branches, stock b2 last.
  // The E/b1 paths read the two oldest register-read branch candidates' FTQ data on get_pc(2)/(3).
  val enableEarlyRedirect    = boomParams.enableEarlyRedirect || boomParams.enableExecuteRedirect
  val enableExecuteRedirect  = boomParams.enableExecuteRedirect
  val numFtqGetPcPorts       = if (enableEarlyRedirect) 4 else 2
  // FastRecovery (FastFlushRestore): committed rename map + committed allocation list; a ROB flush restores them
  // instead of walking back.
  val enableFastFlushRestore = boomParams.enableFastFlushRestore
  val enableLightFence = boomParams.enableLightFence       // LightFence (decode.scala)
  val lightFenceNonUnique = boomParams.lightFenceNonUnique
  val enableRelaxedAmoStore = boomParams.enableRelaxedAmoStore // RelaxedAmoStore (decode.scala)
  val retHoldCycles         = boomParams.retHoldCycles         // RetHold (core.scala dispatch hazard)
  require(retHoldCycles >= 0 && retHoldCycles <= 7, "RetHold: 0..7 cycles (3-bit hold counter)")

  //************************************
  // Implicitly calculated constants
  val numRobRows      = numRobEntries/coreWidth
  val robAddrSz       = log2Ceil(numRobRows) + log2Ceil(coreWidth)
  // the f-registers are mapped into the space above the x-registers
  val logicalRegCount = if (usingFPU) 64 else 32
  val lregSz          = log2Ceil(logicalRegCount)
  val ipregSz         = log2Ceil(numIntPhysRegs)
  val fpregSz         = log2Ceil(numFpPhysRegs)
  val maxPregSz       = ipregSz max fpregSz
  val ldqAddrSz       = log2Ceil(numLdqEntries)
  val stqAddrSz       = log2Ceil(numStqEntries)
  val lsuAddrSz       = ldqAddrSz max stqAddrSz
  val brTagSz         = log2Ceil(maxBrCount)

  require (numIntPhysRegs >= (32 + coreWidth))
  require (numFpPhysRegs >= (32 + coreWidth))
  require (maxBrCount >=2)
  require (numRobEntries % coreWidth == 0)
  require ((numLdqEntries-1) > coreWidth)
  require ((numStqEntries-1) > coreWidth)

  //***********************************
  // Debug printout parameters
  val COMMIT_LOG_PRINTF   = boomParams.enableCommitLogPrintf // dump commit state, for comparision against ISA sim
  val COMMIT_LOG_HUMAN_READABLE = boomParams.enableCommitLogHumanReadable // also emit DASM(%x) for spike-dasm disassembly
  val BRANCH_PRINTF       = boomParams.enableBranchPrintf // dump branch predictor results
  val MEMTRACE_PRINTF     = boomParams.enableMemtracePrintf // dump trace of memory accesses to L1D for debugging
  val PIPELINE_TRACE      = boomParams.enablePipelineTrace // full pipeline trace: one line per stage per instruction

  //************************************
  // Other Non/Should-not-be sythesizable modules
  val useFetchMonitor = boomParams.useFetchMonitor

  //************************************
  // Non-BOOM parameters

  val corePAddrBits = paddrBits
  val corePgIdxBits = pgIdxBits
}
