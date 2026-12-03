package boom.v5.lsu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.subsystem.{CacheBlockBytes}
import freechips.rocketchip.diplomacy.{RegionType}
import freechips.rocketchip.devices.debug.DebugModuleKey
import freechips.rocketchip.util._

import boom.v5.common._
import boom.v5.exu.{BrResolutionInfo, Exception, FuncUnitResp, CommitSignals}
import boom.v5.util.{BoolToChar, AgePriorityEncoder, IsKilledByBranch, GetNewBrMask, WrapInc, IsOlder, UpdateBrMask}

class NBDTLB(instruction: Boolean, lgMaxSize: Int, cfg: TLBConfig)(implicit edge: TLEdgeOut, p: Parameters) extends BoomModule()(p) {
  require(!instruction)
  // DTLBMissQueue: pending-translation queue (PTQ) geometry; with the PTQ off, ptqN = 1 and every ptq_* output is zero
  val ptqOn   = dtlbPtqEntries > 0 && usingVM
  val ptqN    = dtlbPtqEntries max 1
  val ptqIdxW = dtlbPtqIdxBits // log2Ceil(ptqN) max 1
  val io = IO(new Bundle {
    val req = Flipped(Vec(memWidth, Decoupled(new TLBReq(lgMaxSize))))
    val miss_rdy = Output(Bool())
    val resp = Output(Vec(memWidth, new TLBResp))
    val sfence = Input(Valid(new SFenceReq))
    val ptw = new TLBPTWIO
    val kill = Input(Bool())
    // DTLBMissQueue: PTQ status for the LSU's translation-tagged retries
    val ptq_wait          = Output(Vec(memWidth, Valid(UInt(ptqIdxW.W)))) // req w: genuine miss; its VPN is pending in entry
                                                                           // .bits (merged, or allocated this cycle)
    val ptq_full          = Output(Vec(memWidth, Bool()))                  // req w: genuine miss, not pending, nothing allocated
    val ptq_done          = Output(UInt(ptqN.W))                           // entries that complete (are freed) this cycle
    val ptq_flush         = Output(Bool())                                 // every entry is dropped this cycle (sfence)
    val ptq_inflight      = Output(Valid(UInt(ptqIdxW.W)))                 // the entry whose walk is in flight
    val ptq_inflight_done = Output(Bool())                                 // ... its PTW response arrives this cycle
    // TimingFwdRetryReg: the PTW's response of the next cycle (valid, VPN), and whether it completes the entry
    // ptq_inflight names now (ptq_inflight_done of the next cycle, a cycle ahead: the LSU registers its retry choice)
    val ptw_resp_next          = Input(Valid(UInt(vpnBits.W)))
    val ptq_inflight_done_next = Output(Bool())
  })
  io.ptw := DontCare
  io.resp := DontCare

  class EntryData extends Bundle {
    val ppn = UInt(ppnBits.W)
    val u = Bool()
    val g = Bool()
    val ae = Bool()
    val sw = Bool()
    val sx = Bool()
    val sr = Bool()
    val pw = Bool()
    val px = Bool()
    val pr = Bool()
    val pal = Bool() // AMO logical
    val paa = Bool() // AMO arithmetic
    val eff = Bool() // get/put effects
    val c = Bool()
    val fragmented_superpage = Bool()
  }

  class Entry(val nSectors: Int, val superpage: Boolean, val superpageOnly: Boolean) extends Bundle {
    require(nSectors == 1 || !superpage)
    require(isPow2(nSectors))
    require(!superpageOnly || superpage)

    val level = UInt(log2Ceil(pgLevels).W)
    val tag = UInt(vpnBits.W)
    val data = Vec(nSectors, UInt(new EntryData().getWidth.W))
    val valid = Vec(nSectors, Bool())
    def entry_data = data.map(_.asTypeOf(new EntryData))

    private def sectorIdx(vpn: UInt) = vpn.extract(log2Ceil(nSectors)-1, 0)
    def getData(vpn: UInt) = OptimizationBarrier(data(sectorIdx(vpn)).asTypeOf(new EntryData))
    def sectorHit(vpn: UInt) = valid.orR && sectorTagMatch(vpn)
    def sectorTagMatch(vpn: UInt) = ((tag ^ vpn) >> log2Ceil(nSectors)) === 0.U
    def hit(vpn: UInt) = {
      if (superpage && usingVM) {
        var tagMatch = valid.head
        for (j <- 0 until pgLevels) {
          val base = vpnBits - (j + 1) * pgLevelBits
          val ignore = level < j.U || (superpageOnly && j == pgLevels - 1).B
          tagMatch = tagMatch && (ignore || tag(base + pgLevelBits - 1, base) === vpn(base + pgLevelBits - 1, base))
        }
        tagMatch
      } else {
        val idx = sectorIdx(vpn)
        valid(idx) && sectorTagMatch(vpn)
      }
    }
    def ppn(vpn: UInt) = {
      val data = getData(vpn)
      if (superpage && usingVM) {
        var res = data.ppn >> pgLevelBits*(pgLevels - 1)
        for (j <- 1 until pgLevels) {
          val ignore = (level < j.U) || (superpageOnly && j == pgLevels - 1).B
          res = Cat(res, (Mux(ignore, vpn, 0.U) | data.ppn)(vpnBits - j*pgLevelBits - 1, vpnBits - (j + 1)*pgLevelBits))
        }
        res
      } else {
        data.ppn
      }
    }

    def insert(tag: UInt, level: UInt, entry: EntryData) {
      this.tag := tag
      this.level := level.extract(log2Ceil(pgLevels - superpageOnly.toInt)-1, 0)

      val idx = sectorIdx(tag)
      valid(idx) := true.B
      data(idx) := entry.asUInt
    }

    def invalidate() { valid.foreach(_ := false.B) }
    def invalidateVPN(vpn: UInt) {
      if (superpage) {
         when (hit(vpn)) { invalidate() }
      } else {
        when (sectorTagMatch(vpn)) { valid(sectorIdx(vpn)) := false.B }

        // For fragmented superpage mappings, we assume the worst (largest)
        // case, and zap entries whose most-significant VPNs match
         when (((tag ^ vpn) >> (pgLevelBits * (pgLevels - 1))) === 0.U) {
           for ((v, e) <- valid zip entry_data)
             when (e.fragmented_superpage) { v := false.B }
         }
      }
    }
    def invalidateNonGlobal() {
       for ((v, e) <- valid zip entry_data)
         when (!e.g) { v := false.B }
    }
  }

  def widthMap[T <: Data](f: Int => T) = VecInit((0 until memWidth).map(f))

  val pageGranularityPMPs = pmpGranularity >= (1 << pgIdxBits)
  val sectored_entries = Reg(Vec((cfg.nSets * cfg.nWays) / cfg.nSectors, new Entry(cfg.nSectors, false, false)))
  val superpage_entries = Reg(Vec(cfg.nSuperpageEntries, new Entry(1, true, true)))
  val special_entry = (!pageGranularityPMPs).option(Reg(new Entry(1, true, false)))
  def ordinary_entries = sectored_entries ++ superpage_entries
  def all_entries = ordinary_entries ++ special_entry
  // (constructed here, ahead of the refill block, so the DTLBMissQueue insert victims below can read them; the access
  // order further down is unchanged)
  val sectored_plru = new PseudoLRU(sectored_entries.size)
  val superpage_plru = new PseudoLRU(superpage_entries.size)

  val s_ready :: s_request :: s_wait :: s_wait_invalidate :: Nil = Enum(4)
  val state = RegInit(s_ready)
  val r_refill_tag = Reg(UInt(vpnBits.W))
  // ParallelWalk: with the PTQ and PTW leaf slots, up to 1 + ptwLeafSlots walks are in flight and complete out of order.
  // A response refills under its own VPN (io.ptw.resp.bits.vpn) and completes the sent PTQ entry with that VPN; one that
  // matches no sent entry (its entry was dropped by an SFENCE) or that the PTW marks stale is not installed.
  val multiWalk      = ptqOn && ptwLeafSlots > 0
  val walkLimit      = 1 + ptwLeafSlots
  val refill_tag     = if (multiWalk) io.ptw.resp.bits.vpn else r_refill_tag
  val ptq_resp_match = WireDefault(true.B) // multiWalk: the response's VPN is a sent PTQ entry's (set in the PTQ block)
  val r_superpage_repl_addr = Reg(UInt(log2Ceil(superpage_entries.size).W))
  val r_sectored_repl_addr = Reg(UInt(log2Ceil(sectored_entries.size).W))
  val r_sectored_hit_addr = Reg(UInt(log2Ceil(sectored_entries.size).W))
  val r_sectored_hit = Reg(Bool())

  val priv = if (instruction) io.ptw.status.prv else io.ptw.status.dprv
  val priv_s = priv(0)
  val priv_uses_vm = priv <= PRV.S.U
  val vm_enabled = widthMap(w => usingVM.B && io.ptw.ptbr.mode(io.ptw.ptbr.mode.getWidth-1) && priv_uses_vm && !io.req(w).bits.passthrough)

  // share a single physical memory attribute checker (unshare if critical path)
  val vpn = widthMap(w => io.req(w).bits.vaddr(vaddrBits-1, pgIdxBits))
  val refill_ppn = io.ptw.resp.bits.pte.ppn(ppnBits-1, 0)
  val do_refill = usingVM.B && io.ptw.resp.valid
  val invalidate_refill = (if (multiWalk) io.ptw.resp.bits.stale || !ptq_resp_match
                           else state.isOneOf(s_request /* don't care */, s_wait_invalidate)) || io.sfence.valid
  // Bug-2 fix (ParallelWalk): the refill borrows the checker of port 0 only (newEntry's prot_*(0)). With concurrent walks
  // a PTW leaf-PTE read (passthrough, on the hella port memWidth-1) can be in its TLB cycle while another walk refills;
  // it must be checked at its own physical address, not the refill PPN (else it gets the refill page's ae/pr bits: a
  // spurious ae.ld -> slot xcpt -> ae_ptw refill -> sticky page fault / ITLB access fault on a valid PTE).
  require(!multiWalk || memWidth > 1, "ParallelWalk needs the hella port off the refill's PMA checker (port 0)")
  def refillUsesChecker(w: Int): Bool = if (multiWalk && w != 0) !io.req(w).bits.passthrough else true.B
  val mpu_ppn = widthMap(w =>
                Mux(do_refill && refillUsesChecker(w), refill_ppn,
                Mux(vm_enabled(w) && special_entry.nonEmpty.B, special_entry.map(_.ppn(vpn(w))).getOrElse(0.U), io.req(w).bits.vaddr >> pgIdxBits)))
  val mpu_physaddr = widthMap(w => Cat(mpu_ppn(w), io.req(w).bits.vaddr(pgIdxBits-1, 0)))
  val mpu_priv = widthMap(w =>
    Mux(usingVM.B && (do_refill || io.req(w).bits.passthrough /* PTW */), PRV.S.U, Cat(io.ptw.status.debug, priv)))
  val pmp = Seq.fill(memWidth) { Module(new PMPChecker(lgMaxSize)) }
  for (w <- 0 until memWidth) {
    pmp(w).io.addr := mpu_physaddr(w)
    pmp(w).io.size := io.req(w).bits.size
    pmp(w).io.pmp := (io.ptw.pmp: Seq[PMP])
    pmp(w).io.prv := mpu_priv(w)
  }
  val legal_address = widthMap(w => edge.manager.findSafe(mpu_physaddr(w)).reduce(_||_))
  def fastCheck(member: TLManagerParameters => Boolean, w: Int) =
    legal_address(w) && edge.manager.fastProperty(mpu_physaddr(w), member, (b:Boolean) => b.B)
  val cacheable = widthMap(w => fastCheck(_.supportsAcquireT, w) && (instruction || !usingDataScratchpad).B)
  val homogeneous = widthMap(w => TLBPageLookup(edge.manager.managers, xLen, p(CacheBlockBytes), BigInt(1) << pgIdxBits, 1 << lgMaxSize)(mpu_physaddr(w)).homogeneous)
  val deny_access_to_debug = widthMap(w =>
    mpu_priv(w) <= PRV.M.U && p(DebugModuleKey).map(_.address.contains(mpu_physaddr(w))).getOrElse(false.B))
  val prot_r   = widthMap(w => fastCheck(_.supportsGet, w) && !deny_access_to_debug(w) && pmp(w).io.r)
  val prot_w   = widthMap(w => fastCheck(_.supportsPutFull, w) && !deny_access_to_debug(w) && pmp(w).io.w)
  val prot_al  = widthMap(w => fastCheck(_.supportsLogical, w))
  val prot_aa  = widthMap(w => fastCheck(_.supportsArithmetic, w))
  val prot_x   = widthMap(w => fastCheck(_.executable, w) && !deny_access_to_debug(w) && pmp(w).io.x)
  val prot_eff = widthMap(w => fastCheck(Seq(RegionType.PUT_EFFECTS, RegionType.GET_EFFECTS) contains _.regionType, w))

  // The refill data (built here rather than inside the refill block below, so the DTLBMissQueue refill entry can use it)
  val refill_pte = io.ptw.resp.bits.pte
  val newEntry = Wire(new EntryData)
  newEntry.ppn := refill_pte.ppn
  newEntry.c := cacheable(0)
  newEntry.u := refill_pte.u
  newEntry.g := refill_pte.g && refill_pte.v
  newEntry.ae := io.ptw.resp.bits.ae_final
  newEntry.sr := refill_pte.sr()
  newEntry.sw := refill_pte.sw()
  newEntry.sx := refill_pte.sx()
  newEntry.pr := prot_r(0)
  newEntry.pw := prot_w(0)
  newEntry.px := prot_x(0)
  newEntry.pal := prot_al(0)
  newEntry.paa := prot_aa(0)
  newEntry.eff := prot_eff(0)
  newEntry.fragmented_superpage := io.ptw.resp.bits.fragmented_superpage

  // DTLBMissQueue: the refilling translation as an entry (level-aware hit, superpage-aware PPN), built like the special
  // entry from r_refill_tag and the refill data. refill_entry (valid for every usable refill) tells which VPNs this
  // cycle's refill covers: their lookups are not genuine misses, and queued PTQ entries it covers complete with it.
  // bypass_entry (refill bypass; not for a non-homogeneous refill, which goes to the special entry) is looked up like a
  // physical entry: its permission bits come from the live PMP/PMA check, which in the refill cycle evaluates the refill
  // PPN on every port (mpu_ppn), as when the stored entry's bits are computed; its AE bit is not masked in that cycle
  // (the special entry's is, because the shared checker then looks at another PPN). A bypass hit does not touch the
  // PLRU (the refill does). The entry being overwritten cannot also match: the refilled VPN missed when it was queued,
  // and a refill covering it would have completed its queue entry.
  val refill_ok = do_refill && !invalidate_refill
  def refillEntry(v: Bool): Entry = {
    val e = Wire(new Entry(1, superpage = true, superpageOnly = false))
    e.tag      := refill_tag
    e.level    := io.ptw.resp.bits.level
    e.data(0)  := newEntry.asUInt
    e.valid(0) := v
    e
  }
  val refill_entry = refillEntry(refill_ok)
  val bypass_entry = (ptqOn && enableDTLBRefillBypass).option(
    refillEntry(refill_ok && !(special_entry.nonEmpty.B && !io.ptw.resp.bits.homogeneous)))
  def lookup_entries = all_entries ++ bypass_entry
  val refill_match = widthMap(w => vm_enabled(w) && refill_entry.hit(vpn(w)))
  val bypass_hit   = widthMap(w => bypass_entry.map(e => vm_enabled(w) && e.hit(vpn(w))).getOrElse(false.B))

  val sector_hits = widthMap(w => VecInit(sectored_entries.map(_.sectorHit(vpn(w)))))
  val superpage_hits = widthMap(w => VecInit(superpage_entries.map(_.hit(vpn(w)))))
  val hitsVec = widthMap(w => VecInit(lookup_entries.map(vm_enabled(w) && _.hit(vpn(w)))))
  val real_hits = widthMap(w => hitsVec(w).asUInt)
  val hits = widthMap(w => Cat(!vm_enabled(w), real_hits(w)))
  val ppn = widthMap(w => Mux1H(hitsVec(w) :+ !vm_enabled(w), lookup_entries.map(_.ppn(vpn(w))) :+ vpn(w)(ppnBits-1, 0)))

  // DTLBMissQueue: a queued walk may start in the previous walk's response cycle, before that refill's PLRU touch and
  // valid bit are visible, so with the PTQ the victim (and, for sectored entries, an existing entry of the same sector
  // tag) is chosen in the refill cycle itself from the current valid bits and PLRU state, not when the walk starts
  val ins_sector_hits       = VecInit(sectored_entries.map(_.sectorHit(refill_tag)))
  val ins_superpage_addr    = if (ptqOn) replacementEntry(superpage_entries, superpage_plru.way) else r_superpage_repl_addr
  val ins_sectored_repl     = if (ptqOn) replacementEntry(sectored_entries, sectored_plru.way) else r_sectored_repl_addr
  val ins_sectored_hit      = if (ptqOn) ins_sector_hits.asUInt.orR else r_sectored_hit
  val ins_sectored_hit_addr = if (ptqOn) OHToUInt(ins_sector_hits) else r_sectored_hit_addr

    // permission bit arrays
  // ParallelWalk: a stale or unmatched response is not installed (the single-walk refill is unchanged)
  when (do_refill && (if (multiWalk) !invalidate_refill else true.B)) {
    when (special_entry.nonEmpty.B && !io.ptw.resp.bits.homogeneous) {
      special_entry.foreach(_.insert(refill_tag, io.ptw.resp.bits.level, newEntry))
    }.elsewhen (io.ptw.resp.bits.level < (pgLevels-1).U) {
      // ParallelWalk: two concurrent walks inside one superpage return the same leaf; the second is not installed again
      // (two entries covering a VPN would multi-hit and flush the DTLB)
      val sp_dup = if (multiWalk) superpage_entries.map(_.hit(refill_tag)).foldLeft(false.B)(_||_) else false.B
      for ((e, i) <- superpage_entries.zipWithIndex) when (ins_superpage_addr === i.U && !sp_dup) {
        e.insert(refill_tag, io.ptw.resp.bits.level, newEntry)
      }
    }.otherwise {
      val waddr = Mux(ins_sectored_hit, ins_sectored_hit_addr, ins_sectored_repl)
      for ((e, i) <- sectored_entries.zipWithIndex) when (waddr === i.U) {
        when (!ins_sectored_hit) { e.invalidate() }
        e.insert(refill_tag, 0.U, newEntry)
      }
    }
  }

  val entries = widthMap(w => VecInit(lookup_entries.map(_.getData(vpn(w)))))
  val normal_entries = widthMap(w => VecInit(ordinary_entries.map(_.getData(vpn(w)))))
  val nPhysicalEntries = 1 + special_entry.size + bypass_entry.size
  val ptw_ae_array = widthMap(w => Cat(false.B, entries(w).map(_.ae).asUInt))
  val priv_rw_ok   = widthMap(w => Mux(!priv_s || io.ptw.status.sum, entries(w).map(_.u).asUInt, 0.U) | Mux(priv_s, ~entries(w).map(_.u).asUInt, 0.U))
  val priv_x_ok    = widthMap(w => Mux(priv_s, ~entries(w).map(_.u).asUInt, entries(w).map(_.u).asUInt))
  val r_array      = widthMap(w => Cat(true.B, priv_rw_ok(w) & (entries(w).map(_.sr).asUInt | Mux(io.ptw.status.mxr, entries(w).map(_.sx).asUInt, 0.U))))
  val w_array      = widthMap(w => Cat(true.B, priv_rw_ok(w) & entries(w).map(_.sw).asUInt))
  val x_array      = widthMap(w => Cat(true.B, priv_x_ok(w)  & entries(w).map(_.sx).asUInt))
  val pr_array     = widthMap(w => Cat(Fill(nPhysicalEntries, prot_r(w))   , normal_entries(w).map(_.pr).asUInt) & ~ptw_ae_array(w))
  val pw_array     = widthMap(w => Cat(Fill(nPhysicalEntries, prot_w(w))   , normal_entries(w).map(_.pw).asUInt) & ~ptw_ae_array(w))
  val px_array     = widthMap(w => Cat(Fill(nPhysicalEntries, prot_x(w))   , normal_entries(w).map(_.px).asUInt) & ~ptw_ae_array(w))
  val eff_array    = widthMap(w => Cat(Fill(nPhysicalEntries, prot_eff(w)) , normal_entries(w).map(_.eff).asUInt))
  val c_array      = widthMap(w => Cat(Fill(nPhysicalEntries, cacheable(w)), normal_entries(w).map(_.c).asUInt))
  val paa_array    = widthMap(w => Cat(Fill(nPhysicalEntries, prot_aa(w))  , normal_entries(w).map(_.paa).asUInt))
  val pal_array    = widthMap(w => Cat(Fill(nPhysicalEntries, prot_al(w))  , normal_entries(w).map(_.pal).asUInt))
  val paa_array_if_cached = widthMap(w => paa_array(w) | Mux(usingAtomicsInCache.B, c_array(w), 0.U))
  val pal_array_if_cached = widthMap(w => pal_array(w) | Mux(usingAtomicsInCache.B, c_array(w), 0.U))
  val prefetchable_array  = widthMap(w => Cat((cacheable(w) && homogeneous(w)) << (nPhysicalEntries-1), normal_entries(w).map(_.c).asUInt))

  val misaligned = widthMap(w => (io.req(w).bits.vaddr & (UIntToOH(io.req(w).bits.size) - 1.U)).orR)
  val bad_va = widthMap(w => if (!usingVM || (minPgLevels == pgLevels && vaddrBits == vaddrBitsExtended)) false.B else vm_enabled(w) && {
    val nPgLevelChoices = pgLevels - minPgLevels + 1
    val minVAddrBits = pgIdxBits + minPgLevels * pgLevelBits
    (for (i <- 0 until nPgLevelChoices) yield {
      val mask = ((BigInt(1) << vaddrBitsExtended) - (BigInt(1) << (minVAddrBits + i * pgLevelBits - 1))).U
      val maskedVAddr = io.req(w).bits.vaddr & mask
      io.ptw.ptbr.additionalPgLevels === i.U && !(maskedVAddr === 0.U || maskedVAddr === mask)
    }).orR
  })

  val cmd_lrsc           = widthMap(w => usingAtomics.B && io.req(w).bits.cmd.isOneOf(M_XLR, M_XSC))
  val cmd_amo_logical    = widthMap(w => usingAtomics.B && isAMOLogical(io.req(w).bits.cmd))
  val cmd_amo_arithmetic = widthMap(w => usingAtomics.B && isAMOArithmetic(io.req(w).bits.cmd))
  val cmd_read           = widthMap(w => isRead(io.req(w).bits.cmd))
  val cmd_write          = widthMap(w => isWrite(io.req(w).bits.cmd))
  val cmd_write_perms    = widthMap(w => cmd_write(w) ||
    coreParams.haveCFlush.B && io.req(w).bits.cmd === M_FLUSH_ALL) // not a write, but needs write permissions

  val lrscAllowed = widthMap(w => Mux((usingDataScratchpad || usingAtomicsOnlyForIO).B, 0.U, c_array(w)))
  val ae_array = widthMap(w =>
    Mux(misaligned(w), eff_array(w), 0.U) |
    Mux(cmd_lrsc(w)  , ~lrscAllowed(w), 0.U))
  // physical entries, MSB first: the passthrough bit, the refill bypass entry (DTLBMissQueue), the special entry
  val ae_valid_array = widthMap(w => Cat(Cat(Seq(true.B) ++ bypass_entry.map(_ => true.B) ++ special_entry.map(_ => !do_refill)),
                                         Fill(normal_entries(w).size, true.B)))
  val ae_ld_array = widthMap(w => Mux(cmd_read(w), ae_array(w) | ~pr_array(w), 0.U))
  val ae_st_array = widthMap(w =>
    Mux(cmd_write_perms(w)   , ae_array(w) | ~pw_array(w), 0.U) |
    Mux(cmd_amo_logical(w)   , ~pal_array_if_cached(w), 0.U) |
    Mux(cmd_amo_arithmetic(w), ~paa_array_if_cached(w), 0.U))
  val must_alloc_array = widthMap(w =>
    Mux(cmd_amo_logical(w)   , ~paa_array(w), 0.U) |
    Mux(cmd_amo_arithmetic(w), ~pal_array(w), 0.U) |
    Mux(cmd_lrsc(w)          , ~0.U(pal_array(w).getWidth.W), 0.U))
  val ma_ld_array = widthMap(w => Mux(misaligned(w) && cmd_read(w) , ~eff_array(w), 0.U))
  val ma_st_array = widthMap(w => Mux(misaligned(w) && cmd_write(w), ~eff_array(w), 0.U))
  val pf_ld_array = widthMap(w => Mux(cmd_read(w)       , ~(r_array(w) | ptw_ae_array(w)), 0.U))
  val pf_st_array = widthMap(w => Mux(cmd_write_perms(w), ~(w_array(w) | ptw_ae_array(w)), 0.U))
  val pf_inst_array = widthMap(w => ~(x_array(w) | ptw_ae_array(w)))

  val tlb_hit = widthMap(w => real_hits(w).orR)
  val tlb_miss = widthMap(w => vm_enabled(w) && !bad_va(w) && !tlb_hit(w))

  for (w <- 0 until memWidth) {
    when (io.req(w).valid && vm_enabled(w)) {
      when (sector_hits(w).orR) { sectored_plru.access(OHToUInt(sector_hits(w))) }
      when (superpage_hits(w).orR) { superpage_plru.access(OHToUInt(superpage_hits(w))) }
    }
  }
  // Merge fix (DTLBReach64 + OrderGuard2 fast STA retry): the refilled entry becomes the most recently used one, so
  // the next walk never picks it as its victim (the victim is chosen when that walk starts, after this cycle). The
  // PLRU above only moves on hits: with the 64-entry DTLB full and no hits in between, every walk got the same victim,
  // and two requesters whose retries each reached the DTLB just after the other's refill (a younger store's STA retry
  // ahead of the walk's owner, which OrderGuard2 allows) evicted each other's fresh translation forever. Last connect:
  // it wins over a same-cycle hit touch above (lookups in the refill cycle report a miss anyway). (DTLBMissQueue: with
  // the PTQ the victim is chosen in the refill cycle, ins_* above, so this touch also covers back-to-back walks.)
  when (do_refill) {
    when (special_entry.nonEmpty.B && !io.ptw.resp.bits.homogeneous) {
      // the special entry has no replacement state
    } .elsewhen (io.ptw.resp.bits.level < (pgLevels-1).U) {
      superpage_plru.access(ins_superpage_addr)
    } .otherwise {
      sectored_plru.access(Mux(ins_sectored_hit, ins_sectored_hit_addr, ins_sectored_repl))
    }
  }

  // Superpages create the possibility that two entries in the TLB may match.
  // This corresponds to a software bug, but we can't return complete garbage;
  // we must return either the old translation or the new translation.  This
  // isn't compatible with the Mux1H approach.  So, flush the TLB and report
  // a miss on duplicate entries.
  val multipleHits = widthMap(w => PopCountAtLeast(real_hits(w), 2))

  // LSU registers this hint: the refill is usable when its retry reaches the TLB.
  io.miss_rdy := state === s_ready || (enableDTLBEarlyRetry.B && do_refill)
  for (w <- 0 until memWidth) {
    io.req(w).ready    := true.B
    io.resp(w).pf.ld   := (bad_va(w) && cmd_read(w)) || (pf_ld_array(w) & hits(w)).orR
    io.resp(w).pf.st   := (bad_va(w) && cmd_write_perms(w)) || (pf_st_array(w) & hits(w)).orR
    io.resp(w).pf.inst := bad_va(w) || (pf_inst_array(w) & hits(w)).orR
    io.resp(w).ae.ld   := (ae_valid_array(w) & ae_ld_array(w) & hits(w)).orR
    io.resp(w).ae.st   := (ae_valid_array(w) & ae_st_array(w) & hits(w)).orR
    io.resp(w).ae.inst := (ae_valid_array(w) & ~px_array(w)   & hits(w)).orR
    io.resp(w).ma.ld   := (ma_ld_array(w) & hits(w)).orR
    io.resp(w).ma.st   := (ma_st_array(w) & hits(w)).orR
    io.resp(w).ma.inst := false.B // this is up to the pipeline to figure out
    io.resp(w).cacheable    := (c_array(w) & hits(w)).orR
    io.resp(w).must_alloc   := (must_alloc_array(w) & hits(w)).orR
    io.resp(w).prefetchable := (prefetchable_array(w) & hits(w)).orR && edge.manager.managers.forall(m => !m.supportsAcquireB || m.supportsHint).B
    // DTLBMissQueue (refill bypass): in the refill cycle only a lookup of the refilling translation hits; every other
    // lookup is still forced to miss (the shared PMP/PMA checker is looking at the refill PPN)
    io.resp(w).miss  := (do_refill && !bypass_hit(w)) || tlb_miss(w) || multipleHits(w)
    io.resp(w).paddr := Cat(ppn(w), io.req(w).bits.vaddr(pgIdxBits-1, 0))
    io.resp(w).size := io.req(w).bits.size
    io.resp(w).cmd := io.req(w).bits.cmd
  }

  io.ptw.req.valid := state === s_request
  io.ptw.req.bits.valid := (if (ptqOn) true.B else !io.kill) // DTLBMissQueue: a queued walk is not owned by one request
  io.ptw.req.bits.bits.addr := r_refill_tag

  io.ptq_wait.foreach { pw => pw.valid := false.B; pw.bits := 0.U }
  io.ptq_full.foreach(_ := false.B)
  io.ptq_done              := 0.U
  io.ptq_flush             := false.B
  io.ptq_inflight.valid    := false.B
  io.ptq_inflight.bits     := 0.U
  io.ptq_inflight_done     := false.B
  io.ptq_inflight_done_next := false.B

  if (usingVM) {
    val sfence = io.sfence.valid
    if (!ptqOn) { // DTLBMissQueue: with the PTQ, walks start from the queue below
      for (w <- 0 until memWidth) {
        when (io.req(w).fire && tlb_miss(w) && state === s_ready) {
          state := s_request
          r_refill_tag := vpn(w)

          r_superpage_repl_addr := replacementEntry(superpage_entries, superpage_plru.way)
          r_sectored_repl_addr  := replacementEntry(sectored_entries, sectored_plru.way)
          r_sectored_hit_addr   := OHToUInt(sector_hits(w))
          r_sectored_hit        := sector_hits(w).orR
        }
      }
    }
    when (state === s_request) {
      when (sfence) { state := s_ready }
      when (io.ptw.req.ready) { state := Mux(sfence, s_wait_invalidate, s_wait) }
      if (!ptqOn) { when (io.kill) { state := s_ready } }
    }
    when (state === s_wait && sfence) {
      state := s_wait_invalidate
    }
    when (io.ptw.resp.valid) {
      state := s_ready
    }

    //-------------------------------------------------------------
    // DTLBMissQueue: pending-translation queue (PTQ)
    //-------------------------------------------------------------
    // Every genuine miss (no entry hits and this cycle's refill does not cover the VPN) of a request on any pipe merges
    // into the pending entry of its VPN or allocates a free entry (at most one allocation per cycle; a later pipe with
    // the same VPN merges into it). The oldest unsent entry (age matrix) is sent to the walker whenever it is free:
    // in s_ready (a miss with an idle walker and an empty queue starts its walk at once, as before) and in the previous
    // walk's response cycle, so the next request is presented one cycle after each response. A response completes the
    // in-flight entry and every queued entry whose VPN it covers (a superpage, or a fault at a non-leaf level), so no VPN
    // is walked twice into two TLB entries. Entries are not owned by a uop: a wrong-path entry completes as a harmless
    // fill. sfence drops every entry (the in-flight response, if any, is then dropped by invalidate_refill).
    if (ptqOn) {
      val ptq_valid    = RegInit(VecInit(Seq.fill(ptqN)(false.B)))
      val ptq_sent     = Reg(Vec(ptqN, Bool()))
      val ptq_vpn      = Reg(Vec(ptqN, UInt(vpnBits.W)))
      val ptq_older    = Reg(Vec(ptqN, UInt(ptqN.W)))  // ptq_older(k)(j): valid entry j was allocated before entry k
      val ptq_inflight = RegInit(0.U.asTypeOf(Valid(UInt(ptqIdxW.W))))

      // completions: the in-flight entry on its response, and the queued entries that response covers
      // (ParallelWalk: the in-flight entries are the valid sent ones; a response completes the one with its VPN)
      val inflight_vec  = VecInit((0 until ptqN).map(k => ptq_valid(k) && ptq_sent(k)))
      val resp_hit      = VecInit((0 until ptqN).map(k => inflight_vec(k) && ptq_vpn(k) === io.ptw.resp.bits.vpn))
      if (multiWalk) { ptq_resp_match := resp_hit.asUInt.orR }
      val inflight_done = if (multiWalk) io.ptw.resp.valid && resp_hit.asUInt.orR
                          else io.ptw.resp.valid && ptq_inflight.valid
      val covered       = VecInit((0 until ptqN).map(k => ptq_valid(k) && !ptq_sent(k) && refill_entry.hit(ptq_vpn(k))))
      val done_now      = (if (multiWalk) Mux(io.ptw.resp.valid, resp_hit.asUInt, 0.U(ptqN.W))
                           else Mux(inflight_done, UIntToOH(ptq_inflight.bits, ptqN), 0.U(ptqN.W))) | covered.asUInt

      // merge / allocate (a completing entry is no merge target)
      val ptq_miss  = widthMap(w => io.req(w).fire && vm_enabled(w) && tlb_miss(w) && !refill_match(w) && !sfence && !io.kill)
      val free      = ~ptq_valid.asUInt
      val alloc_idx = PriorityEncoder(free)
      var alloc_any = false.B
      var alloc_vpn = 0.U(vpnBits.W)
      for (w <- 0 until memWidth) {
        val old_hit  = VecInit((0 until ptqN).map(k => ptq_valid(k) && !done_now(k) && ptq_vpn(k) === vpn(w)))
        val new_hit  = alloc_any && alloc_vpn === vpn(w)
        val do_alloc = ptq_miss(w) && !old_hit.asUInt.orR && !new_hit && !alloc_any && free.orR
        io.ptq_wait(w).valid := ptq_miss(w) && (old_hit.asUInt.orR || new_hit || do_alloc)
        io.ptq_wait(w).bits  := Mux(old_hit.asUInt.orR, OHToUInt(old_hit), alloc_idx)
        io.ptq_full(w)       := ptq_miss(w) && !(old_hit.asUInt.orR || new_hit || do_alloc)
        alloc_vpn = Mux(do_alloc, vpn(w), alloc_vpn)
        alloc_any = alloc_any || do_alloc
      }

      // send: the oldest unsent entry not completing now, else this cycle's allocation
      val send_cand   = VecInit((0 until ptqN).map(k => ptq_valid(k) && !ptq_sent(k) && !done_now(k)))
      val send_oldest = VecInit((0 until ptqN).map(k => send_cand(k) && (ptq_older(k) & send_cand.asUInt) === 0.U))
      val send_old    = send_cand.asUInt.orR
      val walker_free = !sfence && (state === s_ready || (io.ptw.resp.valid && state.isOneOf(s_wait, s_wait_invalidate)))
      val ptq_go      = walker_free && (send_old || alloc_any)
      val go_idx      = Mux(send_old, PriorityEncoder(send_oldest.asUInt), alloc_idx)
      val go_vpn      = Mux(send_old, ptq_vpn(PriorityEncoder(send_oldest.asUInt)), alloc_vpn)

      for (k <- 0 until ptqN) {
        when (done_now(k)) { ptq_valid(k) := false.B }
      }
      when (inflight_done) { ptq_inflight.valid := false.B }
      when (alloc_any) {
        for (k <- 0 until ptqN) {
          // the new entry is the youngest: every valid entry is older than it, and it is older than none
          ptq_older(k) := Mux(alloc_idx === k.U, ptq_valid.asUInt, ptq_older(k) & ~UIntToOH(alloc_idx, ptqN))
        }
        ptq_valid(alloc_idx) := true.B
        ptq_sent(alloc_idx)  := false.B
        ptq_vpn(alloc_idx)   := alloc_vpn
      }
      if (multiWalk) {
        // ParallelWalk: the oldest unsent entry goes to the PTW whenever fewer than walkLimit walks are in flight (the
        // PTW takes it when its FSM is free and no leaf slot walks the same VPN); the TLB's walk state stays s_ready
        val send_idx = PriorityEncoder(send_oldest.asUInt)
        io.ptw.req.valid          := send_old && PopCount(inflight_vec) < walkLimit.U && !sfence
        io.ptw.req.bits.valid     := true.B
        io.ptw.req.bits.bits.addr := ptq_vpn(send_idx)
        when (io.ptw.req.fire) { ptq_sent(send_idx) := true.B }
      } else {
        when (ptq_go) {
          ptq_sent(go_idx)        := true.B
          ptq_inflight.valid      := true.B
          ptq_inflight.bits       := go_idx
          state                   := s_request // last connect: wins over the response's s_ready above
          r_refill_tag            := go_vpn
        }
      }
      when (sfence) {
        ptq_valid.foreach(_ := false.B)
        ptq_inflight.valid := false.B
      }

      io.ptq_done             := done_now
      io.ptq_flush            := sfence
      if (multiWalk) {
        // ParallelWalk: the oldest in-flight entry (the LSU's refill-bypass pre-selection), and whether the response
        // completes the entry it presented last cycle (the one that selection matched)
        val oldest_inflight = VecInit((0 until ptqN).map(k => inflight_vec(k) && (ptq_older(k) & inflight_vec.asUInt) === 0.U))
        io.ptq_inflight.valid := inflight_vec.asUInt.orR
        io.ptq_inflight.bits  := PriorityEncoder(oldest_inflight.asUInt)
        io.ptq_inflight_done  := RegNext(io.ptq_inflight.valid && !sfence, false.B) && io.ptw.resp.valid &&
                                 resp_hit(RegNext(io.ptq_inflight.bits))
        // TimingFwdRetryReg: the same a cycle ahead. The named entry stays in flight into the next cycle unless an sfence
        // drops it or this cycle completes it (done_now); its VPN does not change.
        io.ptq_inflight_done_next := io.ptq_inflight.valid && !sfence && !done_now(io.ptq_inflight.bits) &&
                                     io.ptw_resp_next.valid && ptq_vpn(io.ptq_inflight.bits) === io.ptw_resp_next.bits
      } else {
        io.ptq_inflight.valid   := ptq_inflight.valid
        io.ptq_inflight.bits    := ptq_inflight.bits
        io.ptq_inflight_done    := inflight_done
      }
    }

    when (sfence) {
      for (w <- 0 until memWidth) {
        assert(!io.sfence.bits.rs1 || (io.sfence.bits.addr >> pgIdxBits) === vpn(w))
        for (e <- all_entries) {
          when (io.sfence.bits.rs1) { e.invalidateVPN(vpn(w)) }
          .elsewhen (io.sfence.bits.rs2) { e.invalidateNonGlobal() }
          .otherwise { e.invalidate() }
        }
      }
    }
    when (multipleHits.orR || reset.asBool) {
      all_entries.foreach(_.invalidate())
    }
  }

  def replacementEntry(set: Seq[Entry], alt: UInt) = {
    val valids = set.map(_.valid.orR).asUInt
    Mux(valids.andR, alt, PriorityEncoder(~valids))
  }


}
