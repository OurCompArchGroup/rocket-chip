package xsai.plugin

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.devices.debug.DebugModuleKey
import freechips.rocketchip.rocket.{PMAChecker, PMP, PMPChecker, PRV, SFenceReq, TLBPTWIO, TLBPageLookup}
import freechips.rocketchip.subsystem.CacheBlockBytes
import freechips.rocketchip.tile.CoreModule
import freechips.rocketchip.tilelink.TLEdgeOut
import xsai.mmu.MmuIO

/** PTW-backed adapter for XSAISubSys's MmuIO.
  *
  * Tracks one translation at a time and checks page permissions, PMA and PMP.
  * XSAISubSys caches authorized translations in its ExtTLB.
  */
class RocketMmuAdapter(paBits: Int)(implicit edge: TLEdgeOut, p: Parameters) extends CoreModule()(p) {
  require(
    paBits >= paddrBits,
    s"DU PA width ($paBits) must cover Rocket PA width ($paddrBits)"
  )

  val io = IO(new Bundle {
    val port = Flipped(new MmuIO(paBits))
    val sfence = Flipped(Valid(new SFenceReq))
    val ptw = new TLBPTWIO
    val abort = Input(Bool())
  })

  // Invalidate the ExtTLB on fences and changes to the translation context.
  private val status = io.ptw.status
  private val ctx =
    if (usingHypervisor)
      Cat(
        io.ptw.ptbr.asUInt,
        io.ptw.vsatp.asUInt,
        io.ptw.hgatp.asUInt,
        status.dprv,
        status.dv,
        status.debug,
        status.sum,
        status.mxr,
        io.ptw.gstatus.sum,
        io.ptw.gstatus.mxr,
      )
    else
      Cat(io.ptw.ptbr.asUInt, status.dprv, status.dv, status.debug, status.sum, status.mxr)
  private val initialized = RegNext(true.B, false.B)
  private val ctxChanged = initialized && ctx =/= RegNext(ctx)

  io.port.flush := io.sfence.valid || ctxChanged
  private val stop = io.abort || io.port.flush

  // Hold the accepted request and keep the reply stable until consumed.
  private val idle :: walkReq :: walkWait :: reply :: Nil = Enum(4)
  private val state = RegInit(idle)
  private val discard = RegInit(false.B)
  private val req = RegEnable(io.port.req.bits, io.port.req.fire)
  private val data = Reg(chiselTypeOf(io.port.resp.bits))

  io.port.req.ready := state === idle && !stop
  io.port.resp.valid := state === reply
  io.port.resp.bits := data

  // Select the active translation stages and validate the full input address.
  private val priv = status.dprv
  private val priv_v = usingHypervisor.B && status.dv
  private val priv_s = priv(0)
  private val priv_uses_vm = priv <= PRV.S.U
  private val satp = Mux(priv_v, io.ptw.vsatp, io.ptw.ptbr)
  private val stage1_en = usingVM.B && satp.mode(satp.mode.getWidth - 1)
  private val vstage1_en = usingHypervisor.B && priv_v && io.ptw.vsatp.mode(io.ptw.vsatp.mode.getWidth - 1)
  private val stage2_en = usingHypervisor.B && priv_v && io.ptw.hgatp.mode(io.ptw.hgatp.mode.getWidth - 1)
  private val vm_enabled = (stage1_en || stage2_en) && priv_uses_vm

  private def badVA(guestPA: Boolean): Bool = {
    val additionalPgLevels = (if (guestPA) io.ptw.hgatp else satp).additionalPgLevels
    val extraBits = if (guestPA) hypervisorExtraAddrBits else 0
    val signed = !guestPA
    val nPgLevelChoices = pgLevels - minPgLevels + 1
    val minVAddrBits = pgIdxBits + minPgLevels * pgLevelBits + extraBits
    (for (i <- 0 until nPgLevelChoices) yield {
      val shift = minVAddrBits + i * pgLevelBits - (if (signed) 1 else 0)
      val mask = ((BigInt(1) << 64) - (BigInt(1) << shift)).U(64.W)
      val maskedVAddr = req.vaddr & mask
      additionalPgLevels === i.U && !(maskedVAddr === 0.U || (signed.B && maskedVAddr === mask))
    }).reduce(_ || _)
  }
  private val bad_gpa =
    if (!usingHypervisor) false.B
    else vm_enabled && !stage1_en && badVA(true)
  private val bad_va =
    if (!usingVM) false.B
    else vm_enabled && stage1_en && badVA(false)
  private val needsWalk = vm_enabled && !bad_va && !bad_gpa

  // Issue a PTW request only for valid addresses that require translation.
  private val vpn = req.vaddr(vpnBits + pgIdxBits - 1, pgIdxBits)
  io.ptw.customCSRs := DontCare
  io.ptw.req.valid := state === walkReq && needsWalk && !stop
  io.ptw.req.bits.valid := true.B
  io.ptw.req.bits.bits.addr := vpn
  io.ptw.req.bits.bits.vstage1 := vstage1_en
  io.ptw.req.bits.bits.stage2 := stage2_en
  io.ptw.req.bits.bits.need_gpa := false.B

  // For superpages, take the lower PPN fields from the request VPN.
  private val ptwResp = io.ptw.resp.bits
  private val pte = ptwResp.pte
  private val resolvedPpn = if (usingVM) {
    val supervisorVPNBits = pgLevels * pgLevelBits
    val rawPpn = pte.ppn(ppnBits - 1, 0)
    var res = rawPpn >> (pgLevelBits * (pgLevels - 1))
    for (j <- 1 until pgLevels) {
      val ignore = ptwResp.level < j.U
      res = Cat(
        res,
        (Mux(ignore, vpn, 0.U) | rawPpn)(
          supervisorVPNBits - j * pgLevelBits - 1,
          supervisorVPNBits - (j + 1) * pgLevelBits,
        ),
      )
    }
    res
  } else {
    0.U(ppnBits.W)
  }

  // Check physical access permissions for both translated and direct addresses.
  private val doRefill = usingVM.B && state === walkWait && io.ptw.resp.valid
  private val mpuPhysAddr = Mux(doRefill, Cat(resolvedPpn, req.vaddr(pgIdxBits - 1, 0)), req.vaddr(paddrBits - 1, 0))
  private val mpuPriv = Mux[UInt](usingVM.B && doRefill, PRV.S.U, Cat(status.debug, priv))

  private val pmp = Module(new PMPChecker(3))
  pmp.io.addr := mpuPhysAddr
  pmp.io.size := 0.U
  pmp.io.pmp := (io.ptw.pmp: Seq[PMP])
  pmp.io.prv := mpuPriv

  private val pma = Module(new PMAChecker(edge.manager)(p))
  pma.io.paddr := mpuPhysAddr
  private val denyDebug =
    mpuPriv <= PRV.M.U && p(DebugModuleKey).map(dmp => dmp.address.contains(mpuPhysAddr)).getOrElse(false.B)
  private val protR = pma.io.resp.r && !denyDebug && pmp.io.r
  private val protW = pma.io.resp.w && !denyDebug && pmp.io.w

  // Combine page permissions and PTW faults for the requested access type.
  private val sum = Mux(priv_v, io.ptw.gstatus.sum, status.sum)
  private val mxr = status.mxr || (priv_v && io.ptw.gstatus.mxr)
  private val privRwOk = Mux(priv_s, !pte.u || sum, pte.u)
  private val aeStage2 = ptwResp.ae_final && ptwResp.gpa_is_pte && stage2_en
  private val stage1Bypass = usingHypervisor.B && (!stage1_en || aeStage2)
  private val rOk = (privRwOk && (pte.sr() || (mxr && pte.sx()))) || stage1Bypass
  private val wOk = (privRwOk && pte.sw()) || stage1Bypass
  private val stage2Bypass = !stage2_en
  private val hrOk = ptwResp.hr || (status.mxr && ptwResp.hx) || stage2Bypass
  private val hwOk = ptwResp.hw || stage2Bypass
  private val prOk = protR && !(ptwResp.ae_ptw || ptwResp.ae_final)
  private val pwOk = protW && !(ptwResp.ae_ptw || ptwResp.ae_final)

  private val walkAf = Mux(req.store, !pwOk, !prOk)
  private val walkPf = ((Mux(req.store, !wOk, !rOk) && !ptwResp.ae_ptw) || ptwResp.pf) && !ptwResp.gf
  private val walkGf = priv_v && ((Mux(req.store, !hwOk, !hrOk) || ptwResp.gf) && !ptwResp.ae_ptw)

  // Allow ExtTLB refills only for homogeneous, cacheable Sv39 pages without PMP or virtualization.
  private val page =
    TLBPageLookup(edge.manager.managers, xLen, p(CacheBlockBytes), BigInt(1) << pgIdxBits, 8)(mpuPhysAddr)
  private val ordinary = io.ptw.pmp.isEmpty.B && !status.debug && !priv_v &&
    priv_uses_vm && io.ptw.ptbr.mode === 8.U && page.homogeneous && page.c

  // Drain an accepted walk before reporting cancellation to the DU.
  when(io.port.req.fire) {
    state := walkReq
    discard := false.B
  }

  when(state === walkReq) {
    when(stop) {
      data := 0.U.asTypeOf(data)
      data.cancelled := true.B
      state := reply
    }.elsewhen(!needsWalk) {
      data := 0.U.asTypeOf(data)
      data.paddr := mpuPhysAddr
      data.fault.af := !vm_enabled && Mux(req.store, !protW, !protR)
      data.fault.pf := bad_va
      data.fault.gpf := bad_gpa
      data.allowExtTlbRefill := false.B
      data.cancelled := false.B
      state := reply
    }.elsewhen(io.ptw.req.fire) {
      state := walkWait
    }
  }

  when(state === walkWait) {
    when(stop) { discard := true.B }
    when(io.ptw.resp.valid) {
      when(stop || discard) {
        data := 0.U.asTypeOf(data)
        data.cancelled := true.B
      }.otherwise {
        data.paddr := mpuPhysAddr
        data.fault.af := walkAf
        data.fault.pf := walkPf
        data.fault.gpf := walkGf
        data.allowExtTlbRefill := ordinary && !(walkAf || walkPf || walkGf)
        data.cancelled := false.B
      }
      discard := false.B
      state := reply
    }
  }

  when(io.port.resp.fire) {
    state := idle
  }
}
