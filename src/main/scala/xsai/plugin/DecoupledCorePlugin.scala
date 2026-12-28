package xsai.plugin

import chisel3._
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.ValName
import org.chipsalliance.diplomacy.bundlebridge.BundleBridgeSource
import freechips.rocketchip.tile.{RocketExtCoreIO, RocketExtDecodeRow, RocketExtPlugin, RocketTile, RocketTileModuleImp}
import xsai.du.{DecoupledUnit, DuExtensionIO, DuParams}

/** Accelerator-agnostic specification passed from the system top level to DecoupledCorePlugin. */
case class DecoupledCoreSpec[T <: Data](
  pluginName:      String,
  cmdGen:          () => T,
  decodeRows:      Seq[RocketExtDecodeRow],
  decodeOp:        UInt => UInt,
  isExtCsr:        UInt => Bool,
  duParams:        DuParams,
  uTlbEntries:     Int     = 16,
  enableMstatusMS: Boolean = true,
)

/**
 * Accelerator-agnostic Rocket Core Extension Plugin.
 *
 * Instantiates only the generic `DecoupledUnit` and `RocketMmuAdapter` inside `RocketTile`,
 * and exposes `DuExtensionIO[T]` across the tile boundary via `BundleBridgeSource` so the
 * specific accelerator subsystem is connected at the top level.
 */
class DecoupledCorePlugin[T <: Data](val spec: DecoupledCoreSpec[T]) extends RocketExtPlugin {
  override def name: String = spec.pluginName
  override def enableExtExec: Boolean = true
  override def enableExtCsr: Boolean = true
  override def enableMstatusMS: Boolean = spec.enableMstatusMS

  private var accelSrc: Option[BundleBridgeSource[DuExtensionIO[T]]] = None

  def accelSource: BundleBridgeSource[DuExtensionIO[T]] = accelSrc.getOrElse(
    throw new IllegalStateException("Rocket tile must create the DecoupledUnit port before top-level attachment")
  )

  override def decodeTable(implicit p: Parameters): Seq[RocketExtDecodeRow] =
    spec.decodeRows

  override def onTileLazyElaborated(tile: RocketTile)(implicit p: Parameters): Unit = {
    implicit val valName: ValName = ValName("xsai_du_accel_src")
    require(accelSrc.isEmpty, "DecoupledCorePlugin supports a single Rocket tile")
    tile.nPTWPorts += 1
    accelSrc = Some(BundleBridgeSource(() => new DuExtensionIO(spec.cmdGen(), spec.duParams.protocol)))
  }

  override def onTileImpElaborated(tile: RocketTileModuleImp, extIO: RocketExtCoreIO)(implicit p: Parameters): Unit = {
    val du = Module(new DecoupledUnit(spec.cmdGen(), spec.duParams)).suggestName("xsai_decoupled_unit")
    val csr = extIO.csr
    csr.decHit := spec.isExtCsr(csr.decAddr)
    du.io.extCsr.addr := csr.addr
    du.io.extCsr.wen := csr.wen
    du.io.extCsr.wdata := csr.wdata
    du.io.extCsr.mstatusMsOff := csr.mstatusMsOff
    du.io.extCsr.vsstatusMsOff := csr.vsstatusMsOff
    du.io.extCsr.virtMode := csr.virtMode
    csr.hit := du.io.extCsr.hit
    csr.rdata := du.io.extCsr.rdata
    csr.setMs := du.io.extCsr.setMs
    du.io.hartId := extIO.hartId
    du.io.storesEmpty := extIO.dmemOrdered
    du.io.retire.commit(0).valid := extIO.commit
    du.io.retire.commit(0).bits := 0.U
    du.io.retire.pc(0) := extIO.exec.req.bits.pc
    du.io.retire.redirect.valid := extIO.abort
    du.io.retire.redirect.bits := 0.U
    du.io.retire.flushSelf := true.B
    du.io.exec.abort := extIO.abort
    du.io.sfence := tile.core.io.imem.sfence.valid

    // WB replays until a response is available. Issue once and retain an
    // asynchronous completion across the bubbles before the next WB attempt.
    val wb = extIO.exec
    val exec = du.io.exec
    val outstanding = RegInit(false.B)
    val completed = RegInit(false.B)
    val result = Reg(chiselTypeOf(exec.resp.bits))
    exec.req.valid := wb.req.valid && !outstanding
    exec.req.bits.tag := 0.U
    exec.req.bits.seqId := 0.U
    exec.req.bits.fuOpType := spec.decodeOp(wb.req.bits.inst)
    exec.req.bits.raw25 := wb.req.bits.inst(31, 7)
    exec.req.bits.rs1Data := wb.req.bits.rs1
    exec.req.bits.rs2Data := wb.req.bits.rs2
    wb.resp.valid := completed || exec.resp.valid
    val response = Mux(completed, result, exec.resp.bits)
    wb.resp.bits.rdData := response.rdData
    wb.resp.bits.illegalInstr := response.illegalInstr
    wb.resp.bits.virtualInstr := response.virtualInstr
    wb.resp.bits.accessFault := response.accessFault
    wb.resp.bits.pageFault := response.pageFault
    wb.resp.bits.guestPageFault := response.guestPageFault
    wb.resp.bits.isStore := response.isStore
    when(exec.req.fire) { outstanding := true.B }
    when(exec.resp.valid && !wb.req.valid) {
      completed := true.B
      result := exec.resp.bits
    }
    when(extIO.abort || (wb.req.valid && wb.resp.valid)) {
      outstanding := false.B
      completed := false.B
    }

    val mmu = Module(new RocketMmuAdapter(spec.uTlbEntries)(tile.outer.dcache.node.edges.out.head, p))
    mmu.io.port <> du.io.translation
    mmu.io.abort := extIO.abort
    mmu.io.sfence := tile.core.io.imem.sfence
    tile.ptwPorts += mmu.io.ptw

    accelSource.out.head._1 <> du.io.accel
  }
}
