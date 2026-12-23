// Generic low-intrusion core extension plugin framework for Rocket,
// inspired by XiangShan-if's CoreExtPlugin architecture.

package freechips.rocketchip.tile

import freechips.rocketchip.rocket.Causes
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.{Field, Parameters}

/** Single custom-instruction decode entry provided by a RocketExtPlugin. */
case class RocketExtDecodeRow(
  pat: BitPat,
  src1Ren: Boolean = false,
  src2Ren: Boolean = false,
  rfWen: Boolean = false,
)

/** In-order WB-stage execution request from RocketCore to an extension unit. */
class RocketExtExecReq(xLen: Int) extends Bundle {
  val inst = UInt(32.W)
  val rs1  = UInt(xLen.W)
  val rs2  = UInt(xLen.W)
  val pc   = UInt(xLen.W)
}

/** Combinational same-cycle response from an extension unit to RocketCore WB stage.
  * When resp.valid is false while req.valid is true, RocketCore replays the instruction.
  */
class RocketExtExecResp(xLen: Int) extends Bundle {
  val rdData         = UInt(xLen.W)
  val illegalInstr   = Bool()
  val virtualInstr   = Bool()
  val accessFault    = Bool()
  val pageFault      = Bool()
  val guestPageFault = Bool()
  val isStore        = Bool()

  def hasException: Bool =
    illegalInstr || virtualInstr || accessFault || pageFault || guestPageFault

  def cause: UInt = PriorityMux(Seq(
    illegalInstr -> Causes.illegal_instruction.U,
    virtualInstr -> Causes.virtual_instruction.U,
    guestPageFault -> Mux(isStore, Causes.store_guest_page_fault.U, Causes.load_guest_page_fault.U),
    pageFault -> Mux(isStore, Causes.store_page_fault.U, Causes.load_page_fault.U),
    accessFault -> Mux(isStore, Causes.store_access.U, Causes.load_access.U)
  ))
}

class RocketExtExecIO(xLen: Int) extends Bundle {
  val req  = Valid(new RocketExtExecReq(xLen))
  val resp = Flipped(Valid(new RocketExtExecResp(xLen)))

  def replay: Bool = req.valid && !resp.valid
  def exception: Bool = req.valid && resp.valid && resp.bits.hasException
}

/** External CSR mirroring and mstatus.MS context status interface. */
class RocketExtCsrIO(xLen: Int) extends Bundle {
  // ID-stage address lookup for csr_exists and MS permission check
  val decAddr       = Output(UInt(12.W))
  val decHit        = Input(Bool())
  // WB-stage read/write access
  val addr          = Output(UInt(12.W))
  val wen           = Output(Bool())
  val wdata         = Output(UInt(xLen.W))
  val rdata         = Input(UInt(xLen.W))
  val hit           = Input(Bool())
  // mstatus.MS / vsstatus.MS state & updates
  val mstatusMsOff  = Output(Bool())
  val vsstatusMsOff = Output(Bool())
  val virtMode      = Output(Bool())
  val setMs         = Flipped(Valid(UInt(2.W)))
}

/** Combined core-to-extension bundle exposed on RocketCore when a plugin is active. */
class RocketExtCoreIO(xLen: Int) extends Bundle {
  val exec        = new RocketExtExecIO(xLen)
  val csr         = new RocketExtCsrIO(xLen)
  // A replay keeps the current request live until retirement or a trap.
  val commit      = Output(Bool())
  val abort       = Output(Bool())
  val dmemOrdered = Output(Bool())
  val hartId      = Output(UInt(xLen.W))
}

/** Generic plugin trait attached via RocketExtPluginsKey. */
trait RocketExtPlugin {
  def name: String
  def enableExtExec: Boolean = false
  def enableExtCsr: Boolean = false
  def enableMstatusMS: Boolean = false
  final def enabled: Boolean = enableExtExec || enableExtCsr || enableMstatusMS

  def decodeTable(implicit p: Parameters): Seq[RocketExtDecodeRow] = Nil

  def onTileLazyElaborated(tile: RocketTile)(implicit p: Parameters): Unit = {}
  def onTileImpElaborated(tile: RocketTileModuleImp, extIO: RocketExtCoreIO)(implicit p: Parameters): Unit = {}
}

case object RocketExtPluginsKey extends Field[Seq[RocketExtPlugin]](Nil)
