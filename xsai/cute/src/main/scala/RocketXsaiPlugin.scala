package freechips.rocketchip.system

import chisel3._
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.ValName
import org.chipsalliance.diplomacy.bundlebridge.BundleBridgeSource
import freechips.rocketchip.tile.{RocketExtCoreIO, RocketExtDecodeRow, RocketExtPlugin, RocketTile, RocketTileModuleImp}

/**
 * Rocket XSAI/CUTE Core Extension Plugin, mirroring XiangShan-if's XsaiCorePlugin.
 * Connects RocketDecoupledUnit to RocketCore via RocketExtCoreIO, and exposes
 * the narrow CuteLinkIO across the RocketTile -> RocketL2 boundary via BundleBridge.
 */
class RocketXsaiPlugin(val params: RocketXsaiParams = RocketXsaiParams()) extends RocketExtPlugin {
  override def name: String = "Rocket-XSAI-CUTE"
  override def enableExtExec: Boolean = true
  override def enableExtCsr: Boolean = true
  override def enableMstatusMS: Boolean = true

  private var linkSrc: Option[BundleBridgeSource[CuteLinkIO]] = None

  def linkSource: BundleBridgeSource[CuteLinkIO] = linkSrc.getOrElse(
    throw new IllegalStateException("Rocket tile must create the CUTE link before L2 attachment"))

  override def decodeTable(implicit p: Parameters): Seq[RocketExtDecodeRow] =
    AmuInstructions.buildDecodeTable

  override def onTileLazyElaborated(tile: RocketTile)(implicit p: Parameters): Unit = {
    implicit val valName: ValName = ValName("xsai_cute_link_src")
    require(linkSrc.isEmpty, "CUTE supports a single Rocket tile")
    linkSrc = Some(BundleBridgeSource(() => new CuteLinkIO))
  }

  override def onTileImpElaborated(tile: RocketTileModuleImp, extIO: RocketExtCoreIO)(implicit p: Parameters): Unit = {
    val du = Module(new RocketDecoupledUnit(params)).suggestName("xsai_decoupled_unit")
    du.io.ext <> extIO

    val link = linkSource.out.head._1
    link.cmd           <> du.io.cuteCmd
    du.io.cuteFeedback <> link.feedback
  }
}
