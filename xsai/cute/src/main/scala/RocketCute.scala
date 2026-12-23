package freechips.rocketchip.system

import chisel3._
import chisel3.util.{Arbiter, DecoupledIO}
import org.chipsalliance.cde.config.{Config, Parameters}
import org.chipsalliance.diplomacy.ValName
import org.chipsalliance.diplomacy.bundlebridge.BundleBridgeSink
import org.chipsalliance.diplomacy.lazymodule._
import freechips.rocketchip.tile.RocketExtPluginsKey
import freechips.rocketchip.tilelink.TLNode
import xsai.plugin.XsaiCorePlugin
import xscache.coupledL2.{CoupledL2, MatrixDataBundle}
import utility.{ChiselDB, Constantin}
import cute.{CuteDebugParams, CuteParams, CuteParamsKey, CuteProfile, MatrixDataIO}

class RocketCutePort(plugin: XsaiCorePlugin) extends RocketL2MatrixPort {
  def connect(l2: CoupledL2, upstream: TLNode)(implicit p: Parameters): Unit = {
    val adapter = LazyModule(new RocketCuteAdapter(enableDifftest = plugin.params.enableDifftest))
    val sink = {
      implicit val valName: ValName = ValName("xsai_cute_link_sink")
      BundleBridgeSink[CuteLinkIO]()
    }
    sink := plugin.linkSource
    adapter.tlNodes.foreach { node => upstream :=* node }

    InModuleBody {
      val cute = adapter.module
      val link = sink.in.head._1
      cute.io.cmd <> link.cmd
      link.feedback <> cute.io.feedback
      cute.io.hartId := 0.U

      connectMatrixData(l2.module.io.matrixDataOut.get, cute.io.matrixDataIn)
    }
  }

  // Keep consecutive L2 banks together, giving the first ports any extra banks.
  private def connectMatrixData(
    banks: Seq[DecoupledIO[MatrixDataBundle]],
    ports: Seq[DecoupledIO[MatrixDataIO]]
  ): Unit = {
    require(ports.nonEmpty)
    val perPort = banks.size / ports.size
    val extra = banks.size % ports.size
    def start(i: Int): Int = i * perPort + i.min(extra)

    for ((port, i) <- ports.zipWithIndex) {
      val group = banks.slice(start(i), start(i + 1))
      if (group.isEmpty) {
        port.valid := false.B
        port.bits := DontCare
      } else {
        val source = if (group.size == 1) group.head else {
          val arb = Module(new Arbiter(chiselTypeOf(group.head.bits), group.size))
          arb.io.in.zip(group).foreach { case (in, bank) => in <> bank }
          arb.io.out
        }
        port.valid := source.valid
        port.bits.data := source.bits.data.data
        port.bits.source := source.bits.sourceId
        source.ready := port.ready
      }
    }
  }
}

class RocketCuteConfig(xsaiParams: RocketXsaiParams = RocketXsaiParams()) extends Config({
  val plugin = new XsaiCorePlugin(xsaiParams)
  val tensorMN = xsaiParams.maxTileM.max(xsaiParams.maxTileN)
  new Config((site, here, up) => {
    case RocketL2MatrixPortKey => Some(new RocketCutePort(plugin))
    case RocketExtPluginsKey => up(RocketExtPluginsKey) :+ plugin
    case CuteParamsKey => CuteParams(
      profile = CuteProfile.Default.copy(
        Tensor_MN = tensorMN,
        Tensor_K = xsaiParams.maxTileK,
        MsyncRegs = xsaiParams.numSyncRegs,
        Debug = CuteDebugParams.NoDebug,
      ),
      L2NBanks = RocketL2.l2Banks,
      EnableDifftest = xsaiParams.enableDifftest,
      EnableMatrixPrefetch = false,
    )
  })
} ++ new RocketL2Config)

object RocketCuteMain {
  def main(args: Array[String]): Unit = {
    ChiselDB.init(false)
    Constantin.init(false)
    FuzzMain.generate(args, new RocketCuteConfig)
  }
}
