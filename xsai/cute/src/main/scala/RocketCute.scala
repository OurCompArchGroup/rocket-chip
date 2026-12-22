package freechips.rocketchip.system

import chisel3._
import chisel3.util.Arbiter
import org.chipsalliance.cde.config.{Config, Parameters}
import org.chipsalliance.diplomacy.ValName
import org.chipsalliance.diplomacy.bundlebridge.BundleBridgeSink
import org.chipsalliance.diplomacy.lazymodule._
import freechips.rocketchip.tile.RocketExtPluginsKey
import freechips.rocketchip.tilelink.TLNode
import xscache.coupledL2.CoupledL2
import utility.{ChiselDB, Constantin}
import cute.{CuteDebugParams, CuteParams, CuteParamsKey, CuteProfile}

class RocketCutePort(plugin: RocketXsaiPlugin) extends RocketL2MatrixPort {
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

      // Connect XSAICache 512-bit MatrixDataOut channels to CUTE's native matrixDataIn
      val matrixDataOut = l2.module.io.matrixDataOut.get
      val matrixDataIn  = cute.io.matrixDataIn
      val outCount = matrixDataOut.length
      val inCount  = matrixDataIn.length
      matrixDataOut.foreach(_.ready := false.B)
      matrixDataIn.foreach { inCh =>
        inCh.valid := false.B
        inCh.bits  := DontCare
      }
      if (inCount >= outCount) {
        (matrixDataIn zip matrixDataOut).foreach { case (inCh, outCh) =>
          inCh.valid       := outCh.valid
          inCh.bits.data   := outCh.bits.data.data
          inCh.bits.source := outCh.bits.sourceId
          outCh.ready      := inCh.ready
        }
      } else {
        val baseGroupSize    = outCount / inCount
        val largerGroupCount = outCount % inCount
        for (inIdx <- 0 until inCount) {
          val groupStart = inIdx * baseGroupSize + (inIdx min largerGroupCount)
          val groupSize  = baseGroupSize + (if (inIdx < largerGroupCount) 1 else 0)
          val arb        = Module(new Arbiter(chiselTypeOf(matrixDataOut.head.bits), groupSize))
          for ((outIdx, arbIdx) <- (groupStart until (groupStart + groupSize)).zipWithIndex) {
            arb.io.in(arbIdx) <> matrixDataOut(outIdx)
          }
          matrixDataIn(inIdx).valid       := arb.io.out.valid
          matrixDataIn(inIdx).bits.data   := arb.io.out.bits.data.data
          matrixDataIn(inIdx).bits.source := arb.io.out.bits.sourceId
          arb.io.out.ready                := matrixDataIn(inIdx).ready
        }
      }
    }
  }
}

class RocketCuteConfig(xsaiParams: RocketXsaiParams = RocketXsaiParams()) extends Config({
  val plugin = new RocketXsaiPlugin(xsaiParams)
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
      L2NBanks = 8,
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
