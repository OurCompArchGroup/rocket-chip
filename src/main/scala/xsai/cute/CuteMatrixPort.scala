package xsai.cute

import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.ValName
import org.chipsalliance.diplomacy.bundlebridge.BundleBridgeSink
import org.chipsalliance.diplomacy.lazymodule._
import freechips.rocketchip.system.RocketL2MatrixPort
import freechips.rocketchip.tilelink.TLNode
import xsai.amu.AmuCommand
import xsai.du.DuExtensionIO
import xsai.plugin.DecoupledCorePlugin
import xsai.top.{CuteMatrixSubsystem, CuteMatrixSubsystemParams}
import xscache.coupledL2.CoupledL2

/** Top-level wiring between the core-side DecoupledUnit and the AMU + CUTE matrix subsystem. */
class CuteMatrixPort(
  plugin:     DecoupledCorePlugin[AmuCommand],
  subsystem:  CuteMatrixSubsystemParams,
) extends RocketL2MatrixPort {
  def connect(l2: CoupledL2, upstream: TLNode)(implicit p: Parameters): Unit = {
    val matrixSubSys = LazyModule(new CuteMatrixSubsystem(
      subSysParams  = subsystem,
      duParams      = plugin.spec.duParams,
      csrWriteDirty = true,
    ))
    val sink = {
      implicit val valName: ValName = ValName("xsai_du_accel_sink")
      BundleBridgeSink[DuExtensionIO[AmuCommand]]()
    }
    sink := plugin.accelSource
    matrixSubSys.tlNodes.foreach { node => upstream :=* node }

    InModuleBody {
      val accel = matrixSubSys.module
      accel.io.du <> sink.in.head._1
      CuteMatrixSubsystem.connectMatrixData(l2.module.io.matrixDataOut.get, accel.io.matrixDataIn)
    }
  }
}
