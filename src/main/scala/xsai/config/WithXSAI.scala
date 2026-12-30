package xsai.config

import org.chipsalliance.cde.config.Config
import freechips.rocketchip.system.{RocketL2, RocketL2MatrixPortKey}
import freechips.rocketchip.tile.{RocketExtDecodeRow, RocketExtPluginsKey}
import xsai.amu.{AmuCSRs, AmuEncodings, AmuCommand}
import xsai.cute.CuteMatrixPort
import xsai.plugin.{DecoupledCorePlugin, DecoupledCoreSpec}
import xsai.top.CuteMatrixSubsystemParams
import _root_.cute.CuteParamsKey

case class XsaiParams(
  subsystem:       CuteMatrixSubsystemParams = CuteMatrixSubsystemParams(),
  extTlbEntries:   Int = 16,
  bypassMmu:       Boolean = false,
)

class WithXSAI(xsaiParams: XsaiParams = XsaiParams()) extends Config({
  val subSysParams = xsaiParams.subsystem
  val duParams = subSysParams.toDuParams(
    commitWidth          = 1,
    tagBits              = 2,
    paBits               = 48,
    allowSameCycleCommit = true,
    bypassMmu            = xsaiParams.bypassMmu,
  ).copy(extTlbEntries = xsaiParams.extTlbEntries)
  val decodeRows = AmuEncodings.entries.map(row =>
    RocketExtDecodeRow(row.pat, row.src1, row.src2, row.rfWen)
  )
  val plugin = new DecoupledCorePlugin(DecoupledCoreSpec(
    pluginName  = "Rocket-XSAI-CUTE",
    cmdGen      = () => new AmuCommand(duParams.protocol.paBits),
    decodeRows  = decodeRows,
    decodeOp    = AmuEncodings.decodeOp,
    isExtCsr    = AmuCSRs.isMatrixCsr,
    duParams    = duParams,
  ))
  new Config((site, here, up) => {
    case RocketL2MatrixPortKey => Some(new CuteMatrixPort(plugin, subSysParams))
    case RocketExtPluginsKey => up(RocketExtPluginsKey) :+ plugin
    case CuteParamsKey => subSysParams.toCuteParams(l2Banks = RocketL2.l2Banks)
  })
})
