package freechips.rocketchip.system

import org.chipsalliance.cde.config.Config
import utility.{ChiselDB, Constantin}
import xsai.config.{WithXSAI, XsaiParams}

class XsaiCuteConfig(params: XsaiParams = XsaiParams()) extends Config(
  new WithXSAI(params) ++ new RocketL2Config
)

object XsaiCuteMain {
  def main(args: Array[String]): Unit = {
    ChiselDB.init(false)
    Constantin.init(false)
    FuzzMain.generate(args, new XsaiCuteConfig)
  }
}

// Compatibility entry point for existing FUZZ_TOP overrides.
object RocketCuteMain {
  def main(args: Array[String]): Unit = XsaiCuteMain.main(args)
}
