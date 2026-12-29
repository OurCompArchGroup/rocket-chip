package freechips.rocketchip.system

import chisel3.stage.ChiselGeneratorAnnotation
import circt.stage._
import difftest.DifftestModule

object SimGenerator {
  def main(args: Array[String]): Unit = generate(args, new XSAIConfig)

  def generate(args: Array[String], config: org.chipsalliance.cde.config.Parameters): Unit = {
    val (chiselArgs, firtoolOptions) = DifftestModule.parseArgs(args)
    val generator = Seq(ChiselGeneratorAnnotation(() => {
      freechips.rocketchip.diplomacy.DisableMonitors(p => DifftestModule.top(new RocketSystemSim()(p)))(config)
    })) ++ firtoolOptions
    (new ChiselStage).execute(chiselArgs, generator
      :+ FirtoolOption("--disable-annotation-unknown")
      :+ FirtoolOption("--default-layer-specialization=enable")
    )
  }
}
