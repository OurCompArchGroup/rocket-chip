package freechips.rocketchip.system

import chisel3.stage.ChiselGeneratorAnnotation
import circt.stage._
import difftest.DifftestModule

object SimGenerator {
  def main(args: Array[String]): Unit = generate(args, new XSAIConfig)

  def generate(args: Array[String], config: org.chipsalliance.cde.config.Parameters): Unit = {
    val (memArgs, stageArgs) = args.partition(arg => arg == "--with-dramsim3" || arg.startsWith("--sim-mem-size="))
    val sizeGiB = memArgs.collectFirst { case s"--sim-mem-size=$size" =>
      require(size.matches("[1-9][0-9]*"),
        s"Invalid --sim-mem-size='$size'. Expected a positive integer in GiB, e.g. --sim-mem-size=8")
      BigInt(size)
    }
    val simConfig = config.alterPartial {
      case UseDRAMSim => memArgs.contains("--with-dramsim3")
      case SimMemSize => sizeGiB.map(_ << 30).getOrElse(config(SimMemSize))
    }
    val (chiselArgs, firtoolOptions) = DifftestModule.parseArgs(stageArgs)
    val generator = Seq(ChiselGeneratorAnnotation(() => {
      freechips.rocketchip.diplomacy.DisableMonitors(p => DifftestModule.top(new RocketSystemSim()(p)))(simConfig)
    })) ++ firtoolOptions
    (new ChiselStage).execute(chiselArgs, generator
      :+ FirtoolOption("--disable-annotation-unknown")
      :+ FirtoolOption("--default-layer-specialization=enable")
    )
  }
}
