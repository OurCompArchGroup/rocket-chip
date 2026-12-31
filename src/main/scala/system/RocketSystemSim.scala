package freechips.rocketchip.system


import chisel3._
import difftest.{DifftestTopIO, HasDiffTestInterfaces, UARTIO}
import freechips.rocketchip.tilelink.TLFragmenter
import freechips.rocketchip.devices.debug.{Debug, DebugModuleKey}
import freechips.rocketchip.devices.tilelink._
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.resources.BigIntHexContext
import freechips.rocketchip.rocket.{RocketCoreConfig, WithNBigCores}
import freechips.rocketchip.subsystem._
import freechips.rocketchip.util.AsyncResetReg
import org.chipsalliance.cde.config.{Config, Field, Parameters}

class RocketSystem(implicit p: Parameters) extends RocketSubsystem
  with CanHaveMasterAXI4MemPort
{
  // optionally add ROM devices
  // Note that setting BootROMLocated will override the reset_vector for all tiles
  val bootROM  = p(BootROMLocated(location)).map { BootROM.attach(_, this, CBUS) }
  val maskROMs = p(MaskROMLocated(location)).map { MaskROM.attach(_, this, CBUS) }

  private val bus = locateTLBusWrapper(CBUS)
  private val uartDomain = bus.generateSynchronousDomain("uartlite")
  val uartLite = uartDomain { LazyModule(new TLUARTLite(0x40600000L, bus.beatBytes)) }
  uartLite.node := bus.coupleTo("uartlite") { TLFragmenter(bus, Some("UARTLite")) := _ }
  val uartPort = uartDomain { InModuleBody {
    val port = IO(new UARTIO)
    port <> uartLite.module.uart
    port
  }}

  override lazy val module = new RocketSystemImp(this)
}

class RocketSystemImp[+L <: RocketSystem](_outer: L) extends RocketSubsystemModuleImp(_outer)
  with HasRTCModuleImp {
  val uart = IO(new UARTIO)
  uart <> _outer.uartPort.getWrappedValue
}

case object SimMemSize extends Field[BigInt](BigInt(8) << 30)
case object UseDRAMSim extends Field[Boolean](false)

class RocketSystemSim(implicit p: Parameters) extends Module with HasDiffTestInterfaces {
  val ldut = LazyModule(new RocketSystem)
  val dut = Module(ldut.module)

  ldut.io_clocks.get.elements.values.foreach(_.clock := clock)
  // Allow the debug ndreset to reset the dut, but not until the initial reset has completed
  val dut_reset = (reset.asBool | ldut.debug.map { debug => AsyncResetReg(debug.ndreset) }.getOrElse(false.B)).asBool
  ldut.io_clocks.get.elements.values.foreach(_.reset := dut_reset)

  val uart = IO(new UARTIO)
  uart <> dut.uart
  override def connectTopIOs(top: DifftestTopIO): Unit = { top.uart <> uart }

  SimAXIMem.connectSimMemory(ldut, dynamicLatency = p(UseDRAMSim))
  val success = WireInit(false.B)
  Debug.connectDebug(ldut.debug, ldut.resetctrl, ldut.psd, clock, reset.asBool, success)

  ldut.module.meip.foreach(_.foreach(_ := false.B))
  ldut.module.seip.foreach(_.foreach(_ := false.B))

  override def cpuName: Option[String] = Some("ROCKET_CHIP")
}

class RocketSimConfig extends Config(
  new WithNBigCores(1).alter((site, _, up) => {
    case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem), site).map {
      case tp: RocketTileAttachParams => tp.copy(tileParams = tp.tileParams.copy(
        core = tp.tileParams.core.copy(
          haveNemuTrap = true,
          haveCease = false,
          nPMPs = 0,
          nBreakpoints = 0,
          chickenCSR = false,
          haveSimTimeout = false,
        )
      ))
    }
  }) ++
  new WithNExtTopInterrupts(0) ++
  new WithCoherentBusTopology ++
  new BaseConfig().alter((site, _, up) => {
    case DebugModuleKey => None
    case BootROMLocated(InSubsystem) => Seq(BootROMParams(
      address = 0x10000000,
      hang = 0x10000000,
      appendDTB = false,
    ))
    case ExtMem => Some(MemoryPortParams(MasterPortParams(
      base = x"8000_0000",
      size = site(SimMemSize),
      beatBytes = site(MemoryBusKey).beatBytes,
      idBits = 4), 1))
    case ControlBusKey => up(ControlBusKey, site).copy(
      errorDevice = None,
      zeroDevice = None,
    )
  })
)

class XSAIConfig extends Config(
  new RocketCoreConfig(_.copy(haveFSDirty = true)) ++ new RocketSimConfig
)
