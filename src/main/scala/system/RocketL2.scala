package freechips.rocketchip.system

import chisel3._
import chisel3.util.log2Ceil
import org.chipsalliance.cde.config.{Config, Field, Parameters}
import org.chipsalliance.diplomacy.lazymodule._
import freechips.rocketchip.amba.axi4.{AXI4SlaveNode, AXI4Buffer}
import freechips.rocketchip.diplomacy.{IdRange, TransferSizes}
import freechips.rocketchip.subsystem._
import freechips.rocketchip.tile.MaxHartIdBits
import freechips.rocketchip.tilelink._
import xscache.coupledL2._
import xscache.common.BankBitsKey
import xscache.chi.{CHIIssue, Issue}
import utility.{LogUtilsOptionsKey, LogUtilsOptions, PerfCounterOptionsKey, PerfCounterOptions, XSPerfLevel, ChiselDB, Constantin}
import freechips.rocketchip.chi.NoLLCCHI2AXI

trait RocketL2MatrixPort {
  def connect(l2: CoupledL2, upstream: TLNode)(implicit p: Parameters): Unit
}

case object RocketL2MatrixPortKey extends Field[Option[RocketL2MatrixPort]](None)

object RocketL2 extends MemoryPortBridge {
  val l2Banks = 8

  def connect(in: TLOutwardNode, out: AXI4SlaveNode)(implicit p: Parameters): Unit = {
    require(out.portParams.size == 1 && p(CacheBlockBytes) == 64)
    val mem = out.portParams.head
    require(mem.beatBytes == 32 && mem.slaves.size == 1)
    val dram = mem.slaves.head
    val matrixPort = p(RocketL2MatrixPortKey)

    val params = p.alterPartial {
      case L2ParamKey => L2Param(sets = 512, ways = 8,
        enableMCP2 = false,
        respField = if (matrixPort.isDefined) Seq(AmeIndexField()) else Nil,
        clientCaches = Seq(L1Param(sets = (64 / l2Banks).max(1), ways = 4)),
        enablePerf = false, enableRollingDB = false, enableMonitor = false,
        enableTLLog = false, enableCHILog = false, elaboratedTopDown = false,
        FPGAPlatform = true)
      case EnableMatrix => matrixPort.isDefined
      case EnableL2ClockGate => false
      case CHIIssue => Issue.Eb
      case BankBitsKey => log2Ceil(l2Banks)
      case MaxHartIdBits => 1
      case LogUtilsOptionsKey => LogUtilsOptions(false, false, true)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
    }
    val l2 = LazyModule(new CoupledL2()(params))
    val bridge = LazyModule(new NoLLCCHI2AXI(entries = 16)(params))

    // CoupledL2 advertises the entire physical address space. Restrict it
    // to DRAM, preserving the boot-time memory resource and execute permission.
    val line = TransferSizes(64)
    val port = TLFilter(m => {
      val addrs = m.address.flatMap(a => dram.address.flatMap(_.intersect(a)))
      if (addrs.isEmpty) None
      else Some(m.v2copy(address = addrs,
        resources = dram.resources, executable = dram.executable,
        supports = TLMasterToSlaveTransferSizes(acquireB = line, acquireT = line,
          get = TransferSizes(1, 64), putFull = TransferSizes(1, 8))))
    })
    port := in
    // SourceB stores a grant-slot index in sourceIdBits. Reserve enough
    // encodings for all 16 slots without changing any live Rocket ID.
    val wide = TLAdapterNode(clientFn = cp => cp.v1copy(clients = cp.clients.map { c =>
      if (c.sourceId.end == cp.endSourceId && cp.endSourceId < 16)
        c.v1copy(sourceId = IdRange(c.sourceId.start, 16))
      else c
    }))
    wide := TLBuffer() := port

    val l2UpstreamXbar = TLXbar()
    l2UpstreamXbar := wide
    matrixPort.foreach(_.connect(l2, l2UpstreamXbar)(params))
    l2.managerNode := TLXbar() :=* BankBinder(l2Banks, 64) :*= l2.node :*= l2UpstreamXbar

    out := AXI4Buffer() := bridge.axi4node

    // Rocket routes peripherals through CBUS, never through the L2 MMIO bridge.
    val idle = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(
      TLMasterParameters.v1(name = "idle", sourceId = IdRange(0, 16))))))
    l2.mmioNode := idle
    InModuleBody {
      val mmio = idle.out.head._1
      mmio.a.valid := false.B
      mmio.a.bits := DontCare
      mmio.d.ready := true.B
      val cache = l2.module.io
      cache.nodeID := 0.U
      cache.hartId := 0.U
      cache.pfCtrlFromCore := DontCare
      cache.debugTopDown := DontCare
      cache.l2_tlb_req <> DontCare
      bridge.module.io.nodeID := 2.U
      bridge.module.io.rn <> cache.lcreditCHI.get

      val (tl, edge) = wide.out.head
      tl <> wide.in.head._1
      require(edge.client.clients.count(_.supports.probe) == 1)
      // Rocket uses PutFull capability for PMA write permission, but stores
      // to cacheable DRAM must be handled by the coherent D-cache.
      when (tl.a.valid) {
        assert(tl.a.bits.size === 6.U && tl.a.bits.address(5,0) === 0.U)
        assert(tl.a.bits.opcode === TLMessages.Get || tl.a.bits.opcode === TLMessages.AcquireBlock)
      }
      when (tl.c.valid) { assert(tl.c.bits.size === 6.U) }
    }
  }
}

class RocketL2Config extends Config((new Config((site, here, up) => {
  case MemoryPortBridgeKey => Some(RocketL2)
  case SubsystemBankedCoherenceKey => BankedCoherenceParams(1, CoherenceManagerWrapper.incoherentManager)
  case ExtMem => up(ExtMem).map(m => m.copy(master = m.master.copy(beatBytes = 32)))
  case TilesLocated(InSubsystem) => up(TilesLocated(InSubsystem)).map {
    case t: RocketTileAttachParams => t.copy(tileParams = t.tileParams.copy(
      dcache = t.tileParams.dcache.map(_.copy(acquireBeforeRelease = true))))
  }
})) ++ new XSAIConfig)

object RocketL2Main {
  def main(args: Array[String]): Unit = {
    ChiselDB.init(false)
    Constantin.init(false)
    SimGenerator.generate(args, new RocketL2Config)
  }
}
