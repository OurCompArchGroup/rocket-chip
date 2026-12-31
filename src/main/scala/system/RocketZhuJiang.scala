/***************************************************************************************
* Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package freechips.rocketchip.system

import chisel3._
import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.diplomacy.IdRange
import org.chipsalliance.cde.config.{Config, Parameters}
import org.chipsalliance.diplomacy.lazymodule.InModuleBody
import freechips.rocketchip.subsystem.{CacheBlockBytes, ExtMem}
import utility.{ChiselDB, Constantin}
import xijiang.{NodeParam, NodeType}
import xs.utils.debug.{HardwareAssertionKey, HwaParams}
import xs.utils.perf._
import xscache.coupledL2.{CoupledL2, L2Param, L2ParamKey}
import zhujiang.{HasCHIToZhuJiangBridge, HasZhuJiangAXI4Bridge, ZJParameters, ZJParametersKey, Zhujiang}
import zhujiang.axi.ExtAxiBundle
import zhujiang.device.AxiDeviceParams
import zhujiang.perf.{XiangShanUtilityPerfBackend, ZJPerfBackendKey}

object RocketZhuJiang extends RocketL2Downstream with HasCHIToZhuJiangBridge with HasZhuJiangAXI4Bridge {
  // Single-core synchronous ring from XSAI's ZhuJiangNoCTopology.
  private def singleCoreNodeParams: Seq[NodeParam] = Seq(
    NodeParam(nodeType = NodeType.HF, bankId = 0, hfpId = 0),
    NodeParam(nodeType = NodeType.CC, socket = "sync"),
    NodeParam(nodeType = NodeType.HF, bankId = 1, hfpId = 0),
    NodeParam(nodeType = NodeType.RI, axiDevParams = Some(AxiDeviceParams(wrapper = "east", attr = "main"))),
    NodeParam(nodeType = NodeType.HI, axiDevParams = Some(AxiDeviceParams(wrapper = "east", attr = "main")), defaultHni = true),
    NodeParam(nodeType = NodeType.HF, bankId = 1, hfpId = 1),
    NodeParam(nodeType = NodeType.S, axiDevParams = Some(AxiDeviceParams(wrapper = "south", attr = "mem_0"))),
    NodeParam(nodeType = NodeType.HF, bankId = 0, hfpId = 1),
    NodeParam(nodeType = NodeType.M, axiDevParams = Some(AxiDeviceParams(wrapper = "misc", attr = "hwa"))),
    NodeParam(nodeType = NodeType.P)
  )

  def configure(l2: L2Param): L2Param = l2.copy(
    dataCheck = None, enablePoison = false, bufferableNC = false, endpointOrderNC = true
  )

  def connect(l2: CoupledL2, out: AXI4SlaveNode)(implicit p: Parameters): Unit = {
    val noc = ZJParameters(
      nodeNidBits = 8, nodeAidBits = 3, cfgAxiDataBits = 256,
      nodeParams = singleCoreNodeParams, tfbParams = None,
      clusterCacheSizeInB = RocketL2.l2Banks * p(L2ParamKey).toCacheParams.capacity,
      cacheSizeInB = 16 * 1024 * 1024, cacheWays = 16
    )
    val params = p.alterPartial {
      case ZJParametersKey => noc
      case ZJPerfBackendKey => XiangShanUtilityPerfBackend
      case HardwareAssertionKey => HwaParams(enable = false)
      case LogUtilsOptionsKey => LogUtilsOptions(false, false, true)
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.VERBOSE, 0)
      case DebugOptionsKey => DebugOptions(FPGAPlatform = true, EnablePerfDebug = false, EnableHWMoniter = false)
    }

    def master(name: String, outstanding: Int) = AXI4MasterNode(Seq(AXI4MasterPortParameters(
      masters = Seq(AXI4MasterParameters(
        name = name, id = IdRange(0, outstanding), aligned = true, maxFlight = Some(1)
      ))
    )))
    val mem = master("zhujiang-mem", 8)
    val cfg = noc.island.filter(_.nodeType == NodeType.HI).zipWithIndex.map { case (node, i) =>
      master(s"zhujiang-cfg-$i", node.axiDevParams.map(_.outstanding).getOrElse(8))
    }
    val socXbar = AXI4Xbar()
    socXbar := mem
    cfg.foreach { port => socXbar := AXI4Buffer() := port }

    // XSAI HaveAXI4MemPort, sized for Rocket's external ID space.
    out := AXI4Buffer() := AXI4Buffer() := AXI4Buffer() :=
      AXI4IdIndexer(p(ExtMem).get.master.idBits) :=
      AXI4UserYanker() := AXI4Deinterleaver(p(CacheBlockBytes)) := socXbar

    InModuleBody {
      // ZhuJiang and its synchronous CC socket both require asynchronous reset.
      val nocReset = Module.reset.asAsyncReset
      val zj = withReset(nocReset) { Module(new Zhujiang()(params)) }
      val cc = noc.island.filter(_.nodeType == NodeType.CC)
      require(cc.size == 1 && zj.ccnIO.size == 1 && zj.ddrIO.size == 1)
      l2.module.io.nodeID := cc.head.nodeId.U
      withReset(nocReset) {
        connectCHIToZhuJiang(l2.module.io.decoupledCHI.get, zj.ccnIO.head, cc.head, params)
      }
      zj.io.ci := 0.U
      zj.io.dft := DontCare
      zj.io.ramctl := DontCare

      // Rocket routes peripherals over CBUS. Guard the narrower DRAM aperture
      // before either 48-bit ZhuJiang master enters the memory crossbar.
      def connectMaster(port: ExtAxiBundle, master: AXI4MasterNode): Unit = {
        val (axi, edge) = master.out.head
        val wide = Wire(new AXI4Bundle(axi.params.copy(addrBits = port.params.addrBits)))
        connectZJToAXI4(port, wide)
        axi <> wide
        def inDram(addr: UInt): Bool = edge.slave.slaves.head.address.map(_.contains(addr)).reduce(_ || _)
        when (wide.ar.valid) {
          assert(inDram(wide.ar.bits.addr), "ZhuJiang AR outside DRAM, id=%d addr=0x%x",
            wide.ar.bits.id, wide.ar.bits.addr)
        }
        when (wide.aw.valid) {
          assert(inDram(wide.aw.bits.addr), "ZhuJiang AW outside DRAM, id=%d addr=0x%x",
            wide.aw.bits.id, wide.aw.bits.addr)
        }
      }
      connectMaster(zj.ddrIO.head, mem)
      require(zj.cfgIO.size == cfg.size)
      zj.cfgIO.zip(cfg).foreach { case (port, node) => connectMaster(port, node) }
      zj.dmaIO.foreach(_ := DontCare)
      zj.hwaIO.foreach(_ := DontCare)
    }
  }
}

class XsaiZhuJiangConfig extends Config(new Config((_, _, _) => {
  case RocketL2DownstreamKey => Some(RocketZhuJiang)
}) ++ new XsaiCuteConfig)

object XsaiZhuJiangMain {
  def main(args: Array[String]): Unit = {
    ChiselDB.init(false)
    Constantin.init(false)
    SimGenerator.generate(args, new XsaiZhuJiangConfig)
  }
}
