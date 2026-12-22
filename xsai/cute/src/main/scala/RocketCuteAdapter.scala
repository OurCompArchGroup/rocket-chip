package freechips.rocketchip.system

import chisel3._
import chisel3.util._
import cute.{CUTEImplParameters, CUTEV2Top, Cute2TL, CuteDifftest, MatrixDataIO}
import cute.Bundles.{AmuArithIO, AmuCtrlIO => CuteAmuCtrlIO, AmuLsuIO, AmuMmaIO, AmuReleaseIO, MSew}
import difftest.{DiffAmuCtrlEvent, DiffMatrixStoreEvent, DifftestModule}
import freechips.rocketchip.tilelink.{TLIdentityNode, TLMessages, TLNode, TLWidthWidget}
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.lazymodule._
import xscache.coupledL2.AmeIndexKey

/**
 * Adapter wrapping real CUTEV2Top behind Rocket's narrow AmuCtrlIO / CuteFeedbackIO interface.
 * Mirrors XiangShan-if's CuteV3Adapter without XiangShan core dependencies.
 */
class RocketCuteAdapter(val enableDifftest: Boolean = true)(implicit p: Parameters)
    extends LazyModule
    with CUTEImplParameters {

  val nativeBridge = LazyModule(new Cute2TL)
  val tlTapNodes: Seq[TLIdentityNode] = nativeBridge.node.map { chNode =>
    val widthWidget = TLWidthWidget(outsideDataWidthByte)
    val tapNode     = TLIdentityNode()
    tapNode := widthWidget := chNode
    tapNode
  }
  val tlNodes: Seq[TLNode] = tlTapNodes

  lazy val module = new RocketCuteAdapterImp(this)
}

class RocketCuteAdapterImp(outer: RocketCuteAdapter)
    extends LazyModuleImp(outer)
    with CUTEImplParameters {

  val io = IO(new Bundle {
    val cmd          = Flipped(DecoupledIO(new AmuCtrlIO))
    val feedback     = new CuteFeedbackIO
    val matrixDataIn = Flipped(Vec(TrMatrixRegNBanks, Decoupled(new MatrixDataIO)))
    val hartId       = Input(UInt(8.W))
  })

  private val cuteTop = Module(new CUTEV2Top)

  outer.nativeBridge.module.io.mmu            <> cuteTop.io.mmu2llc
  outer.nativeBridge.module.io.matrix_data_in <> io.matrixDataIn
  private val tlBusy = !outer.nativeBridge.module.io.idle

  // ===========================================================================
  // AME mcfg.type_code (MTYPECODE_TAB0) decoding helpers (aligned with XSAI/NEMU)
  // ===========================================================================
  private def mapTypeCodeToMSew(tc: UInt): UInt = MuxLookup(tc, MSew.e8)(Seq(
    0.U  -> MSew.e4,
    1.U  -> MSew.e4,
    2.U  -> MSew.e8,
    3.U  -> MSew.e8,
    4.U  -> MSew.e32,
    5.U  -> MSew.e4,
    6.U  -> MSew.e4,
    7.U  -> MSew.e8,
    8.U  -> MSew.e8,
    9.U  -> MSew.e16,
    10.U -> MSew.e16,
    11.U -> MSew.e32,
    12.U -> MSew.e32,
  ))

  private def mapTypeCodeToMmaType(tc: UInt): UInt = MuxLookup(tc, "b100".U(3.W))(Seq(
    0.U  -> "b111".U(3.W),
    1.U  -> "b011".U(3.W),
    2.U  -> "b100".U(3.W),
    3.U  -> "b000".U(3.W),
    4.U  -> "b010".U(3.W),
    5.U  -> "b011".U(3.W),
    6.U  -> "b111".U(3.W),
    7.U  -> "b000".U(3.W),
    8.U  -> "b100".U(3.W),
    9.U  -> "b001".U(3.W),
    10.U -> "b101".U(3.W),
    11.U -> "b110".U(3.W),
    12.U -> "b010".U(3.W),
  ))

  private def isFpTypeCode(tc: UInt): Bool = tc >= 5.U

  // ===========================================================================
  // Command Translation: AmuCtrlIO -> cute.YGJKControl
  // ===========================================================================
  private val cmd    = io.cmd.bits
  private val op     = cmd.op
  private val isMma  = op === AmuOp.mmacc.U
  private val isMem  = AmuOp.isMatrixMem(op)
  private val isRel  = op === AmuOp.mrelease.U
  private val isZero = op === AmuOp.mzero.U

  private val mmaPkg = WireInit(0.U.asTypeOf(new AmuMmaIO))
  private val tcS1   = cmd.mcfgS1(3, 0)
  private val tcS2   = cmd.mcfgS2(3, 0)
  private val tcD    = cmd.mcfg(3, 0)
  private val isFp   = isFpTypeCode(tcD)
  mmaPkg.rm     := Mux(isFp, cmd.mcsr(10, 8), Cat(0.U(1.W), cmd.mcsr(1, 0)))
  mmaPkg.md     := cmd.md(3, 0)
  mmaPkg.sat    := cmd.mcsr(11)
  mmaPkg.ms1    := cmd.ms1(3, 0)
  mmaPkg.ms2    := cmd.ms2(3, 0)
  mmaPkg.mtilem := cmd.mtileM(8, 0)
  mmaPkg.mtilen := cmd.mtileN(8, 0)
  mmaPkg.mtilek := cmd.mtileK(8, 0)
  mmaPkg.types1 := mapTypeCodeToMmaType(tcS1)
  mmaPkg.types2 := mapTypeCodeToMmaType(tcS2)
  mmaPkg.typed  := mapTypeCodeToMmaType(tcD)
  mmaPkg.isfp   := isFp

  private val lsuPkg  = WireInit(0.U.asTypeOf(new AmuLsuIO))
  private val isStore = AmuOp.isMatrixStore(op)
  private val isWhole = AmuOp.isWholeMatrixMem(op)
  private val isTrans = op === AmuOp.mlat.U || op === AmuOp.mlbt.U || op === AmuOp.mlct.U ||
    op === AmuOp.msat.U || op === AmuOp.msbt.U || op === AmuOp.msct.U
  private val isA     = AmuOp.isMatrixA(op)
  private val isB     = AmuOp.isMatrixB(op)
  private val isAcc   = AmuOp.isMatrixC(op)

  private val lsuRow = WireInit(cmd.mtileM(8, 0))
  private val lsuCol = WireInit(cmd.mtileN(8, 0))
  when(isWhole) {
    lsuRow := Mux(isB, Tensor_K.U, Tensor_MN.U)
    lsuCol := Mux(isAcc, Tensor_MN.U, Mux(isB, Tensor_MN.U, Tensor_K.U))
  }.elsewhen(isA) {
    lsuRow := cmd.mtileM(8, 0)
    lsuCol := cmd.mtileK(8, 0)
  }.elsewhen(isB) {
    lsuRow := cmd.mtileK(8, 0)
    lsuCol := cmd.mtileN(8, 0)
  }.otherwise {
    lsuRow := cmd.mtileM(8, 0)
    lsuCol := cmd.mtileN(8, 0)
  }

  lsuPkg.ms        := cmd.md(3, 0)
  lsuPkg.ls        := isStore
  lsuPkg.transpose := isTrans
  lsuPkg.isacc     := isAcc
  lsuPkg.isA       := isA
  lsuPkg.isB       := isB
  lsuPkg.baseAddr  := cmd.basePA
  lsuPkg.stride    := Mux(isWhole, Mux(isAcc, (Tensor_MN * ResultWidthByte).U, Tensor_K.U), cmd.stride(47, 0))
  lsuPkg.row       := lsuRow
  lsuPkg.column    := lsuCol
  lsuPkg.widths    := Mux(isWhole, Mux(isAcc, MSew.e32, MSew.e8), mapTypeCodeToMSew(tcD))

  private val relPkg = WireInit(0.U.asTypeOf(new AmuReleaseIO))
  relPkg.msyncRd := cmd.syncIdx(CuteMsyncRegIdxWidth - 1, 0)

  private val arithPkg = WireInit(0.U.asTypeOf(new AmuArithIO))
  arithPkg.md     := cmd.md(3, 0)
  arithPkg.opType := "b110111000".U(9.W)

  private val cuteCmdBits = WireInit(0.U.asTypeOf(new CuteAmuCtrlIO))
  when(isMma) {
    cuteCmdBits.op   := CuteAmuCtrlIO.mmaOp()
    cuteCmdBits.data := mmaPkg.asUInt
  }.elsewhen(isMem) {
    cuteCmdBits.op   := CuteAmuCtrlIO.mlsOp()
    cuteCmdBits.data := lsuPkg.asUInt
  }.elsewhen(isRel) {
    cuteCmdBits.op   := CuteAmuCtrlIO.releaseOp()
    cuteCmdBits.data := relPkg.asUInt
  }.elsewhen(isZero) {
    cuteCmdBits.op   := CuteAmuCtrlIO.arithOp()
    cuteCmdBits.data := arithPkg.asUInt
  }

  private val sendToCute = isMma || isMem || isRel || isZero
  cuteCmdBits.pc.foreach(_ := cmd.debug_pc)
  cuteCmdBits.coreid.foreach(_ := io.hartId)
  cuteTop.io.ctrl2top.reset         := false.B
  cuteTop.io.ctrl2top.amuCtrl.valid := io.cmd.valid && sendToCute
  cuteTop.io.ctrl2top.amuCtrl.bits  := cuteCmdBits
  io.cmd.ready                      := Mux(sendToCute, cuteTop.io.ctrl2top.amuCtrl.ready, true.B)

  // ===========================================================================
  // Completion & Busy Feedback
  // ===========================================================================
  cuteTop.io.ctrl2top.mrelease.ready := true.B
  private val relFire = cuteTop.io.ctrl2top.mrelease.fire
  private val relVec  = cuteTop.io.ctrl2top.mrelease.bits.msyncRd.asUInt
  io.feedback.releaseValid := relFire && relVec.orR
  io.feedback.releaseIdx   := OHToUInt(relVec).pad(5)(4, 0)

  private val recentCmd = RegNext(io.cmd.fire && sendToCute, false.B)
  private val perfBusy = cuteTop.io.perf.backendEvents(0).orR ||
    cuteTop.io.perf.memEvents(4).orR || cuteTop.io.perf.memEvents(5).orR ||
    cuteTop.io.perf.memEvents(6).orR || cuteTop.io.perf.memEvents(7).orR
  io.feedback.memBusy := recentCmd || perfBusy || tlBusy

  // ===========================================================================
  // Difftest Probes: DiffAmuCtrlEvent & DiffMatrixStoreEvent
  // ===========================================================================
  if (outer.enableDifftest) {
    val diffAmuCtrl = DifftestModule(new DiffAmuCtrlEvent, delay = 1, dontCare = true)
    diffAmuCtrl.valid  := cuteTop.io.ctrl2top.amuCtrl.fire
    diffAmuCtrl.op     := cuteCmdBits.op
    diffAmuCtrl.pc     := cmd.debug_pc
    diffAmuCtrl.coreid := io.hartId
    diffAmuCtrl.index  := 0.U
    when(isMma) {
      diffAmuCtrl.rm     := mmaPkg.rm
      diffAmuCtrl.md     := mmaPkg.md
      diffAmuCtrl.sat    := mmaPkg.sat
      diffAmuCtrl.ms1    := mmaPkg.ms1
      diffAmuCtrl.ms2    := mmaPkg.ms2
      diffAmuCtrl.mtilem := mmaPkg.mtilem
      diffAmuCtrl.mtilen := mmaPkg.mtilen
      diffAmuCtrl.mtilek := mmaPkg.mtilek
      diffAmuCtrl.types1 := mmaPkg.types1
      diffAmuCtrl.types2 := mmaPkg.types2
      diffAmuCtrl.typed  := mmaPkg.typed
      diffAmuCtrl.isfp   := mmaPkg.isfp
    }
    when(isMem) {
      diffAmuCtrl.ms        := lsuPkg.ms
      diffAmuCtrl.ls        := lsuPkg.ls
      diffAmuCtrl.transpose := lsuPkg.transpose
      diffAmuCtrl.types1    := lsuPkg.isacc
      diffAmuCtrl.types2    := lsuPkg.isA
      diffAmuCtrl.base      := lsuPkg.baseAddr
      diffAmuCtrl.stride    := lsuPkg.stride
      diffAmuCtrl.row       := lsuPkg.row
      diffAmuCtrl.column    := lsuPkg.column
      diffAmuCtrl.widths    := lsuPkg.widths
    }
    when(isRel) {
      diffAmuCtrl.msyncRd := relPkg.msyncRd
    }
    when(isZero) {
      diffAmuCtrl.ms     := arithPkg.md
      diffAmuCtrl.opType := arithPkg.opType
    }

    DifftestModule.addCppMacro(
      "CONFIG_DIFF_MMA_REDUCE_WIDTH_BYTES",
      BigInt(outer.cuteParams.ReduceWidthByte),
    )
    val laneCount = math.max(AccStorer0BridgeResponseChannelCount, TrStorer0RequestChannelCount)
    require(
      laneCount >= 1 && laneCount <= TrMatrixRegNBanks,
      s"CUTE matrix-store DiffTest lane count ($laneCount) must be within [1, $TrMatrixRegNBanks]",
    )
    val diffStores = CuteDifftest.applyVec(Seq.fill(laneCount)(new DiffMatrixStoreEvent), delay = 1)
    val mmu        = outer.nativeBridge.module.io.mmu
    for (ch <- 0 until laneCount) {
      val writeReq            = mmu.Request(ch)
      val reqValid            = writeReq.fire && writeReq.bits.RequestType_isWrite
      val (tlIn, _)           = outer.tlTapNodes(ch).in(0)
      val respEncodedSourceId = tlIn.d.bits.user.lift(AmeIndexKey).getOrElse(0.U)
      val isStoreAck          = tlIn.d.bits.opcode === TLMessages.AccessAck || tlIn.d.bits.opcode === TLMessages.ReleaseAck
      val respValid           = tlIn.d.fire && isStoreAck

      diffStores(ch).coreid              := io.hartId
      diffStores(ch).index               := ch.U
      diffStores(ch).valid               := reqValid || respValid
      diffStores(ch).reqValid            := reqValid
      diffStores(ch).reqEncodedSourceId  := Mux(reqValid, writeReq.bits.RequestSourceID, 0.U)
      diffStores(ch).addr                := Mux(reqValid, writeReq.bits.RequestAddr, 0.U)
      diffStores(ch).data                := Mux(reqValid, writeReq.bits.RequestData, 0.U).asTypeOf(Vec(64, UInt(8.W)))
      diffStores(ch).respValid           := respValid
      diffStores(ch).respEncodedSourceId := Mux(respValid, respEncodedSourceId, 0.U)
    }
  }
}
