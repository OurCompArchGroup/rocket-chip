package freechips.rocketchip.system

import chisel3._
import chisel3.util._
import difftest.{DiffMatrixCSRState, DiffMcfgState, DiffMsyncEvent, DifftestModule}
import freechips.rocketchip.tile.RocketExtCoreIO

case class RocketXsaiParams(
  maxTileM:       Int     = 128,
  maxTileN:       Int     = 128,
  maxTileK:       Int     = 64,
  tlenb:          Int     = 8192,
  trlenb:         Int     = 64,
  alenb:          Int     = 65536,
  numSyncRegs:    Int     = 16,
  cmdQueueDepth:  Int     = 16,
  enableDifftest: Boolean = true,
) {
  require(numSyncRegs > 0 && numSyncRegs <= 32)
}

/**
 * In-order DecoupledUnit for Rocket, modeled after XiangShan-if's DecoupledUnit.
 * Owns all AME architectural state (mcfg0..7, mcsr, mtileM/N/K, msyncRegs),
 * Matrix CSR mirroring, and the committed command queue feeding CUTEV2Top.
 */
class RocketDecoupledUnit(val xsaiParams: RocketXsaiParams) extends Module {
  private val XLEN = 64

  val io = IO(new Bundle {
    val ext          = Flipped(new RocketExtCoreIO(XLEN))
    val cuteCmd      = DecoupledIO(new AmuCtrlIO)
    val cuteFeedback = Flipped(new CuteFeedbackIO)
  })

  // ===========================================================================
  // Architectural State Registers
  // ===========================================================================
  private val mcfgTable = RegInit(VecInit(Seq.fill(8)(0.U(XLEN.W))))
  private val mcsrReg   = RegInit(0.U(12.W))
  private val mtileMReg = RegInit(0.U(XLEN.W))
  private val mtileNReg = RegInit(0.U(XLEN.W))
  private val mtileKReg = RegInit(0.U(XLEN.W))
  private val msyncRegs = RegInit(VecInit(Seq.fill(xsaiParams.numSyncRegs)(0.U(XLEN.W))))

  // Check the full instruction index before addressing the physical register file.
  private def syncReg(index: UInt): UInt =
    if (xsaiParams.numSyncRegs == 1) msyncRegs(0)
    else msyncRegs(index(log2Ceil(xsaiParams.numSyncRegs) - 1, 0))

  private val rowNum = xsaiParams.tlenb / xsaiParams.trlenb
  private val arlenb = xsaiParams.alenb / rowNum

  private def isSupportedMcfg(raw: UInt): Bool =
    (raw(7, 4) === 0.U) && (raw(3, 0) <= 12.U)

  private def trlenElems(tc: UInt): UInt = MuxLookup(tc, 0.U(16.W))(Seq(
    0.U  -> (xsaiParams.trlenb * 2).U,
    1.U  -> (xsaiParams.trlenb * 2).U,
    2.U  -> xsaiParams.trlenb.U,
    3.U  -> xsaiParams.trlenb.U,
    4.U  -> (xsaiParams.trlenb / 4).U,
    5.U  -> (xsaiParams.trlenb * 2).U,
    6.U  -> (xsaiParams.trlenb * 2).U,
    7.U  -> xsaiParams.trlenb.U,
    8.U  -> xsaiParams.trlenb.U,
    9.U  -> (xsaiParams.trlenb / 2).U,
    10.U -> (xsaiParams.trlenb / 2).U,
    11.U -> (xsaiParams.trlenb / 4).U,
    12.U -> (xsaiParams.trlenb / 4).U,
  ))

  private def arlenElems(tc: UInt): UInt = MuxLookup(tc, 0.U(16.W))(Seq(
    0.U  -> (arlenb * 2).U,
    1.U  -> (arlenb * 2).U,
    2.U  -> arlenb.U,
    3.U  -> arlenb.U,
    4.U  -> (arlenb / 4).U,
    5.U  -> (arlenb * 2).U,
    6.U  -> (arlenb * 2).U,
    7.U  -> arlenb.U,
    8.U  -> arlenb.U,
    9.U  -> (arlenb / 2).U,
    10.U -> (arlenb / 2).U,
    11.U -> (arlenb / 4).U,
    12.U -> (arlenb / 4).U,
  ))

  private def isSupportedMmaTriple(tcS1: UInt, tcS2: UInt, tcD: UInt): Bool = {
    val isInt8S1 = tcS1 === 2.U || tcS1 === 3.U
    val isInt8S2 = tcS2 === 2.U || tcS2 === 3.U
    val isInt4S1 = tcS1 === 0.U || tcS1 === 1.U
    val isInt4S2 = tcS2 === 0.U || tcS2 === 1.U
    val sameFp8  = (tcS1 === 7.U && tcS2 === 7.U) || (tcS1 === 8.U && tcS2 === 8.U)
    (isInt8S1 && isInt8S2 && tcD === 4.U) ||
      (isInt4S1 && isInt4S2 && tcD === 4.U) ||
      (sameFp8 && (tcD === 9.U || tcD === 10.U || tcD === 12.U)) ||
      (tcS1 === 9.U && tcS2 === 9.U && (tcD === 9.U || tcD === 12.U)) ||
      (tcS1 === 10.U && tcS2 === 10.U && tcD === 12.U) ||
      (tcS1 === 11.U && tcS2 === 11.U && tcD === 12.U) ||
      (tcS1 === 12.U && tcS2 === 12.U && tcD === 12.U)
  }

  // ===========================================================================
  // Command Queue to CUTE (Rocket WB is already non-speculative / in-order)
  // ===========================================================================
  private val cmdQueue = Module(new Queue(new AmuCtrlIO, xsaiParams.cmdQueueDepth))
  io.cuteCmd <> cmdQueue.io.deq

  // CUTE mrelease callback increments msyncRegs
  when(io.cuteFeedback.releaseValid) {
    val rIdx = io.cuteFeedback.releaseIdx
    when(rIdx < xsaiParams.numSyncRegs.U) {
      syncReg(rIdx) := syncReg(rIdx) + 1.U
    }
  }

  // ===========================================================================
  // Matrix CSR Mirroring (0x802, 0x806..0x80a, 0xcc1..0xcc7)
  // ===========================================================================
  io.ext.csr.decHit := AmuCSRs.isMatrixCsr(io.ext.csr.decAddr)
  private val csrAddr = io.ext.csr.addr
  io.ext.csr.hit := AmuCSRs.isMatrixCsr(csrAddr)

  io.ext.csr.rdata := MuxLookup(csrAddr, 0.U(XLEN.W))(Seq(
    AmuCSRs.Mcsr.U    -> Cat(0.U((XLEN - 12).W), mcsrReg),
    AmuCSRs.Mxrm.U    -> Cat(0.U((XLEN - 2).W), mcsrReg(1, 0)),
    AmuCSRs.Msat.U    -> Cat(0.U((XLEN - 1).W), mcsrReg(2)),
    AmuCSRs.Mfflags.U -> Cat(0.U((XLEN - 5).W), mcsrReg(7, 3)),
    AmuCSRs.Mfrm.U    -> Cat(0.U((XLEN - 3).W), mcsrReg(10, 8)),
    AmuCSRs.Msaten.U  -> Cat(0.U((XLEN - 1).W), mcsrReg(11)),
    AmuCSRs.Tlenb.U   -> xsaiParams.tlenb.U(XLEN.W),
    AmuCSRs.Trlenb.U  -> xsaiParams.trlenb.U(XLEN.W),
    AmuCSRs.Alenb.U   -> xsaiParams.alenb.U(XLEN.W),
    AmuCSRs.Mtilem.U  -> mtileMReg,
    AmuCSRs.Mtilen.U  -> mtileNReg,
    AmuCSRs.Mtilek.U  -> mtileKReg,
    AmuCSRs.Msync.U   -> xsaiParams.numSyncRegs.U(XLEN.W),
  ))

  private val csrMsAllowed = !io.ext.csr.mstatusMsOff && !(io.ext.csr.virtMode && io.ext.csr.vsstatusMsOff)
  private val csrWriteDirty = WireDefault(false.B)
  when(io.ext.csr.wen && io.ext.csr.hit && csrMsAllowed) {
    switch(csrAddr) {
      is(AmuCSRs.Mcsr.U)    { mcsrReg := io.ext.csr.wdata(11, 0); csrWriteDirty := true.B }
      is(AmuCSRs.Mxrm.U)    { mcsrReg := Cat(mcsrReg(11, 2), io.ext.csr.wdata(1, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Msat.U)    { mcsrReg := Cat(mcsrReg(11, 3), io.ext.csr.wdata(0), mcsrReg(1, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Mfflags.U) { mcsrReg := Cat(mcsrReg(11, 8), io.ext.csr.wdata(4, 0), mcsrReg(2, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Mfrm.U)    { mcsrReg := Cat(mcsrReg(11), io.ext.csr.wdata(2, 0), mcsrReg(7, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Msaten.U)  { mcsrReg := Cat(io.ext.csr.wdata(0), mcsrReg(10, 0)); csrWriteDirty := true.B }
    }
  }

  // ===========================================================================
  // In-Order WB Execution Logic
  // ===========================================================================
  private val req     = io.ext.exec.req.bits
  private val reqVld  = io.ext.exec.req.valid
  private val op      = AmuInstructions.decodeOp(req.inst)
  private val fields  = req.inst(31, 7).asTypeOf(new AmuRawInstFields)

  private val permIllegal = io.ext.csr.mstatusMsOff
  private val permVirtual = !io.ext.csr.mstatusMsOff && io.ext.csr.virtMode && io.ext.csr.vsstatusMsOff
  private val permFault   = permIllegal || permVirtual

  private val respValid   = WireDefault(false.B)
  private val respBits    = WireDefault(0.U.asTypeOf(io.ext.exec.resp.bits))
  private val setMsDirty  = WireDefault(false.B)
  private val setMsInit   = WireDefault(false.B)

  private val ctrl = Wire(new AmuCtrlIO)
  ctrl.op       := op
  ctrl.basePA   := req.rs1(47, 0)
  ctrl.stride   := req.rs2
  ctrl.md       := fields.md
  ctrl.ms1      := fields.ms1
  ctrl.ms2      := fields.ms2
  ctrl.mtileM   := mtileMReg(15, 0)
  ctrl.mtileN   := mtileNReg(15, 0)
  ctrl.mtileK   := mtileKReg(15, 0)
  ctrl.mcfg     := mcfgTable(fields.mcfgWriteIdx)
  ctrl.mcfgS1   := mcfgTable(fields.ms1(2, 0))(7, 0)
  ctrl.mcfgS2   := mcfgTable(fields.ms2(2, 0))(7, 0)
  ctrl.mcsr     := mcsrReg
  ctrl.syncIdx  := fields.syncIdx
  ctrl.debug_pc := req.pc

  cmdQueue.io.enq.valid := false.B
  cmdQueue.io.enq.bits  := ctrl

  when(reqVld) {
    when(permFault && op =/= AmuOp.minit.U) {
      respValid             := true.B
      respBits.illegalInstr := permIllegal
      respBits.virtualInstr := permVirtual
    }.elsewhen(op === AmuOp.msetcfg.U) {
      when(fields.md(4, 3).orR || !isSupportedMcfg(req.rs1)) {
        respBits.illegalInstr := true.B
      }.otherwise {
        mcfgTable(fields.mcfgWriteIdx) := req.rs1
        setMsDirty                     := true.B
      }
      respValid := true.B
    }.elsewhen(op === AmuOp.mgetcfg.U) {
      when(fields.ms1(4, 3).orR) {
        respBits.illegalInstr := true.B
      }.otherwise {
        respBits.rdData := mcfgTable(fields.mcfgReadIdx)
      }
      respValid := true.B
    }.elsewhen(op === AmuOp.minit.U) {
      setMsInit := true.B
      respValid := true.B
    }.elsewhen(AmuOp.isSetTile(op)) {
      val rawDim = Mux(AmuOp.isSetTileImm(op), Cat(0.U((XLEN - 10).W), fields.tileImm10), req.rs1)
      when(op === AmuOp.msettilem.U || op === AmuOp.msettilemi.U) {
        mtileMReg := rawDim
      }.elsewhen(op === AmuOp.msettilen.U || op === AmuOp.msettileni.U) {
        mtileNReg := rawDim
      }.otherwise {
        mtileKReg := rawDim
      }
      setMsDirty := true.B
      respValid  := true.B
    }.elsewhen(op === AmuOp.msyncregreset.U) {
      when(fields.syncIdx >= xsaiParams.numSyncRegs.U) {
        respBits.illegalInstr := true.B
      }.otherwise {
        syncReg(fields.syncIdx) := 0.U
        setMsDirty                := true.B
      }
      respValid := true.B
    }.elsewhen(AmuOp.isMatrixMem(op)) {
      val isWhole = AmuOp.isWholeMatrixMem(op)
      val isMatC  = AmuOp.isMatrixC(op)
      val isMatA  = AmuOp.isMatrixA(op)
      val illegalReg = Mux(isMatC, !fields.md(2), fields.md(2)) || fields.md(4, 3).orR
      val memCfg     = mcfgTable(fields.mcfgWriteIdx)
      val memTc      = memCfg(3, 0)
      val illegalShape = Mux(
        isMatA,
        mtileMReg > rowNum.U || mtileKReg > trlenElems(memTc),
        Mux(
          isMatC,
          mtileMReg > rowNum.U || mtileNReg > arlenElems(memTc),
          mtileNReg > rowNum.U || mtileKReg > trlenElems(memTc),
        ),
      )
      val illegalMem = illegalReg || (!isWhole && (!isSupportedMcfg(memCfg) || illegalShape))
      when(illegalMem) {
        respBits.illegalInstr := true.B
        respValid             := true.B
      }.elsewhen(cmdQueue.io.enq.ready) {
        cmdQueue.io.enq.valid := true.B
        setMsDirty            := AmuOp.isMatrixLoad(op)
        respValid             := true.B
      }
    }.elsewhen(op === AmuOp.mmacc.U || op === AmuOp.mzero.U || op === AmuOp.mrelease.U) {
      val cfgS1 = mcfgTable(fields.ms1(2, 0))
      val cfgS2 = mcfgTable(fields.ms2(2, 0))
      val cfgD  = mcfgTable(fields.md(2, 0))
      val illegalMmacc = (op === AmuOp.mmacc.U) && (
        !fields.md(2) || fields.md(4, 3).orR || fields.ms1(4, 2).orR || fields.ms2(4, 2).orR ||
          !isSupportedMcfg(cfgS1) || !isSupportedMcfg(cfgS2) || !isSupportedMcfg(cfgD) ||
          !isSupportedMmaTriple(cfgS1(3, 0), cfgS2(3, 0), cfgD(3, 0)) ||
          mtileMReg > rowNum.U || mtileNReg > rowNum.U ||
          mtileNReg > arlenElems(cfgD(3, 0)) ||
          mtileKReg > trlenElems(cfgS1(3, 0)) || mtileKReg > trlenElems(cfgS2(3, 0))
      )
      val illegalMzero    = (op === AmuOp.mzero.U) && fields.md(4, 3).orR
      val illegalMrelease = (op === AmuOp.mrelease.U) && (fields.syncIdx >= xsaiParams.numSyncRegs.U)
      when(illegalMmacc || illegalMzero || illegalMrelease) {
        respBits.illegalInstr := true.B
        respValid             := true.B
      }.elsewhen(cmdQueue.io.enq.ready) {
        cmdQueue.io.enq.valid := true.B
        setMsDirty            := true.B
        respValid             := true.B
      }
    }.elsewhen(op === AmuOp.macquire.U) {
      when(fields.syncIdx >= xsaiParams.numSyncRegs.U) {
        respBits.illegalInstr := true.B
        respValid             := true.B
      }.elsewhen(syncReg(fields.syncIdx) >= req.rs1) {
        respValid := true.B
      }
    }.elsewhen(op === AmuOp.mfence.U) {
      when(io.ext.dmemOrdered && !cmdQueue.io.deq.valid && !io.cuteFeedback.memBusy) {
        respValid := true.B
      }
    }.otherwise {
      respBits.illegalInstr := true.B
      respValid             := true.B
    }
  }

  io.ext.exec.resp.valid := respValid
  io.ext.exec.resp.bits  := respBits

  io.ext.csr.setMs.valid := setMsInit || setMsDirty || csrWriteDirty
  io.ext.csr.setMs.bits  := Mux(setMsInit, 1.U(2.W), 3.U(2.W))

  // ===========================================================================
  // Difftest Probes: DiffMatrixCSRState, DiffMcfgState, DiffMsyncEvent
  // ===========================================================================
  if (xsaiParams.enableDifftest) {
    DifftestModule.addCppMacro("CONFIG_DIFF_AMU_ARLEN", BigInt(arlenb * 8))
    DifftestModule.addCppMacro("CONFIG_DIFF_AMU_TRLEN", BigInt(xsaiParams.trlenb * 8))

    val diffMatrixCSR = DifftestModule(new DiffMatrixCSRState)
    diffMatrixCSR.coreid  := io.ext.hartId(7, 0)
    diffMatrixCSR.mcsr    := Cat(0.U((XLEN - 12).W), mcsrReg)
    diffMatrixCSR.mxrm    := Cat(0.U((XLEN - 2).W), mcsrReg(1, 0))
    diffMatrixCSR.msat    := Cat(0.U((XLEN - 1).W), mcsrReg(2))
    diffMatrixCSR.mfflags := Cat(0.U((XLEN - 5).W), mcsrReg(7, 3))
    diffMatrixCSR.mfrm    := Cat(0.U((XLEN - 3).W), mcsrReg(10, 8))
    diffMatrixCSR.msaten  := Cat(0.U((XLEN - 1).W), mcsrReg(11))
    diffMatrixCSR.tlenb   := xsaiParams.tlenb.U(XLEN.W)
    diffMatrixCSR.trlenb  := xsaiParams.trlenb.U(XLEN.W)
    diffMatrixCSR.alenb   := xsaiParams.alenb.U(XLEN.W)
    diffMatrixCSR.mtilem  := mtileMReg
    diffMatrixCSR.mtilen  := mtileNReg
    diffMatrixCSR.mtilek  := mtileKReg
    diffMatrixCSR.msync   := xsaiParams.numSyncRegs.U(XLEN.W)

    val diffMcfg = DifftestModule(new DiffMcfgState)
    diffMcfg.coreid := io.ext.hartId(7, 0)
    diffMcfg.value  := mcfgTable

    val isMsyncOp = op === AmuOp.msyncregreset.U || op === AmuOp.macquire.U || op === AmuOp.mfence.U
    val msyncCommit = reqVld && respValid && isMsyncOp && !respBits.hasException
    val diffMsync = DifftestModule(new DiffMsyncEvent, delay = 1)
    diffMsync.valid   := msyncCommit
    diffMsync.coreid  := io.ext.hartId(7, 0)
    diffMsync.index   := 0.U
    diffMsync.op      := Mux(op === AmuOp.msyncregreset.U, 0.U, Mux(op === AmuOp.macquire.U, 1.U, 2.U))
    diffMsync.msyncRd := Mux(op === AmuOp.mfence.U, 0.U, fields.syncIdx)
    diffMsync.pc      := req.pc
  }
}
