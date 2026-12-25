/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xsai.du

import chisel3._
import chisel3.util._

import difftest.{DiffMatrixCSRState, DiffMcfgState, DiffMsyncEvent, DifftestModule}
import xsai.isa.{AmuCSRs, AmuOp, AmuRawInstFields}

class DecoupledUnit(val xsaiParams: DuParams) extends Module {
  private val q = xsaiParams.queue
  private val XLEN = 64
  val io = IO(new Bundle {
    val exec = new Bundle {
      val req = Flipped(Decoupled(new ExecReq(q)))
      val resp = Valid(new ExecResp)
      val abort = Input(Bool())
    }
    val extCsr = new MatrixCsrIO
    val retire = Input(new Retirement(q))
    val storesEmpty = Input(Bool())
    val flushSb = Output(Bool())
    val sfence = Input(Bool())
    val translation = new MatrixTranslationIO(q.paBits)
    val cuteCmd = Decoupled(q.command)
    val cuteFeedback = Flipped(new CuteFeedbackIO)
    val hartId = Input(UInt(8.W))
  })

  private val utlb = Module(new SingleAddrUTlb(q.paBits, xsaiParams.bare))
  utlb.io.mmu <> io.translation
  utlb.io.abort := io.exec.abort
  utlb.io.sfence := io.sfence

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
    raw(7, 4) === 0.U

  private def isBlockScaledType(tc: UInt): Bool =
    tc === 5.U || tc === 6.U || tc === 13.U || tc === 14.U || tc === 15.U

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
    13.U -> (xsaiParams.trlenb * 2).U,
    14.U -> xsaiParams.trlenb.U,
    15.U -> xsaiParams.trlenb.U,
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
    13.U -> (arlenb * 2).U,
    14.U -> arlenb.U,
    15.U -> arlenb.U,
  ))

  private def isSupportedMmaTriple(tcS1: UInt, tcS2: UInt, tcD: UInt): Bool = {
    val isScaledS1 = isBlockScaledType(tcS1)
    val isScaledS2 = isBlockScaledType(tcS2)
    val isScaled   = isScaledS1 || isScaledS2
    val validScaled = isScaledS1 && isScaledS2 && tcS1 === tcS2 && tcD === 12.U && (mcsrReg(10, 8) <= 4.U)
    val isInt8S1 = tcS1 === 2.U || tcS1 === 3.U
    val isInt8S2 = tcS2 === 2.U || tcS2 === 3.U
    val isInt4S1 = tcS1 === 0.U || tcS1 === 1.U
    val isInt4S2 = tcS2 === 0.U || tcS2 === 1.U
    val sameFp8  = (tcS1 === 7.U && tcS2 === 7.U) || (tcS1 === 8.U && tcS2 === 8.U)
    val validUnscaled =
      (isInt8S1 && isInt8S2 && tcD === 4.U) ||
      (isInt4S1 && isInt4S2 && tcD === 4.U) ||
      (sameFp8 && (tcD === 9.U || tcD === 10.U || tcD === 12.U)) ||
      (tcS1 === 9.U && tcS2 === 9.U && (tcD === 9.U || tcD === 12.U)) ||
      (tcS1 === 10.U && tcS2 === 10.U && tcD === 12.U) ||
      (tcS1 === 11.U && tcS2 === 11.U && tcD === 12.U) ||
      (tcS1 === 12.U && tcS2 === 12.U && tcD === 12.U)
    Mux(isScaled, validScaled, validUnscaled)
  }

  private val preCommit = Module(new PreCommitQueue(q))
  preCommit.io.retire := io.retire
  io.cuteCmd <> preCommit.io.deq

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
  private val csrAddr = io.extCsr.addr
  io.extCsr.hit := AmuCSRs.isMatrixCsr(csrAddr)

  io.extCsr.rdata := MuxLookup(csrAddr, 0.U(XLEN.W))(Seq(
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

  private val csrMsAllowed = !io.extCsr.mstatusMsOff && !(io.extCsr.virtMode && io.extCsr.vsstatusMsOff)
  private val csrWriteDirty = WireDefault(false.B)
  when(io.extCsr.wen && io.extCsr.hit && csrMsAllowed) {
    switch(csrAddr) {
      is(AmuCSRs.Mcsr.U)    { mcsrReg := io.extCsr.wdata(11, 0); csrWriteDirty := true.B }
      is(AmuCSRs.Mxrm.U)    { mcsrReg := Cat(mcsrReg(11, 2), io.extCsr.wdata(1, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Msat.U)    { mcsrReg := Cat(mcsrReg(11, 3), io.extCsr.wdata(0), mcsrReg(1, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Mfflags.U) { mcsrReg := Cat(mcsrReg(11, 8), io.extCsr.wdata(4, 0), mcsrReg(2, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Mfrm.U)    { mcsrReg := Cat(mcsrReg(11), io.extCsr.wdata(2, 0), mcsrReg(7, 0)); csrWriteDirty := true.B }
      is(AmuCSRs.Msaten.U)  { mcsrReg := Cat(io.extCsr.wdata(0), mcsrReg(10, 0)); csrWriteDirty := true.B }
    }
  }

  private val s_idle :: s_wait_utlb :: s_wait_enq :: s_wait_acquire :: s_wait_fence :: s_fault :: Nil = Enum(6)
  private val state   = RegInit(s_idle)
  private val reqReg  = Reg(new ExecReq(q))
  private val paReg   = Reg(UInt(q.paBits.W))

  private val activeReq = Mux(state === s_idle, io.exec.req.bits, reqReg)
  private val activeOp  = activeReq.fuOpType
  private val fields    = activeReq.raw25.asTypeOf(new AmuRawInstFields)

  // Highest-priority MS permission check
  private val permIllegal = io.extCsr.mstatusMsOff
  private val permVirtual = !io.extCsr.mstatusMsOff && io.extCsr.virtMode && io.extCsr.vsstatusMsOff
  private val permFault   = permIllegal || permVirtual

  // Helper to construct AmuCtrlIO from active request + resolved PA
  private def buildCtrl(basePA: UInt): MatrixCommand = {
    val ctrl = Wire(q.command)
    ctrl.op      := activeOp
    ctrl.basePA  := basePA
    ctrl.stride  := activeReq.rs2Data
    ctrl.md      := fields.md
    ctrl.ms1     := fields.ms1
    ctrl.ms2     := fields.ms2
    ctrl.mtileM  := mtileMReg(15, 0)
    ctrl.mtileN  := mtileNReg(15, 0)
    ctrl.mtileK  := mtileKReg(15, 0)
    ctrl.mcfg    := mcfgTable(fields.mcfgWriteIdx)
    ctrl.mcfgS1  := mcfgTable(fields.ms1(2, 0))(7, 0)
    ctrl.mcfgS2  := mcfgTable(fields.ms2(2, 0))(7, 0)
    ctrl.mcsr    := mcsrReg
    ctrl.syncIdx := fields.syncIdx
    ctrl.debug_pc.foreach(_ := 0.U)
    ctrl
  }

  // Default signal assignments
  io.exec.req.ready := state === s_idle && !io.exec.abort

  private val respValid = WireInit(false.B)
  private val respBits  = WireInit(0.U.asTypeOf(new ExecResp))

  private val directSetMsDirty = WireInit(false.B)
  private val directSetMsInit  = WireInit(false.B)

  respBits.seqId := activeReq.seqId
  preCommit.io.enq.bits.tag := activeReq.tag
  preCommit.io.enq.valid           := false.B
  preCommit.io.enq.bits.ctrl       := buildCtrl(paReg)
  preCommit.io.enq.bits.setMsDirty := AmuOp.setsMsDirty(activeOp)

  utlb.io.port.req.valid      := false.B
  utlb.io.port.req.bits.vaddr := activeReq.rs1Data

  utlb.io.port.req.bits.store := AmuOp.isMatrixStore(activeOp)
  private val faultReg = Reg(chiselTypeOf(utlb.io.port.resp.fault))

  switch(state) {
    is(s_idle) {
      when(io.exec.req.fire) {
        when(permFault && activeOp =/= AmuOp.minit.U) {
          // MS permission fault: immediate exception without state change or setMs
          respValid             := true.B
          respBits.illegalInstr := permIllegal
          respBits.virtualInstr := permVirtual
        }.elsewhen(activeOp === AmuOp.msetcfg.U) {
          // msetcfg: validate selector & type encoding, write mcfgTable(rd[2:0]) and set MS = Dirty
          when(fields.md(4, 3).orR || !isSupportedMcfg(activeReq.rs1Data)) {
            respBits.illegalInstr := true.B
          }.otherwise {
            mcfgTable(fields.mcfgWriteIdx) := activeReq.rs1Data
            directSetMsDirty               := true.B
          }
          respValid := true.B
        }.elsewhen(activeOp === AmuOp.mgetcfg.U) {
          // mgetcfg (read-only): validate selector (0..7) and read mcfgTable(rs1[2:0]); does not set MS = Dirty
          when(fields.ms1(4, 3).orR) {
            respBits.illegalInstr := true.B
          }.otherwise {
            respBits.rdData := mcfgTable(fields.mcfgReadIdx)
          }
          respValid := true.B
        }.elsewhen(activeOp === AmuOp.minit.U) {
          // minit: enable matrix extension by writing mstatus.MS = Initial (2'b01)
          directSetMsInit := true.B
          respValid       := true.B
        }.elsewhen(AmuOp.isSetTile(activeOp)) {
          // msettile{m,n,k}[i]: write raw XLEN-bit dimension without clamping and set MS = Dirty
          val rawDim = Mux(AmuOp.isSetTileImm(activeOp), Cat(0.U((XLEN - 10).W), fields.tileImm10), activeReq.rs1Data)
          when(activeOp === AmuOp.msettilem.U || activeOp === AmuOp.msettilemi.U) {
            mtileMReg := rawDim
          }.elsewhen(activeOp === AmuOp.msettilen.U || activeOp === AmuOp.msettileni.U) {
            mtileNReg := rawDim
          }.otherwise {
            mtileKReg := rawDim
          }
          directSetMsDirty := true.B
          respValid        := true.B
        }.elsewhen(activeOp === AmuOp.msyncregreset.U) {
          // msyncregreset: validate syncIdx, clear sync counter, and set MS = Dirty
          when(fields.syncIdx >= xsaiParams.numSyncRegs.U) {
            respBits.illegalInstr := true.B
          }.otherwise {
            syncReg(fields.syncIdx) := 0.U
            directSetMsDirty          := true.B
          }
          respValid := true.B
        }.elsewhen(AmuOp.isMatrixMem(activeOp)) {
          // Matrix / scale load & store: validate register class, mcfg & tile shape before uTLB
          val isScale      = AmuOp.isScaleMem(activeOp)
          val isWholeScale = isScale && !AmuOp.isMatrixTranspose(activeOp) && (fields.ms2 === 0.U)
          val isMatC       = AmuOp.isMatrixC(activeOp)
          val isMatA       = AmuOp.isMatrixA(activeOp)
          val illegalReg   = Mux(isMatC, !fields.md(2), fields.md(2)) || fields.md(4, 3).orR
          val memCfg       = mcfgTable(fields.mcfgWriteIdx)
          val memTc        = memCfg(3, 0)
          val illegalShape = Mux(
            isMatA,
            mtileMReg > rowNum.U || mtileKReg > trlenElems(memTc),
            Mux(
              isMatC,
              mtileMReg > rowNum.U || mtileNReg > arlenElems(memTc),
              mtileNReg > rowNum.U || mtileKReg > trlenElems(memTc),
            ),
          )
          val illegalScaleType = isScale && !isBlockScaledType(memTc)
          val illegalMem = illegalReg || (!isWholeScale && (!isSupportedMcfg(memCfg) || illegalScaleType || illegalShape))
          val emptyScale = isScale && !isWholeScale && (Mux(isMatA, mtileMReg === 0.U, mtileNReg === 0.U) || mtileKReg === 0.U)
          when(illegalMem) {
            respBits.illegalInstr := true.B
            respValid             := true.B
          }.elsewhen(emptyScale) {
            respValid := true.B
          }.otherwise {
            utlb.io.port.req.valid      := true.B
            utlb.io.port.req.bits.vaddr := activeReq.rs1Data
            when(utlb.io.port.resp.hit) {
              when(utlb.io.port.resp.fault.asUInt.orR) {
                reqReg := io.exec.req.bits
                faultReg := utlb.io.port.resp.fault
                state := s_fault
              }.otherwise {
                preCommit.io.enq.valid           := true.B
                preCommit.io.enq.bits.ctrl       := buildCtrl(utlb.io.port.resp.paddr)
                preCommit.io.enq.bits.setMsDirty := AmuOp.isMatrixLoad(activeOp) // Loads dirty MS; stores do not
                when(preCommit.io.enq.ready) {
                  respValid := true.B
                }.otherwise {
                  reqReg := io.exec.req.bits
                  paReg  := utlb.io.port.resp.paddr
                  state  := s_wait_enq
                }
              }
            }.otherwise {
              reqReg := io.exec.req.bits
              state  := s_wait_utlb
            }
          }
        }.elsewhen(activeOp === AmuOp.mmacc.U || activeOp === AmuOp.mzero.U || activeOp === AmuOp.mrelease.U) {
          // Compute & mrelease: validate mmacc/mzero operands, then enqueue into PreCommitQueue with setMsDirty = true
          val cfgS1 = mcfgTable(fields.ms1(2, 0))
          val cfgS2 = mcfgTable(fields.ms2(2, 0))
          val cfgD  = mcfgTable(fields.md(2, 0))
          val illegalMmacc = (activeOp === AmuOp.mmacc.U) && (
            !fields.md(2) || fields.md(4, 3).orR || fields.ms1(4, 2).orR || fields.ms2(4, 2).orR ||
              !isSupportedMcfg(cfgS1) || !isSupportedMcfg(cfgS2) || !isSupportedMcfg(cfgD) ||
              !isSupportedMmaTriple(cfgS1(3, 0), cfgS2(3, 0), cfgD(3, 0)) ||
              mtileMReg > rowNum.U || mtileNReg > rowNum.U ||
              mtileNReg > arlenElems(cfgD(3, 0)) ||
              mtileKReg > trlenElems(cfgS1(3, 0)) || mtileKReg > trlenElems(cfgS2(3, 0))
          )
          val illegalMzero    = (activeOp === AmuOp.mzero.U) && fields.md(4, 3).orR
          val illegalMrelease = (activeOp === AmuOp.mrelease.U) && (fields.syncIdx >= xsaiParams.numSyncRegs.U)
          when(illegalMmacc || illegalMzero || illegalMrelease) {
            respBits.illegalInstr := true.B
            respValid             := true.B
          }.otherwise {
            preCommit.io.enq.valid           := true.B
            preCommit.io.enq.bits.ctrl       := buildCtrl(0.U)
            preCommit.io.enq.bits.setMsDirty := true.B
            when(preCommit.io.enq.ready) {
              respValid := true.B
            }.otherwise {
              reqReg := io.exec.req.bits
              paReg  := 0.U
              state  := s_wait_enq
            }
          }
        }.elsewhen(activeOp === AmuOp.macquire.U) {
          // macquire: validate syncIdx, then wait until msyncRegs(idx) >= rs1Data; does not set MS = Dirty
          when(fields.syncIdx >= xsaiParams.numSyncRegs.U) {
            respBits.illegalInstr := true.B
            respValid             := true.B
          }.otherwise {
            val curCnt = syncReg(fields.syncIdx)
            when(curCnt >= activeReq.rs1Data) {
              respValid := true.B
            }.otherwise {
              reqReg := io.exec.req.bits
              state  := s_wait_acquire
            }
          }
        }.elsewhen(activeOp === AmuOp.mfence.U) {
          // Sample the store drain and CUTE status after entering the fence state.
          reqReg := io.exec.req.bits
          state  := s_wait_fence
        }.otherwise {
          respBits.illegalInstr := true.B
          respValid             := true.B
        }
      }
    }

    is(s_wait_utlb) {
      when(io.exec.abort) {
        // Abort during uTLB miss: drop request without enqueuing or setting MS = Dirty
        state := s_idle
      }.otherwise {
        when(utlb.io.port.resp.hit) {
          when(utlb.io.port.resp.fault.asUInt.orR) {
            faultReg := utlb.io.port.resp.fault
            state := s_fault
          }.otherwise {
            preCommit.io.enq.valid           := true.B
            preCommit.io.enq.bits.ctrl       := buildCtrl(utlb.io.port.resp.paddr)
            preCommit.io.enq.bits.setMsDirty := AmuOp.isMatrixLoad(activeOp)
            when(preCommit.io.enq.ready) {
              respValid := true.B
              state     := s_idle
            }.otherwise {
              paReg := utlb.io.port.resp.paddr
              state := s_wait_enq
            }
          }
        }
      }
    }

    is(s_fault) {
      when(!io.exec.abort) {
        respValid := true.B
        respBits.accessFault := faultReg.af
        respBits.pageFault := faultReg.pf
        respBits.guestPageFault := faultReg.gpf
        respBits.isStore := AmuOp.isMatrixStore(reqReg.fuOpType)
      }
      state := s_idle
    }

    is(s_wait_enq) {
      when(io.exec.abort) {
        state := s_idle
      }.otherwise {
        preCommit.io.enq.valid           := true.B
        preCommit.io.enq.bits.ctrl       := buildCtrl(paReg)
        preCommit.io.enq.bits.setMsDirty := AmuOp.setsMsDirty(activeOp)
        when(preCommit.io.enq.ready) {
          respValid := true.B
          state     := s_idle
        }
      }
    }

    is(s_wait_acquire) {
      when(io.exec.abort) {
        // Immediately release macquire wait on interrupt/flush without changing any state
        state := s_idle
      }.otherwise {
        val curCnt = syncReg(fields.syncIdx)
        when(curCnt >= reqReg.rs1Data) {
          respValid := true.B
          state     := s_idle
        }
      }
    }

    is(s_wait_fence) {
      when(io.exec.abort) {
        state := s_idle
      }.otherwise {
        val fenceDone = io.storesEmpty && preCommit.io.empty && !io.cuteFeedback.memBusy
        when(fenceDone) {
          respValid := true.B
          state     := s_idle
        }
      }
    }
  }

  private val draining = !io.storesEmpty || !preCommit.io.empty || io.cuteFeedback.memBusy
  io.flushSb := draining && !io.exec.abort && (state === s_wait_fence ||
    (io.exec.req.fire && !permFault && activeOp === AmuOp.mfence.U))
  io.exec.resp.valid := respValid
  io.exec.resp.bits := respBits
  io.extCsr.setMs.valid := directSetMsInit || directSetMsDirty || (xsaiParams.csrWriteDirty.B && csrWriteDirty) || preCommit.io.setMsDirty
  io.extCsr.setMs.bits := Mux(directSetMsInit, 1.U, 3.U)

  // ===========================================================================
  // Difftest Probes: DiffMatrixCSRState, DiffMcfgState, DiffMsyncEvent
  // ===========================================================================
  if (q.debug) {
    DifftestModule.addCppMacro("CONFIG_DIFF_AMU_ARLEN", BigInt(arlenb * 8))
    DifftestModule.addCppMacro("CONFIG_DIFF_AMU_TRLEN", BigInt(xsaiParams.trlenb * 8))

    val diffMatrixCSR = DifftestModule(new DiffMatrixCSRState)
    diffMatrixCSR.coreid  := io.hartId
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

    val diffMcfg = DifftestModule(new DiffMcfgState, delay = xsaiParams.mcfgDelay)
    diffMcfg.coreid := io.hartId
    diffMcfg.value  := mcfgTable

    // A synchronous operation may retire immediately or wait for a later commit.
    val sync = activeOp === AmuOp.msyncregreset.U || activeOp === AmuOp.macquire.U || activeOp === AmuOp.mfence.U
    val issued = respValid && sync && !respBits.illegalInstr && !respBits.virtualInstr &&
      !io.retire.flushed(activeReq.tag)
    val pending = RegInit(false.B)
    val tag = Reg(UInt(q.tagBits.W))
    val op = Reg(UInt(2.W))
    val rd = Reg(UInt(5.W))
    val syncOp = Mux(activeOp === AmuOp.msyncregreset.U, 0.U, Mux(activeOp === AmuOp.macquire.U, 1.U, 2.U))
    val syncRd = Mux(activeOp === AmuOp.mfence.U, 0.U, fields.syncIdx)
    val immediate = q.retireOnIssue.B && issued
    val hits = io.retire.matches(Mux(immediate, activeReq.tag, tag))
    val committed = (pending || immediate) && hits.asUInt.orR
    when(io.retire.flushed(tag) || committed) { pending := false.B }
    when(issued && !(immediate && committed)) {
      pending := true.B
      tag := activeReq.tag
      op := syncOp
      rd := syncRd
    }
    val diffMsync = DifftestModule(new DiffMsyncEvent, delay = xsaiParams.msyncDelay)
    diffMsync.valid := committed
    diffMsync.coreid := io.hartId
    diffMsync.index := 0.U
    diffMsync.op := Mux(immediate, syncOp, op)
    diffMsync.msyncRd := Mux(immediate, syncRd, rd)
    diffMsync.pc := Mux1H(hits, io.retire.pc)
  }
}
