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

import xsai.isa.AmuOp

/** Committed physical-address micro-command from PreCommitQueue to CUTE engine / GoldenModel */
class MatrixCommand(paBits: Int, debug: Boolean) extends Bundle {
  val op      = UInt(AmuOp.width.W)
  val basePA  = UInt(paBits.W)
  val stride  = UInt(64.W)
  val md      = UInt(5.W)
  val ms1     = UInt(5.W)
  val ms2     = UInt(5.W)
  val mtileM  = UInt(16.W)
  val mtileN  = UInt(16.W)
  val mtileK  = UInt(16.W)
  val mcfg    = UInt(64.W)
  val mcfgS1  = UInt(8.W)
  val mcfgS2  = UInt(8.W)
  val mcsr    = UInt(12.W)
  val syncIdx = UInt(5.W)
  val debug_pc = Option.when(debug)(UInt(64.W))
}

/** CUTE engine completion callback (mrelease pulse & busy indicator) */
class CuteFeedbackIO extends Bundle {
  val releaseValid = Output(Bool())
  val releaseIdx   = Output(UInt(5.W))
  val memBusy      = Output(Bool())
}


case class QueueParams(depth: Int, commitWidth: Int, tagBits: Int, paBits: Int, debug: Boolean,
                       retireOnIssue: Boolean = false) {
  require(depth > 0 && commitWidth > 0 && commitWidth <= depth)
  require(tagBits >= 2 && (!retireOnIssue || commitWidth == 1))
  def command = new MatrixCommand(paBits, debug || retireOnIssue)
}

case class DuParams(queue: QueueParams, numSyncRegs: Int, tlenb: Int, trlenb: Int, alenb: Int,
                    bare: Boolean = false, csrWriteDirty: Boolean = false,
                    mcfgDelay: Int = 0, msyncDelay: Int = 1) {
  require(numSyncRegs >= 1 && numSyncRegs <= 32)
}

class Retirement(q: QueueParams) extends Bundle {
  val commit = Vec(q.commitWidth, Valid(UInt(q.tagBits.W)))
  val pc = Vec(q.commitWidth, UInt(64.W))
  val redirect = Valid(UInt(q.tagBits.W))
  val flushSelf = Bool()

  // The high bit is the wrap flag. The low bits order slots within one lap.
  def flushed(tag: UInt): Bool = {
    val pivot = redirect.bits
    val hi = q.tagBits - 1
    val younger = (tag(hi) ^ pivot(hi)) ^ (tag(hi - 1, 0) > pivot(hi - 1, 0))
    redirect.valid && (younger || (flushSelf && tag === pivot))
  }

  def matches(tag: UInt): Vec[Bool] =
    VecInit(commit.map(c => c.valid && c.bits === tag && !flushed(tag)))
}

class ExecReq(q: QueueParams) extends Bundle {
  val fuOpType = UInt(AmuOp.width.W)
  val rs1Data = UInt(64.W)
  val rs2Data = UInt(64.W)
  val raw25 = UInt(25.W)
  val tag = UInt(q.tagBits.W)
  val seqId = UInt(2.W)
}

class ExecResp extends Bundle {
  val rdData = UInt(64.W)
  val seqId = UInt(2.W)
  val illegalInstr = Bool()
  val virtualInstr = Bool()
  val accessFault = Bool()
  val pageFault = Bool()
  val guestPageFault = Bool()
  val isStore = Bool()
}

class MatrixCsrIO extends Bundle {
  val addr = Input(UInt(12.W))
  val wen = Input(Bool())
  val wdata = Input(UInt(64.W))
  val rdata = Output(UInt(64.W))
  val hit = Output(Bool())
  val mstatusMsOff = Input(Bool())
  val vsstatusMsOff = Input(Bool())
  val virtMode = Input(Bool())
  val setMs = Valid(UInt(2.W))
}
