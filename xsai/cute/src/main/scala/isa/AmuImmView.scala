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

package xsai.isa

import chisel3._
import chisel3.util._
import chisel3.experimental.dataview._

/** Strongly-typed zero-cost view of raw instruction bits inst[31:7] (25 bits, MSB-first) */
class AmuRawInstFields extends Bundle {
  val funct7 = UInt(7.W)
  val ms2    = UInt(5.W)
  val ms1    = UInt(5.W)
  val funct3 = UInt(3.W)
  val md     = UInt(5.W)

  /** 10-bit immediate for msettile{m,n,k}i (inst[24:15]) */
  def tileImm10: UInt = Cat(ms2, ms1)

  /** 3-bit mcfg index for msetcfg / matrix ops (inst[9:7]) */
  def mcfgWriteIdx: UInt = md(2, 0)

  /** 3-bit mcfg index for mgetcfg (inst[17:15]) */
  def mcfgReadIdx: UInt = ms1(2, 0)

  /** 5-bit index into msyncRegs (inst[24:20]) */
  def syncIdx: UInt = ms2
}

/** Zero-cost DataView projection exposing tile indices & opcode subfields */
class AmuTileOperandsView extends Bundle {
  val ms2 = UInt(5.W)
  val ms1 = UInt(5.W)
  val md  = UInt(5.W)
}

object AmuImmView {
  implicit val tileOperandsView: DataView[AmuRawInstFields, AmuTileOperandsView] = PartialDataView(
    _ => new AmuTileOperandsView,
    _.ms2 -> _.ms2,
    _.ms1 -> _.ms1,
    _.md  -> _.md,
  )

  /** Unpack 25-bit raw instruction payload inst[31:7] into strongly-typed AmuRawInstFields */
  def viewRaw25(raw25: UInt): AmuRawInstFields = {
    raw25(24, 0).asTypeOf(new AmuRawInstFields)
  }
}
