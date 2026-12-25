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

/** XSAI V3 Matrix Extension opcodes (encoded in FuOpType). */
object AmuOp {
  val width = 6
  val invalid = 0

  // Config & Init
  val msetcfg       = 0x01
  val mgetcfg       = 0x02
  val minit         = 0x03

  // Tile register config (rs1)
  val msettilem     = 0x04
  val msettilen     = 0x05
  val msettilek     = 0x06

  // Tile immediate config (raw25.tileImm12)
  val msettilemi    = 0x07
  val msettileni    = 0x08
  val msettileki    = 0x09

  // Matrix strided loads
  val mla           = 0x0a
  val mlb           = 0x0b
  val mlc           = 0x0c
  val mlat          = 0x0d
  val mlbt          = 0x0e
  val mlct          = 0x0f

  // Matrix strided stores
  val msa           = 0x10
  val msb           = 0x11
  val msc           = 0x12
  val msat          = 0x13
  val msbt          = 0x14
  val msct          = 0x15

  // Scale transfer loads & stores (replace legacy whole-tile ops)
  val mlascale      = 0x16
  val mlbscale      = 0x17
  val mlascalet     = 0x18
  val mlbscalet     = 0x19
  val msascale      = 0x1a
  val msbscale      = 0x1b
  val msascalet     = 0x1c
  val msbscalet     = 0x1d

  // Compute
  val mmacc         = 0x1e
  val mzero         = 0x1f

  // Sync & Fence
  val msyncregreset = 0x20
  val mrelease      = 0x21
  val macquire      = 0x22
  val mfence        = 0x23

  def isConfigWrite(op: UInt): Bool =
    op === msetcfg.U || isSetTile(op)

  def isSetTileReg(op: UInt): Bool =
    op === msettilem.U || op === msettilen.U || op === msettilek.U

  def isSetTileImm(op: UInt): Bool =
    op === msettilemi.U || op === msettileni.U || op === msettileki.U

  def isSetTile(op: UInt): Bool = isSetTileReg(op) || isSetTileImm(op)

  def isMatrixLoad(op: UInt): Bool =
    (op >= mla.U && op <= mlct.U) || (op >= mlascale.U && op <= mlbscalet.U)

  def isMatrixStore(op: UInt): Bool =
    (op >= msa.U && op <= msct.U) || (op >= msascale.U && op <= msbscalet.U)

  def isMatrixMem(op: UInt): Bool = isMatrixLoad(op) || isMatrixStore(op)

  def isScaleMem(op: UInt): Bool =
    op >= mlascale.U && op <= msbscalet.U

  def isMatrixTranspose(op: UInt): Bool =
    op === mlat.U || op === mlbt.U || op === mlct.U ||
      op === msat.U || op === msbt.U || op === msct.U ||
      op === mlascalet.U || op === mlbscalet.U ||
      op === msascalet.U || op === msbscalet.U

  def isMatrixA(op: UInt): Bool =
    op === mla.U || op === mlat.U || op === msa.U || op === msat.U ||
      op === mlascale.U || op === mlascalet.U || op === msascale.U || op === msascalet.U

  def isMatrixB(op: UInt): Bool =
    op === mlb.U || op === mlbt.U || op === msb.U || op === msbt.U ||
      op === mlbscale.U || op === mlbscalet.U || op === msbscale.U || op === msbscalet.U

  def isMatrixC(op: UInt): Bool =
    op === mlc.U || op === mlct.U || op === msc.U || op === msct.U

  def isComputeOrSyncModify(op: UInt): Bool =
    op === mmacc.U || op === mzero.U || op === mrelease.U || op === msyncregreset.U

  /**
   * True iff committing this instruction modifies matrix architectural state (sets mstatus.MS = Dirty):
   *   - mgetcfg, minit, msa*, ms*Whole, macquire, mfence -> false
   *   - msetcfg, msettile*, mla*, ml*Whole, mmacc, mzero, msyncregreset, mrelease -> true
   */
  def setsMsDirty(op: UInt): Bool =
    isConfigWrite(op) || isMatrixLoad(op) || isComputeOrSyncModify(op)
}

/** Matrix CSR addresses (Ztt v0.6). */
object AmuCSRs {
  // RW Matrix control & status CSRs
  val Mcsr    = 0x802
  val Mxrm    = 0x806
  val Msat    = 0x807
  val Mfflags = 0x808
  val Mfrm    = 0x809
  val Msaten  = 0x80a

  // RO Hardware geometry & active tile dimension CSRs
  val Tlenb   = 0xcc1
  val Trlenb  = 0xcc2
  val Alenb   = 0xcc3
  val Mtilem  = 0xcc4
  val Mtilen  = 0xcc5
  val Mtilek  = 0xcc6
  val Msync   = 0xcc7

  val allAddrs: Seq[Int] = Seq(
    Mcsr, Mxrm, Msat, Mfflags, Mfrm, Msaten,
    Tlenb, Trlenb, Alenb, Mtilem, Mtilen, Mtilek, Msync
  )

  def isMatrixCsr(addr: UInt): Bool =
    allAddrs.map(a => addr === a.U(12.W)).reduce(_ || _)

  def isReadOnlyCsr(addr: UInt): Bool =
    addr === Tlenb.U || addr === Trlenb.U || addr === Alenb.U ||
      addr === Mtilem.U || addr === Mtilen.U || addr === Mtilek.U || addr === Msync.U
}

/** RISC-V custom-1 (opcode = 7'b0101011 = 0x2b) instruction encodings & decode table. */
case class AmuDecodeRow(
  pat: BitPat, op: Int, src1: Boolean, src2: Boolean, rfWen: Boolean,
  noSpec: Boolean, blockBack: Boolean, flushPipe: Boolean
)

trait AmuEncodings {
  // Custom-1 opcode = 0101011 (0x2b)
  // Config & Init (funct3 = 000)
  val MSETCFG       = BitPat("b0100001_00000_?????_000_00???_0101011")
  val MGETCFG       = BitPat("b0101000_00000_00???_000_?????_0101011")
  val MINIT         = BitPat("b0000000_00000_00000_000_00000_0101011")
  val MSETTILEM     = BitPat("b0010001_00000_?????_000_00000_0101011")
  val MSETTILEN     = BitPat("b0011001_00000_?????_000_00000_0101011")
  val MSETTILEK     = BitPat("b0001001_00000_?????_000_00000_0101011")

  // Tile immediate config (funct3 = 000, inst[24:15] = 10-bit imm)
  val MSETTILEMI    = BitPat("b0010000_??????????_000_00000_0101011")
  val MSETTILENI    = BitPat("b0011000_??????????_000_00000_0101011")
  val MSETTILEKI    = BitPat("b0001000_??????????_000_00000_0101011")

  // Sync & Fence (funct3 = 100, syncIdx = inst[24:20])
  val MSYNCREGRESET = BitPat("b1000000_?????_00000_100_00000_0101011")
  val MRELEASE      = BitPat("b1001000_?????_00000_100_00000_0101011")
  val MACQUIRE      = BitPat("b1010000_?????_?????_100_00000_0101011")
  val MFENCE        = BitPat("b1011000_00000_00000_100_00000_0101011")

  // Strided Matrix Loads (funct3 = 001, inst[25] = 0; A/B: tr0..tr3 = 000??, C: acc0..acc3 = 001??)
  val MLA           = BitPat("b0000000_?????_?????_001_000??_0101011")
  val MLB           = BitPat("b0001000_?????_?????_001_000??_0101011")
  val MLC           = BitPat("b0010000_?????_?????_001_001??_0101011")
  val MLAT          = BitPat("b0100000_?????_?????_001_000??_0101011")
  val MLBT          = BitPat("b0101000_?????_?????_001_000??_0101011")
  val MLCT          = BitPat("b0110000_?????_?????_001_001??_0101011")

  // Strided Matrix Stores (funct3 = 001, inst[25] = 1)
  val MSA           = BitPat("b0000001_?????_?????_001_000??_0101011")
  val MSB           = BitPat("b0001001_?????_?????_001_000??_0101011")
  val MSC           = BitPat("b0010001_?????_?????_001_001??_0101011")
  val MSAT          = BitPat("b0100001_?????_?????_001_000??_0101011")
  val MSBT          = BitPat("b0101001_?????_?????_001_000??_0101011")
  val MSCT          = BitPat("b0110001_?????_?????_001_001??_0101011")

  // Scale Transfer Loads & Stores (funct3 = 001, inst[31] = 1, tr0..tr3 = 000??)
  val MLASCALE      = BitPat("b1000000_?????_?????_001_000??_0101011")
  val MLBSCALE      = BitPat("b1001000_?????_?????_001_000??_0101011")
  val MLASCALET     = BitPat("b1100000_?????_?????_001_000??_0101011")
  val MLBSCALET     = BitPat("b1101000_?????_?????_001_000??_0101011")
  val MSASCALE      = BitPat("b1000001_?????_?????_001_000??_0101011")
  val MSBSCALE      = BitPat("b1001001_?????_?????_001_000??_0101011")
  val MSASCALET     = BitPat("b1100001_?????_?????_001_000??_0101011")
  val MSBSCALET     = BitPat("b1101001_?????_?????_001_000??_0101011")

  // Compute (funct3 = 010 / 011; mmacc: ms1,ms2 in tr0..tr3, md in acc0..acc3)
  val MMACC         = BitPat("b0000000_000??_000??_010_001??_0101011")
  val MZERO         = BitPat("b0000000_00000_00000_011_00???_0101011")

  val entries: Seq[AmuDecodeRow] = Seq(
    AmuDecodeRow(MSETCFG,       AmuOp.msetcfg,       src1 = true,  src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = true),
    AmuDecodeRow(MGETCFG,       AmuOp.mgetcfg,       src1 = false, src2 = false, rfWen = true,  noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MINIT,         AmuOp.minit,         src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    // Tile reg config (rd = 00000, no GPR writeback)
    AmuDecodeRow(MSETTILEM,     AmuOp.msettilem,     src1 = true,  src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MSETTILEN,     AmuOp.msettilen,     src1 = true,  src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MSETTILEK,     AmuOp.msettilek,     src1 = true,  src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    // Tile imm config (rd = 00000, no GPR writeback)
    AmuDecodeRow(MSETTILEMI,    AmuOp.msettilemi,    src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MSETTILENI,    AmuOp.msettileni,    src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MSETTILEKI,    AmuOp.msettileki,    src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    // Strided Matrix Loads (rfWen = false; rd encodes tile md)
    AmuDecodeRow(MLA,           AmuOp.mla,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLB,           AmuOp.mlb,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLC,           AmuOp.mlc,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLAT,          AmuOp.mlat,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLBT,          AmuOp.mlbt,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLCT,          AmuOp.mlct,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    // Strided Matrix Stores
    AmuDecodeRow(MSA,           AmuOp.msa,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSB,           AmuOp.msb,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSC,           AmuOp.msc,           src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSAT,          AmuOp.msat,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSBT,          AmuOp.msbt,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSCT,          AmuOp.msct,          src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    // Scale Transfer Loads & Stores
    AmuDecodeRow(MLASCALE,      AmuOp.mlascale,      src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLBSCALE,      AmuOp.mlbscale,      src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLASCALET,     AmuOp.mlascalet,     src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MLBSCALET,     AmuOp.mlbscalet,     src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSASCALE,      AmuOp.msascale,      src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSBSCALE,      AmuOp.msbscale,      src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSASCALET,     AmuOp.msascalet,     src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MSBSCALET,     AmuOp.msbscalet,     src1 = true,  src2 = true,  rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    // Compute
    AmuDecodeRow(MMACC,         AmuOp.mmacc,         src1 = false, src2 = false, rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MZERO,         AmuOp.mzero,         src1 = false, src2 = false, rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    // Sync & Fence
    AmuDecodeRow(MSYNCREGRESET, AmuOp.msyncregreset, src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MRELEASE,      AmuOp.mrelease,      src1 = false, src2 = false, rfWen = false, noSpec = false, blockBack = false, flushPipe = false),
    AmuDecodeRow(MACQUIRE,      AmuOp.macquire,      src1 = true,  src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = false),
    AmuDecodeRow(MFENCE,        AmuOp.mfence,        src1 = false, src2 = false, rfWen = false, noSpec = true,  blockBack = true,  flushPipe = true),
  )

  def decodeOp(inst: UInt): UInt =
    PriorityMux(entries.map(row => (inst === row.pat) -> row.op.U(AmuOp.width.W)) :+
      (true.B -> AmuOp.invalid.U(AmuOp.width.W)))
}
