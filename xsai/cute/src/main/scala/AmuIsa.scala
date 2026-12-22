package freechips.rocketchip.system

import chisel3._
import chisel3.util._
import freechips.rocketchip.tile.RocketExtDecodeRow

/** XSAI V3 / AME Matrix Extension opcodes. */
object AmuOp {
  val width = 6

  val invalid       = 0x00
  val msetcfg       = 0x01
  val mgetcfg       = 0x02
  val minit         = 0x03

  val msettilem     = 0x04
  val msettilen     = 0x05
  val msettilek     = 0x06

  val msettilemi    = 0x07
  val msettileni    = 0x08
  val msettileki    = 0x09

  val mla           = 0x0a
  val mlb           = 0x0b
  val mlc           = 0x0c
  val mlat          = 0x0d
  val mlbt          = 0x0e
  val mlct          = 0x0f

  val msa           = 0x10
  val msb           = 0x11
  val msc           = 0x12
  val msat          = 0x13
  val msbt          = 0x14
  val msct          = 0x15

  val mlaWhole      = 0x16
  val mlbWhole      = 0x17
  val mlcWhole      = 0x18
  val mscWhole      = 0x19
  val msaWhole      = 0x1a
  val msbWhole      = 0x1b

  val mmacc         = 0x1c
  val mzero         = 0x1d

  val msyncregreset = 0x1e
  val mrelease      = 0x1f
  val macquire      = 0x20
  val mfence        = 0x21

  def isConfigWrite(op: UInt): Bool = op === msetcfg.U || isSetTile(op)
  def isSetTileReg(op: UInt): Bool  = op === msettilem.U || op === msettilen.U || op === msettilek.U
  def isSetTileImm(op: UInt): Bool  = op === msettilemi.U || op === msettileni.U || op === msettileki.U
  def isSetTile(op: UInt): Bool     = isSetTileReg(op) || isSetTileImm(op)
  def isMatrixLoad(op: UInt): Bool  = (op >= mla.U && op <= mlct.U) || (op >= mlaWhole.U && op <= mlcWhole.U)
  def isMatrixStore(op: UInt): Bool = (op >= msa.U && op <= msct.U) || (op >= mscWhole.U && op <= msbWhole.U)
  def isMatrixMem(op: UInt): Bool   = isMatrixLoad(op) || isMatrixStore(op)
  def isWholeMatrixMem(op: UInt): Bool = op >= mlaWhole.U && op <= msbWhole.U
  def isMatrixA(op: UInt): Bool =
    op === mla.U || op === mlat.U || op === msa.U || op === msat.U || op === mlaWhole.U || op === msaWhole.U
  def isMatrixB(op: UInt): Bool =
    op === mlb.U || op === mlbt.U || op === msb.U || op === msbt.U || op === mlbWhole.U || op === msbWhole.U
  def isMatrixC(op: UInt): Bool =
    op === mlc.U || op === mlct.U || op === msc.U || op === msct.U || op === mlcWhole.U || op === mscWhole.U
  def isComputeOrSyncModify(op: UInt): Bool =
    op === mmacc.U || op === mzero.U || op === mrelease.U || op === msyncregreset.U
  def setsMsDirty(op: UInt): Bool =
    isConfigWrite(op) || isMatrixLoad(op) || isComputeOrSyncModify(op)
}

/** Matrix CSR addresses (Ztt v0.6). */
object AmuCSRs {
  val Mcsr    = 0x802
  val Mxrm    = 0x806
  val Msat    = 0x807
  val Mfflags = 0x808
  val Mfrm    = 0x809
  val Msaten  = 0x80a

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
}

/** Unpacked instruction fields from inst[31:7]. */
class AmuRawInstFields extends Bundle {
  val funct7 = UInt(7.W)
  val ms2    = UInt(5.W)
  val ms1    = UInt(5.W)
  val funct3 = UInt(3.W)
  val md     = UInt(5.W)

  def tileImm10: UInt    = Cat(ms2, ms1)
  def mcfgWriteIdx: UInt = md(2, 0)
  def mcfgReadIdx: UInt  = ms1(2, 0)
  def syncIdx: UInt      = ms2
}

object AmuInstructions {
  val MSETCFG       = BitPat("b0100001_00000_?????_000_00???_0101011")
  val MGETCFG       = BitPat("b0101000_00000_00???_000_?????_0101011")
  val MINIT         = BitPat("b0000000_00000_00000_000_00000_0101011")
  val MSETTILEM     = BitPat("b0010001_00000_?????_000_00000_0101011")
  val MSETTILEN     = BitPat("b0011001_00000_?????_000_00000_0101011")
  val MSETTILEK     = BitPat("b0001001_00000_?????_000_00000_0101011")

  val MSETTILEMI    = BitPat("b0010000_??????????_000_00000_0101011")
  val MSETTILENI    = BitPat("b0011000_??????????_000_00000_0101011")
  val MSETTILEKI    = BitPat("b0001000_??????????_000_00000_0101011")

  val MSYNCREGRESET = BitPat("b1000000_?????_00000_100_00000_0101011")
  val MRELEASE      = BitPat("b1001000_?????_00000_100_00000_0101011")
  val MACQUIRE      = BitPat("b1010000_?????_?????_100_00000_0101011")
  val MFENCE        = BitPat("b1011000_00000_00000_100_00000_0101011")

  val MLA           = BitPat("b0000000_?????_?????_001_000??_0101011")
  val MLB           = BitPat("b0001000_?????_?????_001_000??_0101011")
  val MLC           = BitPat("b0010000_?????_?????_001_001??_0101011")
  val MLAT          = BitPat("b0100000_?????_?????_001_000??_0101011")
  val MLBT          = BitPat("b0101000_?????_?????_001_000??_0101011")
  val MLCT          = BitPat("b0110000_?????_?????_001_001??_0101011")

  val MSA           = BitPat("b0000001_?????_?????_001_000??_0101011")
  val MSB           = BitPat("b0001001_?????_?????_001_000??_0101011")
  val MSC           = BitPat("b0010001_?????_?????_001_001??_0101011")
  val MSAT          = BitPat("b0100001_?????_?????_001_000??_0101011")
  val MSBT          = BitPat("b0101001_?????_?????_001_000??_0101011")
  val MSCT          = BitPat("b0110001_?????_?????_001_001??_0101011")

  val MLA_WHOLE     = BitPat("b1000000_00000_?????_001_000??_0101011")
  val MLB_WHOLE     = BitPat("b1001000_00000_?????_001_000??_0101011")
  val MLC_WHOLE     = BitPat("b1010000_00000_?????_001_001??_0101011")
  val MSC_WHOLE     = BitPat("b1010001_00000_?????_001_001??_0101011")
  val MSA_WHOLE     = BitPat("b1000001_00000_?????_001_000??_0101011")
  val MSB_WHOLE     = BitPat("b1001001_00000_?????_001_000??_0101011")

  val MMACC         = BitPat("b0000000_000??_000??_010_001??_0101011")
  val MZERO         = BitPat("b0000000_00000_00000_011_00???_0101011")

  private val entries: Seq[(BitPat, Int, Boolean, Boolean, Boolean)] = Seq(
    (MSETCFG,       AmuOp.msetcfg,       true,  false, false),
    (MGETCFG,       AmuOp.mgetcfg,       false, false, true),
    (MINIT,         AmuOp.minit,         false, false, false),
    (MSETTILEM,     AmuOp.msettilem,     true,  false, false),
    (MSETTILEN,     AmuOp.msettilen,     true,  false, false),
    (MSETTILEK,     AmuOp.msettilek,     true,  false, false),
    (MSETTILEMI,    AmuOp.msettilemi,    false, false, false),
    (MSETTILENI,    AmuOp.msettileni,    false, false, false),
    (MSETTILEKI,    AmuOp.msettileki,    false, false, false),
    (MLA,           AmuOp.mla,           true,  true,  false),
    (MLB,           AmuOp.mlb,           true,  true,  false),
    (MLC,           AmuOp.mlc,           true,  true,  false),
    (MLAT,          AmuOp.mlat,          true,  true,  false),
    (MLBT,          AmuOp.mlbt,          true,  true,  false),
    (MLCT,          AmuOp.mlct,          true,  true,  false),
    (MSA,           AmuOp.msa,           true,  true,  false),
    (MSB,           AmuOp.msb,           true,  true,  false),
    (MSC,           AmuOp.msc,           true,  true,  false),
    (MSAT,          AmuOp.msat,          true,  true,  false),
    (MSBT,          AmuOp.msbt,          true,  true,  false),
    (MSCT,          AmuOp.msct,          true,  true,  false),
    (MLA_WHOLE,     AmuOp.mlaWhole,      true,  false, false),
    (MLB_WHOLE,     AmuOp.mlbWhole,      true,  false, false),
    (MLC_WHOLE,     AmuOp.mlcWhole,      true,  false, false),
    (MSC_WHOLE,     AmuOp.mscWhole,      true,  false, false),
    (MSA_WHOLE,     AmuOp.msaWhole,      true,  false, false),
    (MSB_WHOLE,     AmuOp.msbWhole,      true,  false, false),
    (MMACC,         AmuOp.mmacc,         false, false, false),
    (MZERO,         AmuOp.mzero,         false, false, false),
    (MSYNCREGRESET, AmuOp.msyncregreset, false, false, false),
    (MRELEASE,      AmuOp.mrelease,      false, false, false),
    (MACQUIRE,      AmuOp.macquire,      true,  false, false),
    (MFENCE,        AmuOp.mfence,        false, false, false),
  )

  def buildDecodeTable: Seq[RocketExtDecodeRow] =
    entries.map { case (pat, _, src1, src2, rfWen) =>
      RocketExtDecodeRow(pat = pat, src1Ren = src1, src2Ren = src2, rfWen = rfWen)
    }

  def decodeOp(inst: UInt): UInt =
    PriorityMux(
      entries.map { case (pat, op, _, _, _) => (inst === pat) -> op.U(AmuOp.width.W) } :+
        (true.B -> AmuOp.invalid.U(AmuOp.width.W))
    )
}

/** Committed physical-address micro-command from RocketDecoupledUnit to CUTE. */
class AmuCtrlIO extends Bundle {
  val op       = UInt(AmuOp.width.W)
  val basePA   = UInt(48.W)
  val stride   = UInt(64.W)
  val md       = UInt(5.W)
  val ms1      = UInt(5.W)
  val ms2      = UInt(5.W)
  val mtileM   = UInt(16.W)
  val mtileN   = UInt(16.W)
  val mtileK   = UInt(16.W)
  val mcfg     = UInt(64.W)
  val mcfgS1   = UInt(8.W)
  val mcfgS2   = UInt(8.W)
  val mcsr     = UInt(12.W)
  val syncIdx  = UInt(5.W)
  val debug_pc = UInt(64.W)
}

/** CUTE engine completion callback (mrelease pulse & busy indicator). */
class CuteFeedbackIO extends Bundle {
  val releaseValid = Output(Bool())
  val releaseIdx   = Output(UInt(5.W))
  val memBusy      = Output(Bool())
}

/** Narrow decoupled link crossing the RocketTile -> L2/CUTE boundary via Diplomacy BundleBridge. */
class CuteLinkIO extends Bundle {
  val cmd      = DecoupledIO(new AmuCtrlIO)
  val feedback = Flipped(new CuteFeedbackIO)
}
