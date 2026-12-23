package freechips.rocketchip.system

import chisel3._
import chisel3.util._
import freechips.rocketchip.tile.RocketExtDecodeRow
import xsai.isa.AmuEncodings
import xsai.du.{CuteFeedbackIO, MatrixCommand}

object AmuInstructions extends AmuEncodings {
  def buildDecodeTable: Seq[RocketExtDecodeRow] =
    entries.map(row => RocketExtDecodeRow(row.pat, row.src1, row.src2, row.rfWen))
}

class AmuCtrlIO extends MatrixCommand(48, true)

class CuteLinkIO extends Bundle {
  val cmd = Decoupled(new AmuCtrlIO)
  val feedback = Flipped(new CuteFeedbackIO)
}
