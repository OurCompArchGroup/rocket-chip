package xscache

import chisel3._

// XSAI-private encodings used inside CoupledL2. Rocket only sends standard
// 3-bit TL opcodes and never initiates cache-block operations.
package object coupledL2 {
  def CBOClean = 12.U
  def CBOFlush = 13.U
  def CBOInval = 14.U
  def CBOAck = 8.U
}
