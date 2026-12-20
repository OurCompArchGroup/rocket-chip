package freechips.rocketchip.devices.tilelink

import chisel3._
import difftest.UARTIO
import org.chipsalliance.cde.config.Parameters
import org.chipsalliance.diplomacy.lazymodule._
import freechips.rocketchip.diplomacy.AddressSet
import freechips.rocketchip.regmapper.{RegField, RegReadFn, RegWriteFn}
import freechips.rocketchip.resources.SimpleDevice
import freechips.rocketchip.tilelink.TLRegisterNode

/** Polled UARTLite for the simulation harness. The host accepts every TX byte. */
class TLUARTLite(base: BigInt, beatBytes: Int)(implicit p: Parameters) extends LazyModule {
  val node = TLRegisterNode(
    // Reserve one CBUS block as in the XSAI DTS. Only the first 16 bytes are mapped.
    address = Seq(AddressSet(base, 0x3f)),
    device = new SimpleDevice("serial", Seq("xilinx,uartlite")),
    beatBytes = beatBytes)

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    val uart = IO(new UARTIO)
    val ctrl = RegInit(0.U(8.W))
    val rx = RegInit(0.U(8.W))
    val full = RegInit(false.B)
    val pop = WireDefault(false.B)
    val poll = WireDefault(false.B)
    val clear = WireDefault(false.B)

    // DiffTest supplies the requested character on the following clock.
    // 0xff is the host's no-input sentinel. Poll only when the slot is empty.
    val pending = RegNext(uart.in.valid, false.B)
    uart.in.valid := !full && !pending && poll
    when (pending && uart.in.ch =/= "hff".U) {
      rx := uart.in.ch
      full := true.B
    }
    when (clear || (pop && full)) { full := false.B }

    node.regmap(
      0x0 -> Seq(RegField.r(8, RegReadFn((ready: Bool) => {
        pop := ready
        (true.B, Mux(full, rx, 0.U))
      }))),
      0x4 -> Seq(RegField.w(8, RegWriteFn((valid: Bool, data: UInt) => {
        uart.out.valid := valid
        uart.out.ch := data
        true.B
      }))),
      0x8 -> Seq(RegField.r(8, RegReadFn((ready: Bool) => {
        poll := ready
        (true.B, full.asUInt)
      }))),
      0xc -> Seq(RegField(8, ctrl, RegWriteFn((valid: Bool, data: UInt) => {
        when (valid) { ctrl := data }
        clear := valid && data(1)
        true.B
      })))
    )
  }
}
