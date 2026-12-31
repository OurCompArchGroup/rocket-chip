/***************************************************************************************
  * Copyright (c) 2020-2022 Institute of Computing Technology, Chinese Academy of Sciences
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

package freechips.rocketchip.system

// Adapted from XSAI d86ce148f device/AXI4Memory.scala for Rocket's external AXI port.

import chisel3._
import chisel3.experimental.{ExtModule, prefix}
import chisel3.util._
import difftest.common.DifftestMem
import freechips.rocketchip.amba.axi4.{AXI4Bundle, AXI4BundleParameters, AXI4Parameters}

class MemoryRequestHelper(requestType: Int)
  extends ExtModule(Map("REQUEST_TYPE" -> requestType))
  with HasExtModuleInline
{
  val clock     = IO(Input(Clock()))
  val reset     = IO(Input(Reset()))
  val io = IO(new Bundle {
    val req = Flipped(ValidIO(new Bundle {
      val addr = UInt(64.W)
      val id   = UInt(32.W)
    }))
    val response = Output(Bool())
  })
  val cppExtModule =
    """
      |void MemoryRequestHelper (
      |  int       REQUEST_TYPE,
      |  uint8_t   reset,
      |  uint8_t   io_req_valid,
      |  uint64_t  io_req_bits_addr,
      |  uint32_t  io_req_bits_id,
      |  uint8_t&  io_response
      |) {
      |  if (reset) io_response = 0;
      |  else if (io_req_valid) io_response = memory_request(io_req_bits_addr, io_req_bits_id, REQUEST_TYPE);
      |  else io_response = 0;
      |}
      |""".stripMargin
  difftest.DifftestModule.createCppExtModule("MemoryRequestHelper", cppExtModule, Some("\"ram.h\""))

  val verilogLines = Seq(
    "import \"DPI-C\" function bit memory_request (",
    "  input longint address,",
    "  input int id,",
    "  input bit isWrite",
    ");",
    "",
    "module MemoryRequestHelper #(",
    "  parameter REQUEST_TYPE",
    ")(",
    "  input             clock,",
    "  input             reset,",
    "  input             io_req_valid,",
    "  input      [63:0] io_req_bits_addr,",
    "  input      [31:0] io_req_bits_id,",
    "  output reg        io_response",
    ");",
    "",
    "always @(negedge clock or posedge reset) begin",
    "  if (reset) begin",
    "    io_response <= 1'b0;",
    "  end else if (io_req_valid) begin",
    "    io_response <= memory_request(io_req_bits_addr, io_req_bits_id, REQUEST_TYPE);",
    "  end else begin",
    "    io_response <= 1'b0;",
    "  end",
    "end",
    "endmodule"
  )
  setInline(s"$desiredName.v", verilogLines.mkString("\n"))
}

class MemoryResponseHelper(requestType: Int)
  extends ExtModule(Map("REQUEST_TYPE" -> requestType))
  with HasExtModuleInline
{
  val clock    = IO(Input(Clock()))
  val reset    = IO(Input(Reset()))
  val enable   = IO(Input(Bool()))
  val response = IO(Output(UInt(64.W)))

  val cppExtModule =
    """
      |void MemoryResponseHelper (
      |  int       REQUEST_TYPE,
      |  uint8_t   reset,
      |  uint8_t   enable,
      |  uint64_t& response
      |) {
      |  if (reset) response = 0;
      |  else if (!reset && enable) response = memory_response(REQUEST_TYPE);
      |  else response = 0;
      |}
      |""".stripMargin
  difftest.DifftestModule.createCppExtModule("MemoryResponseHelper", cppExtModule, Some("\"ram.h\""))

  val verilogLines = Seq(
    "import \"DPI-C\" function longint memory_response (",
    "  input bit isWrite",
    ");",
    "",
    "module MemoryResponseHelper #(",
    "  parameter REQUEST_TYPE",
    ")(",
    "  input             clock,",
    "  input             reset,",
    "  input             enable,",
    "  output reg [63:0] response",
    ");",
    "",
    "always @(negedge clock or posedge reset) begin",
    "  if (reset) begin",
    "    response <= 64'b0;",
    "  end else if (enable) begin",
    "    response <= memory_response(REQUEST_TYPE);",
    "  end else begin",
    "    response <= 64'b0;",
    "  end",
    "end",
    "endmodule"
  )
  setInline(s"$desiredName.v", verilogLines.mkString("\n"))
}

trait MemoryHelper { this: Module =>
  private def requestType(isWrite: Boolean): Int = if (isWrite) 1 else 0
  private def request(valid: Bool, addr: UInt, id: UInt, isWrite: Boolean): Bool = {
    val helper = Module(new MemoryRequestHelper(requestType(isWrite)))
    helper.clock := clock
    helper.reset := reset
    helper.io.req.valid := valid
    helper.io.req.bits.addr := addr
    helper.io.req.bits.id := id
    val responseReg = RegNext(helper.io.response, false.B)
    responseReg
  }
  protected def readRequest(valid: Bool, addr: UInt, id: UInt): Bool =
    request(valid, addr, id, false)
  protected def writeRequest(valid: Bool, addr: UInt, id: UInt): Bool =
    request(valid, addr, id, true)
  private def response(enable: Bool, isWrite: Boolean): (Bool, UInt) = {
    val helper = Module(new MemoryResponseHelper(requestType(isWrite)))
    helper.clock := clock
    helper.reset := reset
    helper.enable := enable
    val response32 = RegNext(helper.response(32), false.B)
    val response31_0 = RegNext(helper.response(31, 0), 0.U(32.W))
    (response32, response31_0)
  }
  protected def readResponse(enable: Bool): (Bool, UInt) =
    response(enable, false)
  protected def writeResponse(enable: Bool): (Bool, UInt) =
    response(enable, true)
}

class SimDRAM(params: AXI4BundleParameters, base: BigInt, memByte: BigInt, burstLen: Int) extends Module with MemoryHelper {
  val in = IO(Flipped(new AXI4Bundle(params)))
  val beatBytes = params.dataBits / 8
  require(burstLen > 0)
  in.r.bits := DontCare
  in.b.bits := DontCare
  val ramBaseAddr = base
  val (ramIndexBits, ramOffsetBits) = (log2Ceil(beatBytes), log2Ceil(memByte))
  def ramIndex(addr: UInt) = ((addr - ramBaseAddr.U)(ramOffsetBits - 1, 0) >> ramIndexBits).asUInt
  val ramHelper = DifftestMem(memByte, beatBytes, 8, singlePort = false)

  private val ids = 1 << params.idBits
  // Four tags per AXI ID accommodate NoLLCCHI2AXI's four-to-one slot mapping.
  // Retire bursts in issue order within each ID and stall when its queue fills.
  private val depth = 4
  private val tagBits = log2Ceil(ids * depth)
  class OrderedPort(write: Boolean) {
    val head = RegInit(VecInit.fill(ids)(0.U(log2Ceil(depth).W)))
    val tail = RegInit(VecInit.fill(ids)(0.U(log2Ceil(depth).W)))
    val busy = RegInit(VecInit.fill(ids * depth)(false.B))
    val done = RegInit(VecInit.fill(ids * depth)(false.B))
    val ax = if (write) in.aw else in.ar
    private val channel = if (write) "AW" else "AR"
    val id = ax.bits.id
    val tag = Cat(id, tail(id))
    val available = !busy(tag)
    when (ax.fire) {
      assert(ax.bits.burst === AXI4Parameters.BURST_INCR,
        s"SimDRAM $channel requires INCR, id=%d addr=0x%x burst=%d", id, ax.bits.addr, ax.bits.burst)
      assert(ax.bits.len < burstLen.U,
        s"SimDRAM $channel exceeds $burstLen beats, id=%d addr=0x%x len=%d", id, ax.bits.addr, ax.bits.len)
      busy(tag) := true.B
      tail(id) := tail(id) + 1.U
    }

    val (valid, raw) = if (write) writeResponse(true.B) else readResponse(true.B)
    val returned = raw(tagBits - 1, 0)
    when (valid) {
      assert(busy(returned) && !done(returned),
        s"SimDRAM invalid completion for $channel tag=%d busy=%d done=%d", returned, busy(returned), done(returned))
      done(returned) := true.B
    }
    val ready = VecInit((0 until ids).map { i =>
      val first = Cat(i.U(params.idBits.W), head(i))
      done(first) || (valid && returned === first)
    })
    // Lock selection across backpressure and all beats of a burst.
    val locked = RegInit(false.B)
    val saved = Reg(UInt(params.idBits.W))
    val outValid = ready.asUInt.orR
    val outId = Mux(locked, saved, PriorityEncoder(ready))
    val outTag = Cat(outId, head(outId))
    val retire = Wire(Bool())
    when (outValid) {
      locked := !retire
      saved := outId
      when (retire) {
        busy(outTag) := false.B
        done(outTag) := false.B
        head(outId) := head(outId) + 1.U
      }
    }
  }

  val reads = new OrderedPort(false)
  val writes = new OrderedPort(true)
  val addressMem = Mem(ids * depth, UInt((in.ar.bits.addr.getWidth - ramIndexBits).W))
  val arlenMem = Mem(ids * depth, UInt(in.ar.bits.len.getWidth.W))
  val pendingRead = RegInit(false.B)
  val addr = RegEnable(in.ar.bits.addr, in.ar.fire)
  val tag = RegEnable(reads.tag, in.ar.fire)
  val accepted = Wire(Bool())
  val retry = pendingRead && !accepted
  in.ar.ready := !retry && reads.available
  accepted := readRequest(retry || in.ar.fire, Mux(retry, addr, in.ar.bits.addr), Mux(retry, tag, reads.tag))
  pendingRead := retry || in.ar.fire
  when (in.ar.fire) {
    addressMem.write(reads.tag, ramIndex(in.ar.bits.addr))
    arlenMem.write(reads.tag, in.ar.bits.len)
  }

  // Keep AW until the final W beat has been accepted by the timing model.
  // Backpressure early W beats so they never write to a stale address.
  val aw = RegEnable(in.aw.bits, in.aw.fire)
  val writeTag = RegEnable(writes.tag, in.aw.fire)
  val active = RegInit(false.B)
  val pending = RegInit(false.B)
  val pending_write_req_ready = Wire(Bool())
  pending_write_req_ready := writeRequest(pending && !pending_write_req_ready, aw.addr, writeTag)
  in.aw.ready := writes.available && !active && (!pending || pending_write_req_ready)
  in.w.ready := active || in.aw.fire
  val write_req_last = in.w.fire && in.w.bits.last
  when (in.aw.fire) {
    active := true.B
  }
  when (pending_write_req_ready) { pending := false.B }
  when (write_req_last) {
    active := false.B
    pending := true.B
  }

  // ram is written when write data fire
  val wdata_cnt = Counter(burstLen)
  val writeReq = Mux(in.aw.fire, in.aw.bits, aw)
  val write_req_index = ramIndex(writeReq.addr) + wdata_cnt.value
  when (in.w.fire) {
    assert(in.w.bits.last === (wdata_cnt.value === writeReq.len),
      "SimDRAM WLAST mismatch, id=%d addr=0x%x beat=%d len=%d last=%d",
      writeReq.id, writeReq.addr, wdata_cnt.value, writeReq.len, in.w.bits.last)
    ramHelper.write(
      addr = write_req_index,
      data = in.w.bits.data.asTypeOf(Vec(beatBytes, UInt(8.W))),
      mask = in.w.bits.strb.asBools
    )
  }
  when (write_req_last) {
    wdata_cnt.reset()
  }.elsewhen (in.w.fire) {
    wdata_cnt.inc()
  }

  val r_resp = Wire(Decoupled(chiselTypeOf(in.r.bits)))
  val rdata_cnt = Counter(burstLen)
  val read_resp_addr = addressMem(reads.outTag) + rdata_cnt.value
  r_resp.valid := reads.outValid
  r_resp.bits := DontCare
  r_resp.bits.id := reads.outId
  r_resp.bits.resp := AXI4Parameters.RESP_OKAY
  r_resp.bits.last := rdata_cnt.value === arlenMem(reads.outTag)
  reads.retire := r_resp.fire && r_resp.bits.last
  when (reads.retire) {
    rdata_cnt.reset()
  }.elsewhen (r_resp.fire) {
    rdata_cnt.inc()
  }

  // `r_pipe`: the extra pipeline registers for the read response `in.r`
  prefix("r_pipe") {
    val valid = RegInit(false.B)
    when (in.r.fire) { valid := false.B }
    when (r_resp.fire) { valid := true.B }
    in.r.valid := valid
    in.r.bits := RegEnable(r_resp.bits, r_resp.fire)
    r_resp.ready := !valid || in.r.ready

    // the data should be auto-hold
    in.r.bits.data := ramHelper.readAndHold(read_resp_addr, r_resp.fire).asUInt
  }

  in.b.valid := writes.outValid
  in.b.bits.id := writes.outId
  in.b.bits.resp := AXI4Parameters.RESP_OKAY
  writes.retire := in.b.fire
}

// Match XSAI device/AXI4SlaveModule.scala and AXI4RAM.scala at the external AXI port.
// A single burst owns the RAM through its last read beat or write response.
class SimAXI4RAM(params: AXI4BundleParameters, base: BigInt, size: BigInt) extends Module {
  val in = IO(Flipped(new AXI4Bundle(params)))
  val beatBytes = params.dataBits / 8
  require(size > beatBytes && base % beatBytes == 0)
  val ram = DifftestMem(size, beatBytes)

  val idle :: read :: write :: response :: Nil = Enum(4)
  val state = RegInit(idle)
  in.ar.ready := state === idle
  in.aw.ready := state === idle && !in.ar.valid
  in.w.ready := state === write
  in.r.valid := state === read
  in.b.valid := state === response

  val accept = in.ar.fire || in.aw.fire
  val addr = Mux(in.ar.valid, in.ar.bits.addr, in.aw.bits.addr)
  val start = (addr - base.U)(log2Ceil(size) - 1, log2Ceil(beatBytes))
  val index = Reg(chiselTypeOf(start))
  val remaining = Reg(UInt(in.ar.bits.len.getWidth.W))
  val last = remaining === 0.U

  when (accept) {
    state := Mux(in.ar.fire, read, write)
    index := start
    remaining := Mux(in.ar.fire, in.ar.bits.len, in.aw.bits.len)
    val burst = Mux(in.ar.fire, in.ar.bits.burst, in.aw.bits.burst)
    assert(burst === AXI4Parameters.BURST_INCR,
      "SimAXI4RAM requires INCR, write=%d id=%d addr=0x%x burst=%d",
      in.aw.fire, Mux(in.ar.fire, in.ar.bits.id, in.aw.bits.id), addr, burst)
  }.elsewhen (in.r.fire || in.w.fire) {
    index := index + 1.U
    remaining := remaining - 1.U
    when (in.w.fire) {
      assert(in.w.bits.last === last,
        "SimAXI4RAM WLAST mismatch, id=%d remainingAfterBeat=%d last=%d", in.b.bits.id, remaining, in.w.bits.last)
    }
    when (last) { state := Mux(in.r.fire, idle, response) }
  }.elsewhen (in.b.fire) {
    state := idle
  }

  in.r.bits := DontCare
  in.r.bits.id := RegEnable(in.ar.bits.id, in.ar.fire)
  in.r.bits.resp := AXI4Parameters.RESP_OKAY
  in.r.bits.last := last
  val nextRead = Mux(in.ar.fire, start, index + 1.U)
  in.r.bits.data := ram.readAndHold(nextRead, in.ar.fire || (in.r.fire && !last)).asUInt

  when (in.w.fire) {
    ram.write(index, in.w.bits.data.asTypeOf(Vec(beatBytes, UInt(8.W))), in.w.bits.strb.asBools)
  }
  in.b.bits := DontCare
  in.b.bits.id := RegEnable(in.aw.bits.id, in.aw.fire)
  in.b.bits.resp := AXI4Parameters.RESP_OKAY
}
