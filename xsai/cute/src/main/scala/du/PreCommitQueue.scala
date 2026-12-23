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

class PreCommitEnqReq(q: QueueParams) extends Bundle {
  val tag = UInt(q.tagBits.W)
  val ctrl = q.command
  val setMsDirty = Bool()
}

/** Reserve one output credit per speculative command. Retirement cannot stall.
  * A single-issue core may retire a command on its issue cycle.
  */
class PreCommitQueue(q: QueueParams) extends Module {
  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(new PreCommitEnqReq(q)))
    val retire = Input(new Retirement(q))
    val deq = Decoupled(q.command)
    val setMsDirty = Output(Bool())
    val empty = Output(Bool())
  })

  private val n = if (q.retireOnIssue) 1 else q.depth
  private val valid = RegInit(VecInit(Seq.fill(n)(false.B)))
  private val slots = Reg(Vec(n, new PreCommitEnqReq(q)))
  private val out = Reg(Vec(q.depth, q.command))
  private val head = RegInit(0.U(log2Ceil(q.depth).max(1).W))
  private val tail = RegInit(0.U(log2Ceil(q.depth).max(1).W))
  private val count = RegInit(0.U(log2Ceil(q.depth + 1).W))
  private val occupied = PopCount(valid) +& count
  private val free = PriorityEncoderOH(~valid.asUInt)
  io.enq.ready := !valid.asUInt.andR && occupied < q.depth.U
  io.empty := occupied === 0.U
  io.deq.valid := count =/= 0.U
  io.deq.bits := out(head)

  private val accepted = io.enq.fire && !io.retire.flushed(io.enq.bits.tag)
  private val bypass = q.retireOnIssue.B && accepted && io.retire.matches(io.enq.bits.tag).head
  private val matches = slots.map(s => io.retire.matches(s.tag))
  for (i <- 0 until n) {
    when(io.retire.flushed(slots(i).tag) || matches(i).asUInt.orR) {
      valid(i) := false.B
    }
    when(accepted && !bypass && free(i)) {
      valid(i) := true.B
      slots(i) := io.enq.bits
    }
  }

  // Compact matched lanes into consecutive FIFO locations in commit order.
  private val push = Wire(Vec(q.commitWidth, Bool()))
  private val dirty = Wire(Vec(q.commitWidth, Bool()))
  private def advance(ptr: UInt, amount: UInt): UInt =
    ((ptr +& amount) % q.depth.U)(head.getWidth - 1, 0)

  for (lane <- 0 until q.commitWidth) {
    val hits = VecInit(matches.zip(valid).map { case (m, v) => v && m(lane) })
    val entry = Mux(bypass, io.enq.bits, Mux1H(hits, slots))
    val offset = if (lane == 0) 0.U else PopCount(push.take(lane))
    push(lane) := hits.asUInt.orR || bypass
    dirty(lane) := push(lane) && entry.setMsDirty
    when(push(lane)) {
      val idx = advance(tail, offset)
      out(idx) := entry.ctrl
      out(idx).debug_pc.foreach(_ := io.retire.pc(lane))
    }
  }
  private val pushed = PopCount(push)
  io.setMsDirty := dirty.asUInt.orR
  head := advance(head, io.deq.fire)
  tail := advance(tail, pushed)
  count := count + pushed - io.deq.fire
  assert(occupied <= q.depth.U)
}
