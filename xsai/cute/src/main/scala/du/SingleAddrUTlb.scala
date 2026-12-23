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

class MatrixTranslationIO(paBits: Int) extends Bundle {
  val req = Valid(new Bundle {
    val vaddr = UInt(64.W)
    val store = Bool()
  })
  val resp = Input(new Bundle {
    val hit = Bool()
    val paddr = UInt(paBits.W)
    val fault = new Bundle {
      val af = Bool()
      val pf = Bool()
      val gpf = Bool()
    }
  })
}

/** One outstanding matrix base address. Native MMU adapters own page entries
  * and permission checks. Keep retrying a miss until completion or cancellation.
  */
class SingleAddrUTlb(paBits: Int, bare: Boolean) extends Module {
  val io = IO(new Bundle {
    val port = Flipped(new MatrixTranslationIO(paBits))
    val mmu = new MatrixTranslationIO(paBits)
    val sfence = Input(Bool())
    val abort = Input(Bool())
  })

  private val pending = RegInit(false.B)
  private val saved = Reg(chiselTypeOf(io.port.req.bits))
  private val request = Mux(pending, saved, io.port.req.bits)
  private val active = (pending || io.port.req.valid) && !io.abort
  io.mmu.req.valid := active && !io.sfence && !bare.B
  io.mmu.req.bits := request
  io.port.resp := io.mmu.resp
  io.port.resp.hit := io.mmu.req.valid && io.mmu.resp.hit
  if (bare) {
    io.port.resp.hit := active
    io.port.resp.paddr := request.vaddr
    io.port.resp.fault := 0.U.asTypeOf(io.port.resp.fault)
  }
  when(!pending && io.port.req.valid) { saved := io.port.req.bits }
  pending := active && !io.port.resp.hit
}
