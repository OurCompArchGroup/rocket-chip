package freechips.rocketchip.system

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket.constants.MemoryOpConstants
import freechips.rocketchip.rocket.{SFenceReq, TLB, TLBConfig, TLBPTWIO}
import freechips.rocketchip.tilelink.TLEdgeOut

import xsai.du.MatrixTranslationIO

/** Translate the base of a matrix access using Rocket's PTW and permission checks. */
class RocketMmuAdapter(entries: Int)(implicit edge: TLEdgeOut, p: Parameters)
    extends Module with MemoryOpConstants {
  require(entries >= 4 && isPow2(entries))
  val io = IO(new Bundle {
    val port = Flipped(new MatrixTranslationIO(48))
    val sfence = Flipped(Valid(new SFenceReq))
    val ptw = new TLBPTWIO
    val abort = Input(Bool())
  })
  private val tlb = Module(new TLB(false, 3, TLBConfig(nSets = 1, nWays = entries, nSectors = 2)))
  tlb.io.ptw <> io.ptw
  tlb.io.sfence := io.sfence
  tlb.io.kill := io.abort

  private val req = io.port.req
  private val va = req.bits.vaddr
  private val addr = tlb.io.req.bits.vaddr
  private val top = addr.getWidth - 1
  // Preserve a noncanonical upper address as a sign mismatch for Rocket's TLB.
  private val high = va(63, top)
  private val encoded = Cat(Mux(high.andR || !high.orR, va(top), !va(top - 1)), va(top - 1, 0))
  // Rocket uses the request VPN for address-selective invalidation.
  addr := Mux(io.sfence.valid, io.sfence.bits.addr, encoded)
  tlb.io.req.valid := req.valid && !io.sfence.valid && !io.abort
  tlb.io.req.bits.cmd := Mux(req.bits.store, M_XWR, M_XRD)
  tlb.io.req.bits.size := 0.U
  tlb.io.req.bits.passthrough := false.B
  tlb.io.req.bits.prv := io.ptw.status.dprv
  tlb.io.req.bits.v := io.ptw.status.dv

  private val result = tlb.io.resp
  private val resp = io.port.resp
  resp.hit := tlb.io.req.fire && !result.miss
  resp.paddr := result.paddr
  resp.fault.af := result.ae.ld || result.ae.st
  resp.fault.pf := result.pf.ld || result.pf.st
  resp.fault.gpf := result.gf.ld || result.gf.st
}
