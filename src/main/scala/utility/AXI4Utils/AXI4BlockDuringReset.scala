/** *************************************************************************************
  * Copyright (c) 2026 Beijing Institute of Open Source Chip
  *
  * Utility is licensed under Mulan PSL v2.
  * You can use this software according to the terms and conditions of the Mulan PSL v2.
  * You may obtain a copy of Mulan PSL v2 at:
  *          http://license.coscl.org.cn/MulanPSL2
  *
  * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
  * EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
  * MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
  *
  * See the Mulan PSL v2 for more details.
  * *************************************************************************************
  */

package utility

import chisel3._
import chisel3.util.{Counter, IrrevocableIO, RegEnable}
import freechips.rocketchip.amba.axi4.{AXI4AdapterNode, AXI4Node}
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import org.chipsalliance.cde.config.Parameters

/** Holds AXI4 `valid` and `ready` low on all channels and ports while the `outOfReset` flop is clear.
  * This registered gating matches `TLBlockDuringReset`.
  *
  * With `AsyncReset`, asserting reset clears the flop asynchronously and blocks all channels immediately.
  * With synchronous `Bool` reset, blocking begins after the rising clock edge that samples reset asserted.
  *
  * For `stretchResetCycles` of 0 or 1, all channels open after the first rising edge with reset low.
  * For N >= 2, they open after the Nth such edge. They stay open until the next reset.
  */
class AXI4BlockDuringReset(stretchResetCycles: Int = 0)(implicit p: Parameters) extends LazyModule {
  require(stretchResetCycles >= 0, s"stretchResetCycles must be non-negative, got $stretchResetCycles")

  val node = AXI4AdapterNode()
  override def shouldBeInlined = true

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {
    private val outOfReset = stretchResetCycles match {
      case 0 => RegNext(true.B, false.B)
      case i => RegEnable(true.B, false.B, Counter(true.B, i)._2)
    }

    // The generic Blockable instance for IrrevocableIO only gates valid.
    private def gate[T <: Data](dst: IrrevocableIO[T], src: IrrevocableIO[T]): Unit = {
      dst.valid := src.valid && outOfReset
      src.ready := dst.ready && outOfReset
      dst.bits := src.bits
    }

    node.in.zip(node.out).foreach {
      case ((in, _), (out, _)) =>
        gate(out.aw, in.aw)
        gate(out.w, in.w)
        gate(out.ar, in.ar)
        gate(in.b, out.b)
        gate(in.r, out.r)
    }
  }
}

object AXI4BlockDuringReset {
  def apply(stretchCycles: Int = 0)(implicit p: Parameters): AXI4Node = {
    val block_during_reset = LazyModule(new AXI4BlockDuringReset(stretchCycles))
    block_during_reset.node
  }
}
