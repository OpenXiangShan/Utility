// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// XiangShan is licensed under Mulan PSL v2.

package utility

import chisel3._
import chisel3.util._

/** Latest per-SN feedback and the independently selected HN predictor level. */
class DdrPrefetchPressure(endpoints: Int, snEndpoints: Seq[Int]) extends Module {
  require(endpoints > 0)
  require(snEndpoints.distinct.size == snEndpoints.size)
  require(snEndpoints.forall(e => e >= 0 && e < endpoints))
  val io = IO(new Bundle {
    val samples = Flipped(Vec(2, Valid(new CBusySample(endpoints))))
    val hnLevel = Input(UInt(2.W))
    val snBusy = Output(UInt(2.W))
    val snBlocked = Output(Bool())
    val hnBlocked = Output(Bool())
    val blocked = Output(Bool())
    val highSamples = Output(UInt(2.W))
    val lowSamples = Output(UInt(2.W))
  })
  private def normalized(busy: UInt): UInt = Mux(busy(2), 3.U, busy(1, 0))
  private val latest = snEndpoints.map { endpoint =>
    val busy = RegInit(0.U(2.W))
    // RSP is applied first, then DAT; missing observations never imply an idle SN.
    for (sample <- io.samples) {
      when(sample.valid && sample.bits.endpoint === endpoint.U) {
        busy := normalized(sample.bits.busy)
      }
    }
    busy
  }
  private val snSamples = io.samples.map { sample =>
    sample.valid && snEndpoints.map(e => sample.bits.endpoint === e.U).reduceOption(_ || _).getOrElse(false.B)
  }
  io.samples.foreach(sample => when(sample.valid) { assert(sample.bits.endpoint < endpoints.U) })
  io.snBusy := CBusyPolicy.max(latest)
  io.snBlocked := io.snBusy >= 2.U
  io.hnBlocked := io.hnLevel === 3.U
  io.blocked := io.snBlocked || io.hnBlocked
  io.highSamples := PopCount(io.samples.zip(snSamples).map { case (sample, valid) =>
    valid && normalized(sample.bits.busy) >= 2.U
  })
  io.lowSamples := PopCount(io.samples.zip(snSamples).map { case (sample, valid) =>
    valid && normalized(sample.bits.busy) < 2.U
  })
}
