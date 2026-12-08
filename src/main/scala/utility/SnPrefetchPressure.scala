// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// XiangShan is licensed under Mulan PSL v2.

package utility

import chisel3._
import chisel3.util._

/** Sample-window pressure. Missing observations never lower the water level. */
class SnPrefetchPressure(endpoints: Int) extends Module {
  require(endpoints > 0)
  val io = IO(new Bundle {
    val samples = Flipped(Vec(2, Valid(new CBusySample(endpoints))))
    val windowSamples = Input(UInt(16.W))
    val highPercent = Input(UInt(7.W))
    val lowPercent = Input(UInt(7.W))
    val idleCycles = Input(UInt(32.W))
    val blocked = Output(Vec(endpoints, Bool()))
    val level = Output(Vec(endpoints, UInt(2.W)))
    val windowDone = Output(Vec(2, Bool()))
  })
  private class Progress extends Bundle {
    val samples = UInt(16.W)
    val high = UInt(16.W)
    val level = UInt(2.W)
  }
  private val progress = RegInit(VecInit(Seq.fill(endpoints)(0.U.asTypeOf(new Progress))))
  private val idle = RegInit(VecInit(Seq.fill(endpoints)(0.U(32.W))))
  assert(io.windowSamples =/= 0.U)
  assert(io.lowPercent < io.highPercent && io.highPercent <= 100.U)
  io.samples.foreach(s => when(s.valid) { assert(s.bits.endpoint < endpoints.U) })
  io.windowDone.foreach(_ := false.B)

  private def advance(old: Progress, sample: ValidIO[CBusySample], endpoint: Int, lane: Int): Progress = {
    val next = WireDefault(old)
    when(sample.valid && sample.bits.endpoint === endpoint.U) {
      val high = sample.bits.busy(2) || sample.bits.busy(1, 0) >= 2.U
      val samples = old.samples +& 1.U
      val highCount = old.high +& high.asUInt
      next.samples := samples
      next.high := highCount
      when(samples >= io.windowSamples) {
        io.windowDone(lane) := true.B
        next.samples := 0.U
        next.high := 0.U
        when(highCount * 100.U >= samples * io.highPercent) {
          when(old.level =/= 3.U) { next.level := old.level + 1.U }
        }.elsewhen(highCount * 100.U <= samples * io.lowPercent) {
          when(old.level =/= 0.U) { next.level := old.level - 1.U }
        }
      }
    }
    next
  }

  for (endpoint <- 0 until endpoints) {
    val afterRsp = advance(progress(endpoint), io.samples(0), endpoint, 0)
    val afterDat = advance(afterRsp, io.samples(1), endpoint, 1)
    val observed = io.samples.map(s => s.valid && s.bits.endpoint === endpoint.U).reduce(_ || _)
    val expired = !observed && io.idleCycles =/= 0.U && idle(endpoint) >= io.idleCycles - 1.U
    progress(endpoint) := afterDat
    when(observed || io.idleCycles === 0.U || expired) {
      idle(endpoint) := 0.U
    }.otherwise {
      idle(endpoint) := idle(endpoint) + 1.U
    }
    when(expired) {
      // Discard stale partial evidence, never infer an idle SN from silence.
      progress(endpoint).samples := 0.U
      progress(endpoint).high := 0.U
    }
    io.level(endpoint) := progress(endpoint).level
    io.blocked(endpoint) := progress(endpoint).level >= 2.U
  }
}
