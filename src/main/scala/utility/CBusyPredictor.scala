// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// XiangShan is licensed under Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at http://license.coscl.org.cn/MulanPSL2

package utility

import chisel3._
import chisel3.util._

class CBusySample(endpoints: Int) extends Bundle {
  val endpoint = UInt(math.max(1, log2Ceil(endpoints)).W)
  val busy = UInt(3.W)
}

class CBusyConfig extends Bundle {
  val windowSamples = UInt(13.W)
  val windowsPerStep = UInt(5.W)
  // Exact bins 1, 2, 3; thresholds are counts, not CBusy encodings.
  val countThreshold = Vec(3, UInt(13.W))
  val mtEnable = Bool()
  val idleTimeoutCycles = UInt(32.W)
}

class CBusyProgress extends Bundle {
  val level = UInt(2.W)
  val samples = UInt(12.W)
  val counts = Vec(3, UInt(13.W))
  val windows = UInt(4.W)
  // Rank 0/1/2/3 represents watermark 000/001/011/111.
  val peak = UInt(2.W)
}

class CBusyPredictorIO(endpoints: Int) extends Bundle {
  val config = Input(new CBusyConfig)
  // RSP first, DAT second. Both events may belong to the same endpoint.
  val samples = Flipped(Vec(2, Valid(new CBusySample(endpoints))))
  val state = Output(Vec(endpoints, UInt(2.W)))
  val windowDone = Output(Vec(2, Bool()))
  val stepDone = Output(Vec(2, Bool()))
  val unexpectedBusy = Output(Vec(2, Bool()))
  val idleCool = Output(Vec(endpoints, Bool()))
  val working = Output(Bool())
}

class CBusyPredictor(endpoints: Int) extends Module {
  require(endpoints > 0)
  val io = IO(new CBusyPredictorIO(endpoints))

  val progress = RegInit(VecInit(Seq.fill(endpoints)(0.U.asTypeOf(new CBusyProgress))))
  val idle = RegInit(VecInit(Seq.fill(endpoints)(0.U(32.W))))
  io.working := io.config.idleTimeoutCycles =/= 0.U && progress.map(_.asUInt.orR).reduce(_ || _)
  io.windowDone.foreach(_ := false.B)
  io.stepDone.foreach(_ := false.B)
  io.unexpectedBusy.zip(io.samples).foreach { case (unexpected, sample) =>
    unexpected := sample.valid && sample.bits.busy(2)
  }

  assert(io.config.windowSamples >= 1.U && io.config.windowSamples <= 4096.U)
  assert(io.config.windowsPerStep >= 1.U && io.config.windowsPerStep <= 16.U)
  io.config.countThreshold.foreach(t => assert(t <= 4096.U))
  io.samples.foreach(s => when(s.valid) { assert(s.bits.endpoint < endpoints.U) })

  def advance(old: CBusyProgress, sample: ValidIO[CBusySample], endpoint: Int, lane: Int)
    : CBusyProgress = {
    val next = WireDefault(old)
    when(sample.valid && sample.bits.endpoint === endpoint.U) {
      // Unsupported high-bit encodings must not wrap to a low congestion bin.
      val busy = Mux(sample.bits.busy(2), 3.U, sample.bits.busy(1, 0))
      val counts = Wire(Vec(3, UInt(13.W)))
      for (i <- 0 until 3) {
        counts(i) := old.counts(i) + (busy === (i + 1).U).asUInt
      }
      next.counts := counts
      next.samples := old.samples + 1.U
      when((old.samples +& 1.U) >= io.config.windowSamples) {
        io.windowDone(lane) := true.B
        next.samples := 0.U
        next.counts.foreach(_ := 0.U)
        val watermark = Mux(counts(2) > io.config.countThreshold(2), 3.U,
          Mux(counts(1) > io.config.countThreshold(1), 2.U,
            Mux(counts(0) > io.config.countThreshold(0), 1.U, 0.U)))
        val peak = Mux(watermark > old.peak, watermark, old.peak)
        next.peak := peak
        next.windows := old.windows + 1.U
        when((old.windows +& 1.U) >= io.config.windowsPerStep) {
          io.stepDone(lane) := true.B
          next.windows := 0.U
          next.peak := 0.U
          when(peak === 3.U) {
            when(old.level < 3.U && (old.level =/= 2.U || io.config.mtEnable)) {
              next.level := old.level + 1.U
            }
          }.elsewhen(peak < 2.U && old.level =/= 0.U) {
            next.level := old.level - 1.U
          }
        }
      }
    }
    next
  }

  for (e <- 0 until endpoints) {
    val afterRsp = advance(progress(e), io.samples(0), e, 0)
    val afterDat = advance(afterRsp, io.samples(1), e, 1)
    val hasSample = io.samples.map(s => s.valid && s.bits.endpoint === e.U).reduce(_ || _)
    val expired = !hasSample && io.config.idleTimeoutCycles =/= 0.U &&
      idle(e) >= io.config.idleTimeoutCycles - 1.U
    val cool = expired && progress(e).asUInt.orR
    progress(e) := afterDat
    io.idleCool(e) := cool
    when(hasSample || io.config.idleTimeoutCycles === 0.U || expired) {
      idle(e) := 0.U
    }.otherwise {
      idle(e) := idle(e) + 1.U
    }
    when(cool) {
      // One explicit cooling step per idle timeout; discard incomplete windows.
      progress(e) := 0.U.asTypeOf(new CBusyProgress)
      progress(e).level := Mux(progress(e).level === 0.U, 0.U, progress(e).level - 1.U)
    }
    io.state(e) := progress(e).level
  }
}

object CBusyPolicy {
  def select(mode: UInt, raw: UInt, predicted: UInt): UInt = {
    Mux(mode === 0.U, 0.U(2.W), Mux(mode === 1.U, Mux(raw(2), 3.U, raw(1, 0)), predicted))
  }

  def max(levels: Seq[UInt]): UInt =
    levels.reduceOption((a, b) => Mux(a > b, a, b)).getOrElse(0.U(2.W))

  def allowStash(pressureEnable: Bool, hardEnable: Bool, level: UInt, hard: Bool): Bool =
    (!pressureEnable || level < 2.U) && (!hardEnable || !hard)
}

object CBusyRuntimeConfig {
  private def value(name: String, default: BigInt, minimum: BigInt, maximum: BigInt): UInt = {
    val raw = Constantin.createRecord(name, default)
    assert(raw >= minimum.U && raw <= maximum.U, s"Invalid Constantin value for $name")
    raw(math.max(1, maximum.bitLength) - 1, 0)
  }

  def connect(config: CBusyConfig, prefix: String, suffix: String): Unit = {
    config.windowSamples := value(s"${prefix}WindowSamples$suffix", 256, 1, 4096)
    config.windowsPerStep := value(s"${prefix}WindowsPerStep$suffix", 2, 1, 16)
    for (i <- 0 until 3) {
      config.countThreshold(i) := value(s"${prefix}CountThreshold${i + 1}$suffix", 15, 0, 4096)
    }
    config.mtEnable := value(s"${prefix}MtEnable$suffix", 1, 0, 1).asBool
    config.idleTimeoutCycles := value(s"${prefix}IdleTimeoutCycles$suffix", 1024, 0, BigInt("ffffffff", 16))
  }

  def mode(name: String, default: Int = 2): UInt = value(name, default, 0, 2)
}
