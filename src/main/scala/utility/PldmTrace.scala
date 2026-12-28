/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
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
***************************************************************************************/

package utility

import chisel3._
import chisel3.util._

/** Single-clock snapshot readback interface (reads accepted while frozen, 1 cycle after `capture` drops).
  *
  * - `read -> valid/data` has 1-cycle latency (requires `index < count`).
  * - `parts == 0`: compact 64-bit entries; `parts > 0`: `parts` 128-bit slices per entry.
  * - `pack > 1`: requires `part == 0`, returns a `pack`-aligned row (low `index` bits ignored).
  * - `clear` does not erase RAM; mask stale tail lanes in the last packed row with `count`.
  */
class PldmTraceIO extends Bundle {
  val capture = Input(Bool())
  val clear = Input(Bool())
  val bank = Input(UInt(16.W))
  val index = Input(UInt(32.W))
  val read = Input(Bool())
  val valid = Output(Bool())
  val part = Input(UInt(16.W))
  val parts = Output(UInt(17.W))
  val pack = Output(UInt(4.W))
  val banks = Output(UInt(17.W))
  val data = Output(UInt(512.W))
  val count = Output(UInt(32.W))
  val dropped = Output(UInt(32.W))
  val almostFull = Output(Bool())
}

object PldmTrace extends HasTableUtils {
  private case class Source(table: String, site: String, layout: String, event: UInt,
                            firstOnly: Boolean, stampBits: Int)
  private val ManifestFile = "pldm-trace.tsv"
  private var sources = Vector.empty[Source]
  private var selected = Set.empty[String]
  private var defaultDepth = 0
  private var depths = Map.empty[String, Int]

  def init(tables: Set[String], entries: Int, overrides: Map[String, Int] = Map.empty): Unit = {
    require(overrides.keySet.subsetOf(tables), s"Unselected trace depth overrides: ${overrides.keySet -- tables}")
    (entries +: overrides.values.toSeq).foreach { n =>
      require(n >= 4 && n <= (1 << 24) && isPow2(n), s"Invalid trace depth: $n")
    }
    selected = tables
    sources = Vector.empty
    defaultDepth = entries
    depths = overrides
    FileRegisters.remove(ManifestFile)
  }

  def enabled: Boolean = selected.nonEmpty
  def accepts(table: String): Boolean = selected.contains(table)

  def log(table: String, site: String, data: Record, en: Bool, clock: Clock, reset: Reset): Unit = {
    if (!accepts(table)) return
    withClockAndReset(clock, reset) {
      recordImpl(table, site, data, en && !reset.asBool, firstOnly = false, stampBits = 48) {
        val stamp = RegInit(0.U(48.W))
        stamp := stamp + 1.U
        stamp
      }
    }
  }

  def record(table: String, site: String, data: Record, valid: Bool, stamp: UInt,
             firstOnly: Boolean = false, stampBits: Int = 48): Unit = {
    if (!accepts(table)) return
    recordImpl(table, site, data, valid, firstOnly, stampBits)(stamp)
  }

  private def recordImpl(table: String, site: String, data: Record, valid: Bool,
                         firstOnly: Boolean, stampBits: Int)(stampGen: => UInt): Unit = {
    require(stampBits == 48 || stampBits == 32, s"unsupported stampBits: $stampBits")
    require(table.matches("[A-Za-z_][A-Za-z0-9_]*") && !site.exists("\t\r\n".contains(_)))
    val columns = get_columns(data, "")
    val widths = columns.map(c => c.high - c.low + 1)
    require(columns.nonEmpty && widths.sum <= 128 * 65536 - stampBits, s"invalid record width for $table")
    val prefix = if (stampBits == 32) "STAMP:32," else ""
    val layout = prefix + columns.zip(widths).map { case (c, w) => s"${c.field.toUpperCase}:$w" }.mkString(",")
    val payloadWidth = widths.sum + stampBits
    val event = VerificationLayers.expose(UInt((payloadWidth + 2).W), VerificationLayers.ChiselDB) { out =>
      val payload = Cat(columns.reverse.map(_.value) :+ stampGen.pad(stampBits)(stampBits - 1, 0))
      // Register events in the producer's own clock domain with a 1-bit toggle so gated cycles
      // (top-level pause or local ClockGate) never produce duplicate writes on an ungated traceClock.
      val tick = RegInit(false.B)
      val armed = RegInit(false.B)
      val latched = Reg(UInt(payloadWidth.W))
      when(valid) {
        tick := !tick
        armed := true.B
        latched := payload
      }
      out := Cat(tick, armed, latched)
    }
    sources :+= Source(table, site, layout, event, firstOnly, stampBits)
  }

  /** Call once in the common clock domain after constructing all producers.
    * Pass `traceClock` when the recorder runs on an ungated master clock while producers may be
    * clock-gated (top-level pause or local `ClockGate`).
    * When `VerificationLayers` is enabled, invoke `connect` (together with its `PldmTraceIO`
    * consumer, e.g., an in-layer GFIFO reader) inside `VerificationLayers.db`.
    */
  def connect(port: PldmTraceIO, traceClock: Option[Clock] = None): Unit = {
    val missing = selected -- sources.map(_.table)
    require(enabled && missing.isEmpty, s"Missing trace tables: $missing")
    require(sources.size <= 65536)
    val capacities = depths.toSeq.sortBy(_._1).map { case (name, size) => s"\t$name=$size" }.mkString
    val manifest = sources.zipWithIndex.map { case (s, i) =>
      s"$i\t${s.table}\t${s.site}\t${s.layout}\n"
    }.mkString(s"PLDM1\t$defaultDepth$capacities\n", "", "")
    FileRegisters.remove(ManifestFile)
    FileRegisters.add(ManifestFile, manifest)
    withClock(traceClock.getOrElse(Module.clock)) {
      port.banks := sources.size.U
      port.parts := 0.U
      port.pack := 1.U
      port.count := 0.U
      port.dropped := 0.U
      val capture = RegNext(port.capture, false.B)
      val frozen = !port.capture && !capture && !port.clear
      val responses = sources.zipWithIndex.map { case (s, i) => connectBank(port, s, i, capture, frozen) }
      val readResponses = responses.map(_._1)
      port.valid := readResponses.map(_._1).reduce(_ || _)
      port.data := Mux1H(readResponses)
      port.almostFull := responses.map(_._2).reduce(_ || _)
    }
  }

  private def connectBank(port: PldmTraceIO, s: Source, idx: Int, capture: Bool, frozen: Bool): ((Bool, UInt), Bool) = {
    val event = VerificationLayers.tap(s.event)
    val width = event.getWidth - 2
    val tick = event(width + 1)
    val armed = event(width)
    val data = event(width - 1, 0)
    val prevTick = RegNext(tick, false.B)
    val compact64 = s.stampBits == 32 && width <= 64
    val parts = if (compact64) 0 else (width + 127) / 128
    val slotBits = if (compact64) 64 else parts * 128
    val depth = depths.getOrElse(s.table, defaultDepth)
    val depthBits = log2Ceil(depth)
    val pack = if (slotBits <= 256) (512 / slotBits).min(depth / 2) else 1
    val count = RegInit(0.U(log2Ceil(depth + 1).W))
    val lost = RegInit(0.U(32.W))
    val active = port.bank === idx.U
    when(active) {
      port.parts := parts.U
      port.pack := pack.U
      port.count := count
      port.dropped := lost
    }
    // Only opt-in producers with first-occurrence semantics may elide repeats.
    // Compare consecutive valid events in one bank, even across idle cycles.
    val write = capture && armed && (tick =/= prevTick)
    val duplicate = if (s.firstOnly) {
      val key = data(width - 1, s.stampBits)
      val previous = RegEnable(key, write)
      val seen = RegInit(false.B)
      when(port.clear) {
        seen := false.B
      }.elsewhen(write) {
        seen := true.B
      }
      seen && previous === key
    } else false.B
    val doWrite = !port.clear && write && !duplicate
    when(port.clear) {
      count := 0.U
      lost := 0.U
    }.elsewhen(doWrite) {
      when(count < depth.U) {
        count := count + 1.U
      }.elsewhen(!lost.andR) {
        lost := lost + 1.U
      }
    }
    val memWrite = doWrite && count < depth.U
    val canRead = active && port.read && frozen && port.index < count
    val (readValid, result) = if (pack > 1) {
      val laneBits = log2Ceil(pack)
      val mem = SyncReadMem(depth / pack, Vec(pack, UInt(width.W)))
      when(memWrite) {
        mem.write(count(depthBits - 1, laneBits), VecInit(Seq.fill(pack)(data)), UIntToOH(count(laneBits - 1, 0)).asBools)
      }
      val read = canRead && port.part === 0.U
      val words = mem.read(port.index(depthBits - 1, laneBits), read)
      (RegNext(read, false.B), Cat(words.reverse.map(_.pad(slotBits))).pad(512))
    } else {
      // With depth >= 4, pack == 1 only occurs for wide entries (parts >= 3).
      val mem = SyncReadMem(depth, UInt(width.W))
      when(memWrite) {
        mem.write(count(depthBits - 1, 0), data)
      }
      val read = canRead && port.part < parts.U
      val word = mem.read(port.index(depthBits - 1, 0), read).pad(slotBits)
      val slices = VecInit.tabulate(parts)(j => word(128 * j + 127, 128 * j))
      (RegNext(read, false.B), slices(RegNext(port.part(log2Ceil(parts) - 1, 0))).pad(512))
    }
    ((readValid -> result), count >= (depth - 2).U)
  }
}
