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
import chisel3.util.experimental.BoringUtils

/** One single-clock snapshot. Read requests are accepted only while frozen. */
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
      require(n >= 2 && n <= (1 << 24) && isPow2(n), s"Invalid trace depth: $n")
    }
    selected = tables
    sources = Vector.empty
    defaultDepth = entries
    depths = overrides
    FileRegisters.remove(ManifestFile)
  }

  def enabled: Boolean = selected.nonEmpty
  def accepts(table: String): Boolean = selected.contains(table)

  // Match get_columns order, including nested records and Vec indices.
  private def leaves(data: Data): Seq[UInt] = data match {
    case r: Record => r.elements.values.toSeq.flatMap(leaves)
    case v: Vec[_] => v.toSeq.flatMap(leaves)
    case e: Element => Seq(e.asUInt).filter(_.getWidth > 0)
  }

  def log(table: String, site: String, data: Record, en: Bool, clock: Clock, reset: Reset): Unit = {
    withClockAndReset(clock, reset) {
      val stamp = RegInit(0.U(48.W))
      stamp := stamp + 1.U
      record(table, site, data, en && !reset.asBool, stamp)
    }
  }

  def record(table: String, site: String, data: Record, valid: Bool, stamp: UInt,
             firstOnly: Boolean = false, stampBits: Int = 48): Unit = {
    require(stampBits == 48 || stampBits == 32, s"unsupported stampBits: $stampBits")
    require(table.matches("[A-Za-z_][A-Za-z0-9_]*") && !site.exists("\t\r\n".contains(_)))
    val columns = get_columns(data, "")
    val fields = leaves(data)
    require(fields.nonEmpty && fields.map(_.getWidth).sum <= 128 * 65536 - stampBits, s"invalid record width for $table")
    val widths = fields.flatMap(f => (0 until f.getWidth by 64).map(i => math.min(64, f.getWidth - i)))
    require(widths.size == columns.size)
    val prefix = if (stampBits == 32) "STAMP:32," else ""
    val layout = prefix + columns.zip(widths).map { case (c, w) => s"${c.field.toUpperCase}:$w" }.mkString(",")
    val event = Cat(valid, Cat(fields.reverse), stamp.pad(stampBits)(stampBits - 1, 0))
    sources :+= Source(table, site, layout, event, firstOnly, stampBits)
  }

  /** Call once in the common clock domain after constructing all producers.
    * Pass traceClock when the recorder runs on an ungated master clock while the DUT may be paused.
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
    val recClock = traceClock.getOrElse(Module.clock)
    withClock(recClock) {
      port.banks := sources.size.U
      port.parts := 0.U
      port.pack := 1.U
      port.count := 0.U
      port.dropped := 0.U
      val responses = sources.zipWithIndex.map { case (s, i) =>
        val event = BoringUtils.bore(s.event)
        val width = event.getWidth - 1
        val compact64 = s.stampBits == 32 && width <= 64
        val parts = if (compact64) 0 else (width + 127) / 128
        val depth = depths.getOrElse(s.table, defaultDepth)
        val pack = if (compact64) {
          if (depth >= 16) 8 else if (depth >= 8) 4 else if (depth >= 4) 2 else 1
        } else if (parts == 1 && depth >= 8) 4
        else if (parts == 1 && depth >= 4) 2
        else if (parts == 2 && depth >= 4) 2
        else 1
        val count = RegInit(0.U(log2Ceil(depth + 1).W))
        val lost = RegInit(0.U(32.W))
        val active = port.bank === i.U
        when(active) {
          port.parts := parts.U
          port.pack := pack.U
          port.count := count
          port.dropped := lost
        }
        // Only opt-in producers with first-occurrence semantics may elide repeats.
        // Compare consecutive valid events in one bank, even across idle cycles.
        val write = port.capture && event(width)
        val duplicate = if (s.firstOnly) {
          val key = event(width - 1, s.stampBits)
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
        }.elsewhen(write && !duplicate) {
          when(count < depth.U) {
            count := count + 1.U
          }.elsewhen(!lost.andR) {
            lost := lost + 1.U
          }
        }
        val (readValid, result) = if (pack > 1) {
          val laneBits = log2Ceil(pack)
          val mem = SyncReadMem(depth / pack, Vec(pack, UInt(width.W)))
          when(doWrite && count < depth.U) {
            val addr = count(log2Ceil(depth) - 1, laneBits)
            val lane = count(laneBits - 1, 0)
            mem.write(addr, VecInit(Seq.fill(pack)(event(width - 1, 0))), UIntToOH(lane).asBools)
          }
          val read = active && port.part === 0.U && port.read && !port.capture && !port.clear && port.index < count
          val words = mem.read(port.index(log2Ceil(depth) - 1, laneBits), read)
          val slotBits = if (compact64) 64 else parts * 128
          val packed = Cat(words.reverse.map(_.pad(slotBits)))
          (RegNext(read, false.B), packed.pad(512))
        } else {
          val mem = SyncReadMem(depth, UInt(width.W))
          when(doWrite && count < depth.U) {
            mem.write(count(log2Ceil(depth) - 1, 0), event(width - 1, 0))
          }
          val read = active && (if (compact64) port.part === 0.U else port.part < parts.U) &&
            port.read && !port.capture && !port.clear && port.index < count
          val word = mem.read(port.index(log2Ceil(depth) - 1, 0), read)
          val padded = word.pad(if (compact64) 64 else parts * 128)
          val slice = if (compact64 || parts == 1) padded else {
            val slices = VecInit.tabulate(parts)(j => padded(128 * j + 127, 128 * j))
            slices(RegNext(port.part(log2Ceil(parts) - 1, 0)))
          }
          (RegNext(read, false.B), slice.pad(512))
        }
        val almostFull = count >= (depth - 1).U
        (readValid -> result, almostFull)
      }
      val readResponses = responses.map(_._1)
      port.valid := readResponses.map(_._1).reduce(_ || _)
      port.data := Mux1H(readResponses)
      port.almostFull := responses.map(_._2).reduce(_ || _)
    }
  }
}
