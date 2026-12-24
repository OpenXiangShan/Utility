/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* See http://license.coscl.org.cn/MulanPSL2 for the license.
***************************************************************************************/

package utility

import chisel3._
import chisel3.experimental.StringParam
import chisel3.util._

/** Structural description shared by the C++ generator and the DPI writer.
  * Wide leaves are split into little-endian 64-bit chunks. Values are unsigned
  * additive counters; signed arithmetic and carry between chunks are not implied.
  */
private[utility] object ChiselMapLayout {
  // DPI transports each numeric argument as an unsigned 64-bit word.
  val DpiWordBits = 64

  case class Field(name: String, port: String, width: Int, low: Int, size: Int, kind: String) {
    def expression: String = if (width <= DpiWordBits) port else s"$port[${low + size - 1}:$low]"
  }

  def fields(data: Data, prefix: String): Seq[Field] = data match {
    case record: Record => record.elements.toSeq.flatMap { case (name, value) =>
      fields(value, s"${prefix}_$name")
    }
    case vector: Vec[_] => vector.zipWithIndex.flatMap { case (value, index) =>
      fields(value, s"${prefix}_$index")
    }.toSeq
    case leaf: Element =>
      require(leaf.widthKnown && leaf.getWidth > 0, s"ChiselMap requires a positive known width: $prefix")
      val width = leaf.getWidth
      (0 until width by DpiWordBits).map { low =>
        val suffix = if (width <= DpiWordBits) "" else s"_${low / DpiWordBits}"
        Field(prefix + suffix, prefix, width, low, math.min(DpiWordBits, width - low), leaf.getClass.getName)
      }
    case other => throw new IllegalArgumentException(s"Unsupported ChiselMap data: $other")
  }
}

/** One named aggregation table. Every enabled lane adds its value to its key.
  * Names identify tables globally; callers should include the hart ID.
  */
class ChiselMapTable[K <: Data, V <: Data] private[utility] (
  val enabled: Boolean,
  val mapName: String,
  val keyHw: Vec[K],
  val valueHw: Vec[V],
  val sortBy: String,
  val countBy: String
) {
  import ChiselMapLayout._

  /** Validate the flattened schema before registering any generated code. */
  require(mapName.matches("[A-Za-z_][A-Za-z0-9_]*"), s"Invalid ChiselMap name: $mapName")
  require(keyHw.nonEmpty && keyHw.size == valueHw.size, "ChiselMap key/value lane counts must match and be nonzero")
  private[utility] val keyFields = fields(keyHw.head, "key")
  private[utility] val valueFields = fields(valueHw.head, "value")
  for (columns <- Seq(keyFields, valueFields)) {
    require(columns.nonEmpty, "ChiselMap keys and values must contain at least one leaf")
    require(columns.map(_.name).distinct.size == columns.size, "ChiselMap flattened field name collision")
    require(columns.forall(_.name.matches("[A-Za-z_][A-Za-z0-9_]*")), "Invalid ChiselMap field name")
  }

  // Export policy belongs to schema identity, not just the hardware leaf types.
  private[utility] val signature = (fields(keyHw, "key"), fields(valueHw, "value"), sortBy, countBy)
  private val sortIndex = if (sortBy.isEmpty) 0 else valueFields.indexWhere(_.name == s"value_$sortBy")
  private val countIndex = if (countBy.isEmpty) -1 else valueFields.indexWhere(_.name == s"value_$countBy")
  require(sortIndex >= 0, s"Unknown ChiselMap sort field: $sortBy")
  require(countBy.isEmpty || countIndex >= 0, s"Unknown ChiselMap count field: $countBy")
  private val symbol = s"map_$mapName"

  /** Connect all writer inputs at the logging site. */
  def log(key: Vec[K], value: Vec[V], en: Vec[Bool], site: String, clock: Clock, reset: Reset): Unit = {
    require(key.size == keyHw.size && value.size == valueHw.size && en.size == keyHw.size)
    if (enabled) {
      val writer = Module(new ChiselMapWriter(mapName, keyHw, valueHw, site))
      writer.io.clock := clock
      writer.io.reset := reset
      writer.io.key := key
      writer.io.value := value
      writer.io.en := en
    }
  }

  def log(key: Vec[Valid[K]], value: Vec[V], site: String, clock: Clock, reset: Reset): Unit =
    log(VecInit(key.map(_.bits)), value, VecInit(key.map(_.valid)), site, clock, reset)

  /** Scalar increments are intended for createTable's UInt counters. */
  def log(key: Vec[Valid[K]], value: UInt, site: String, clock: Clock, reset: Reset)(implicit ev: V =:= UInt): Unit = {
    val values = Wire(valueHw.cloneType)
    values.foreach(v => ev(v) := value)
    log(key, values, site, clock, reset)
  }

  private[utility] def cpp: String = {
    val keys = fields(keyHw, "key")
    val values = fields(valueHw, "value")
    val enables = (0 until keyHw.size).map(i => s"en_$i")
    val arguments = (keys.map(_.name) ++ values.map(_.name) ++ enables).map(n => s"uint64_t $n") :+ "const char *site"
    // Emit one saturating update per lane; disabled lanes never create rows.
    val insert = (0 until keyHw.size).map { lane =>
      val k = keys.slice(lane * keyFields.size, (lane + 1) * keyFields.size).map(_.name).mkString(", ")
      val v = values.slice(lane * valueFields.size, (lane + 1) * valueFields.size).map(_.name).mkString(", ")
      s"""if (en_$lane) {
         |    auto &target = $symbol.entries[${symbol}_key{{$k}}];
         |    const ${symbol}_value increment{{$v}};
         |    for (size_t i = 0; i < increment.size(); ++i) {
         |      if (UINT64_MAX - target[i] < increment[i]) {
         |        target[i] = UINT64_MAX;
         |        ++$symbol.overflows;
         |      } else target[i] += increment[i];
         |    }
         |  }""".stripMargin
    }.mkString("\n  ")
    // Both export formats share the same schema and descending sort metric.
    val csvHeader = (keyFields.map(_.name) ++ valueFields.map(_.name)).mkString(",")
    val textHeader = (keyFields.map(_.name) ++ valueFields.map(_.name)).mkString(" ")
    val average = if (countIndex < 0) "" else s"""
      |    text << " avg_${valueFields(sortIndex).name}="
      |         << (row.second[$countIndex]
      |             ? static_cast<long double>(row.second[$sortIndex]) / row.second[$countIndex] : 0.0L);
      |""".stripMargin
    s"""
       |using ${symbol}_key = std::array<uint64_t, ${keyFields.size}>;
       |using ${symbol}_value = std::array<uint64_t, ${valueFields.size}>;
       |using ${symbol}_data = ChiselMapData<${symbol}_key, ${symbol}_value>;
       |static ${symbol}_data $symbol, warmup_$symbol;
       |extern "C" void ${mapName}_map_write(${arguments.mkString(", ")}) {
       |  if (!chiselmap_enabled) return;
       |  (void)site;
       |  $insert
       |}
       |static bool save_$symbol(const std::string &prefix, const ${symbol}_data &data) {
       |  using Row = std::pair<${symbol}_key, ${symbol}_value>;
       |  std::vector<Row> rows(data.entries.begin(), data.entries.end());
       |  std::sort(rows.begin(), rows.end(), [](const Row &a, const Row &b) {
       |    if (a.second[$sortIndex] != b.second[$sortIndex]) return a.second[$sortIndex] > b.second[$sortIndex];
       |    return a.first < b.first;
       |  });
       |  const std::string base = prefix + ".$mapName";
       |  std::ofstream csv(base + ".csv"), text(base + ".txt");
       |  if (!csv || !text) { std::cerr << "ChiselMap: cannot open " << base << std::endl; return false; }
       |  csv << "$csvHeader\\n";
       |  text << "$mapName: sorted by ${valueFields(sortIndex).name} (descending), rows=" << rows.size()
       |       << ", saturated additions=" << data.overflows << "\\nrank share(%) $textHeader\\n";
       |  long double total = 0;
       |  for (const auto &row : rows) total += row.second[$sortIndex];
       |  size_t rank = 0;
       |  text << std::fixed << std::setprecision(3);
       |  for (const auto &row : rows) {
       |    text << ++rank << ' ' << (total ? 100.0L * row.second[$sortIndex] / total : 0.0L);
       |    for (size_t i = 0; i < row.first.size(); ++i) {
       |      if (i) csv << ',';
       |      csv << "0x" << std::hex << row.first[i] << std::dec;
       |      text << " 0x" << std::hex << row.first[i] << std::dec;
       |    }
       |    for (const auto value : row.second) { csv << ',' << value; text << ' ' << value; }
       |    $average
       |    csv << '\\n'; text << '\\n';
       |  }
       |  csv.close(); text.close();
       |  if (!csv || !text) { std::cerr << "ChiselMap: write failed for " << base << std::endl; return false; }
       |  return true;
       |}
       |""".stripMargin
  }
}

/** Named transport interface; enable lanes remain separate from payloads. */
private class ChiselMapWriterIO[K <: Data, V <: Data](keys: Vec[K], values: Vec[V]) extends Bundle {
  val clock = Input(Clock())
  val reset = Input(Reset())
  val key = Input(keys.cloneType)
  val value = Input(values.cloneType)
  val en = Input(Vec(keys.size, Bool()))
}

/** A single DPI module per table, with an identical uint64_t/longint ABI for all
  * numeric arguments, including lane enables. Reset suppresses updates.
  */
private class ChiselMapWriter[K <: Data, V <: Data](name: String, keys: Vec[K], values: Vec[V], site: String)
    extends BlackBox(Map("site" -> StringParam(site))) with HasBlackBoxInline {
  import ChiselMapLayout._
  val io = IO(new ChiselMapWriterIO(keys, values))

  // Keep flattened port order identical to the generated C++ arguments.
  val columns = fields(io.key, "key") ++ fields(io.value, "value") ++ fields(io.en, "en")
  val ports = columns.map(f => (f.port, f.width)).distinct
  val arguments = columns.map(f => s"input longint unsigned ${f.name}") :+ "input string site"
  val moduleName = s"${name}MapWriter"
  setInline(
    s"$moduleName.sv",
    s"""
    |module $moduleName(
    |  ${ports.map { case (port, width) => s"input [${width - 1}:0] $port" }.mkString(",\n  ")},
    |  input clock, input reset
    |);
    |  parameter string site = "";
    |  import "DPI-C" function void ${name}_map_write(${arguments.mkString(", ")});
    |  always @(posedge clock) begin
    |    if (!reset && (${(0 until keys.size).map(i => s"en_$i").mkString(" | ")}))
    |      ${name}_map_write(${columns.map(f => s"64'(${f.expression})").mkString(", ")}, site);
    |  end
    |endmodule
    |""".stripMargin
  )
  override def desiredName: String = moduleName
}

/** Elaboration-time registry. init must precede hardware construction; generated
  * C++ owns the runtime enable flag and holds only aggregated rows, not a trace.
  */
object ChiselMap {
  private val tables = scala.collection.mutable.LinkedHashMap.empty[String, ChiselMapTable[_, _]]
  private var enabled = false

  def init(enable: Boolean): Unit = {
    tables.clear()
    enabled = enable
  }

  /** Reuse a table only when all lanes and export policies have identical schemas. */
  def createTableBase[K <: Data, V <: Data](
    name: String,
    key: Vec[K],
    value: Vec[V],
    sortBy: String = "",
    countBy: String = ""
  ): ChiselMapTable[K, V] = {
    val candidate = new ChiselMapTable(enabled, name, key, value, sortBy, countBy)
    tables.get(name) match {
      case Some(existing) =>
        require(existing.signature == candidate.signature, s"ChiselMap schema conflict: $name")
        existing.asInstanceOf[ChiselMapTable[K, V]]
      case None =>
        tables(name) = candidate
        candidate
    }
  }

  def createTable[K <: Data](name: String, key: Vec[K]): ChiselMapTable[K, UInt] =
    createTableBase(name, key, Vec(key.size, UInt(64.W)))

  def getCHeader: String = """#ifndef XIANGSHAN_CHISEL_MAP_H
    |#define XIANGSHAN_CHISEL_MAP_H
    |void init_map(bool enabled);
    |bool save_maps(const char *prefix);
    |bool warmup_save_maps(const char *prefix);
    |enum class ChiselMapWarmupRetry { NotPending, Saved, Failed };
    |ChiselMapWarmupRetry retry_warmup_save_maps(const char *prefix);
    |#endif
    |""".stripMargin

  def getCpp: String = {
    val active = tables.values.filter(_.enabled).toSeq
    val symbols = active.map(t => s"map_${t.mapName}")
    def tableLines(lines: String => String): String = symbols.map(lines).mkString("\n  ")

    s"""#include "chisel_map.h"
       |#include <algorithm>
       |#include <array>
       |#include <cstdint>
       |#include <fstream>
       |#include <iomanip>
       |#include <iostream>
       |#include <map>
       |#include <string>
       |#include <utility>
       |#include <vector>
       |template <typename Key, typename Value>
       |struct ChiselMapData {
       |  std::map<Key, Value> entries;
       |  uint64_t overflows = 0;
       |};
       |static bool chiselmap_enabled = false;
       |static bool warmup_pending = false;
       |${active.map(_.cpp).mkString("\n")}
       |static void clear_warmup_maps() {
       |  ${tableLines(name => s"warmup_$name = {};")}
       |  warmup_pending = false;
       |}
       |void init_map(bool enabled) {
       |  chiselmap_enabled = enabled;
       |  ${tableLines(name => s"$name = {};")}
       |  clear_warmup_maps();
       |}
       |bool save_maps(const char *prefix) {
       |  if (!chiselmap_enabled) return true;
       |  (void)prefix;
       |  bool ok = true;
       |  ${tableLines(name => s"ok = save_$name(prefix, $name) && ok;")}
       |  return ok;
       |}
       |ChiselMapWarmupRetry retry_warmup_save_maps(const char *prefix) {
       |  if (!warmup_pending) return ChiselMapWarmupRetry::NotPending;
       |  (void)prefix;
       |  bool ok = true;
       |  ${tableLines(name => s"ok = save_$name(prefix, warmup_$name) && ok;")}
       |  if (!ok) return ChiselMapWarmupRetry::Failed;
       |  clear_warmup_maps();
       |  return ChiselMapWarmupRetry::Saved;
       |}
       |bool warmup_save_maps(const char *prefix) {
       |  if (!chiselmap_enabled) return true;
       |  if (warmup_pending) return false;
       |  // Move the old counters aside before exporting so formal collection starts at zero.
       |  ${tableLines(name => s"std::swap($name, warmup_$name);")}
       |  warmup_pending = true;
       |  return retry_warmup_save_maps(prefix) == ChiselMapWarmupRetry::Saved;
       |}
       |""".stripMargin
  }

  def addToFileRegisters: Unit = {
    FileRegisters.add("chisel_map.h", getCHeader)
    FileRegisters.add("chisel_map.cpp", getCpp)
  }
}
