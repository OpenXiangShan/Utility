package utility

import chisel3._
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import org.scalatest.funsuite.AnyFunSuite
import scala.sys.process._

/** Exercise the emitted C++, rather than a separate reimplementation of it. */
class ChiselMapSpec extends AnyFunSuite {
  class Key extends Bundle {
    val pc = UInt(64.W)
  }
  class Value extends Bundle {
    val samples = UInt(64.W)
    val cycles = UInt(64.W)
  }

  test("runtime gating, sorting, saturation and warmup retry without mixing samples") {
    ChiselMap.init(true)
    ChiselMap.createTableBase("Test", Vec(2, new Key), Vec(2, new Value), "cycles", "samples")
    val dir = Files.createTempDirectory("chiselmap-test-")
    Files.createDirectory(dir.resolve("retry.Test.csv"))
    def write(name: String, data: String): Unit = Files.write(dir.resolve(name), data.getBytes(UTF_8))
    write("chisel_map.h", ChiselMap.getCHeader)
    write("chisel_map.cpp", ChiselMap.getCpp)
    // Derive call arguments from the real flattened schema.
    val keyOrder = ChiselMapLayout.fields(Vec(2, new Key), "key")
    val valueOrder = ChiselMapLayout.fields(Vec(2, new Value), "value")
    def call(pc0: String, cycles0: String, pc1: String, cycles1: String): String = {
      val params = keyOrder.map(f => if (f.name.startsWith("key_0")) pc0 else pc1) ++
        valueOrder.map { field =>
          if (field.name.endsWith("samples")) "1"
          else if (field.name.startsWith("value_0")) cycles0
          else cycles1
        }
      s"Test_map_write(${(params ++ Seq("1", "1", "\"test\"")).mkString(", ")});"
    }
    // Compile and execute the emitted implementation, including disabled collection.
    write(
      "test.cpp",
      s"""
      |#include "chisel_map.cpp"
      |#include <cassert>
      |#include <unistd.h>
      |int main() {
      |  init_map(false);
      |  ${call("0x10", "7", "0x20", "3")}
      |  assert(map_Test.entries.empty());
      |  init_map(true);
      |  ${call("0x10", "7", "0x20", "3")}
      |  ${call("0x10", "2", "0x20", "20")}
      |  assert(map_Test.entries.size() == 2);
      |  assert(save_maps("ranked"));
      |  assert(warmup_save_maps("warmup"));
      |  assert(map_Test.entries.empty());
      |  assert(retry_warmup_save_maps("unused") == ChiselMapWarmupRetry::NotPending);
      |  ${call("0x30", "UINT64_MAX", "0x30", "1")}
      |  assert(!warmup_save_maps("retry"));
      |  assert(map_Test.entries.empty() && map_Test.overflows == 0);
      |  ${call("0x40", "6", "0x40", "1")}
      |  assert(retry_warmup_save_maps("retry") == ChiselMapWarmupRetry::Failed);
      |  assert(save_maps("after"));
      |  assert(rmdir("retry.Test.csv") == 0);
      |  assert(retry_warmup_save_maps("retry") == ChiselMapWarmupRetry::Saved);
      |  assert(retry_warmup_save_maps("unused") == ChiselMapWarmupRetry::NotPending);
      |  assert(!save_maps("missing-directory/result"));
      |  init_map(false);
      |  assert(save_maps("disabled"));
      |}
      |""".stripMargin
    )
    val compileArgs = Seq("g++", "-std=c++17", "-Wall", "-Wextra", "-Werror", "test.cpp", "-o", "test")
    val compile = Process(compileArgs, dir.toFile).!
    assert(compile == 0)
    assert(Process(Seq(dir.resolve("test").toString), dir.toFile).! == 0)
    // Validate ranking, averages, warmup reset and saturation in exported files.
    val csv = Files.readAllLines(dir.resolve("ranked.Test.csv"))
    assert(csv.get(1).startsWith("0x20,"))
    assert(csv.get(2).startsWith("0x10,"))
    assert(csv.get(1).contains("23"))
    assert(Files.readString(dir.resolve("ranked.Test.txt")).contains("avg_value_cycles=11.500"))
    assert(!Files.exists(dir.resolve("disabled.Test.csv")))
    val formal = Files.readAllLines(dir.resolve("after.Test.csv"))
    assert(formal.size == 2 && formal.get(1).startsWith("0x40,"))
    assert(Files.readString(dir.resolve("after.Test.txt")).contains("saturated additions=0"))
    val retried = Files.readAllLines(dir.resolve("retry.Test.csv"))
    assert(retried.size == 2 && retried.get(1).startsWith("0x30,"))
    assert(retried.get(1).contains("18446744073709551615"))
    assert(Files.readString(dir.resolve("retry.Test.txt")).contains("saturated additions=1"))
    info(s"Generated C++ functional results: $dir")
  }

  test("same-name tables reject different widths, lane counts and sorting policies") {
    ChiselMap.init(true)
    val first = ChiselMap.createTable("Schema", Vec(1, UInt(32.W)))
    assert(ChiselMap.createTable("Schema", Vec(1, UInt(32.W))) eq first)
    intercept[IllegalArgumentException] { ChiselMap.createTable("Schema", Vec(1, UInt(64.W))) }
    intercept[IllegalArgumentException] { ChiselMap.createTable("Schema", Vec(2, UInt(32.W))) }
    intercept[IllegalArgumentException] { ChiselMap.createTable("bad-name", Vec(1, UInt(32.W))) }
    ChiselMap.createTableBase("SortPolicy", Vec(1, new Key), Vec(1, new Value), "cycles", "samples")
    intercept[IllegalArgumentException] {
      ChiselMap.createTableBase("SortPolicy", Vec(1, new Key), Vec(1, new Value), "samples", "samples")
    }
    // Deliberately use an underscore and nesting to produce the same flattened name.
    class Collision extends Bundle {
      val a_b = UInt(8.W)
      val a = new Bundle { val b = UInt(8.W) }
    }
    intercept[IllegalArgumentException] { ChiselMap.createTable("Collision", Vec(1, new Collision)) }
    ChiselMap.init(false)
    assert(!ChiselMap.getCpp.contains("Schema_map_write"))
  }
}
