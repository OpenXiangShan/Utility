/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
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

package utility

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._

class PerfEvent extends Bundle {
  val value = UInt(6.W)
}

case class PerfEventInfo(name: String, value: UInt, description: String) {
  def withName(newName: String): PerfEventInfo = copy(name = newName)
}

trait HasPerfEvents { this: RawModule =>
  val perfEvents: Seq[(String, UInt)]

  lazy val io_perf: Vec[PerfEvent] = IO(Output(Vec(perfEvents.length, new PerfEvent)))
  def generatePerfEvent(noRegNext: Option[Seq[Int]] = None): Unit = {
    for (((out, (name, counter)), i) <- io_perf.zip(perfEvents).zipWithIndex) {
      require(!name.contains("/"))
      out.value := RegNext(RegNext(counter))
      if (noRegNext.isDefined && noRegNext.get.contains(i)) {
        out.value := counter
      }
    }
  }
  def getPerfEvents: Seq[(String, UInt)] = {
    perfEvents.map(_._1).zip(io_perf).map(x => (x._1, x._2.value))
  }
  def getPerf: Vec[PerfEvent] = io_perf
}

trait HasPerfEventInfos { this: RawModule =>
  val perfEvents: Seq[PerfEventInfo]

  lazy val io_perf: Vec[PerfEvent] = IO(Output(Vec(perfEvents.length, new PerfEvent)))
  def generatePerfEvent(noRegNext: Option[Seq[Int]] = None): Unit = {
    for (((out, event), i) <- io_perf.zip(perfEvents).zipWithIndex) {
      require(!event.name.contains("/"))
      out.value := RegNext(RegNext(event.value))
      if (noRegNext.isDefined && noRegNext.get.contains(i)) {
        out.value := event.value
      }
    }
  }
  def getPerfEventInfos: Seq[PerfEventInfo] =
    perfEvents.zip(io_perf).map { case (event, port) => event.copy(value = port.value) }
  def getPerfEvents: Seq[(String, UInt)] =
    getPerfEventInfos.map { event => (event.name, event.value) }
  def getPerf: Vec[PerfEvent] = io_perf
}

class HPerfCounter(val numPCnt: Int, val fast: Boolean = false)(implicit p: Parameters)
  extends Module with HasPerfEventInfos {
  val io = IO(new Bundle {
    val hpm_event   = Input(UInt(64.W))
    val events_sets = Input(Vec(numPCnt, new PerfEvent))
  })

  val events_incr_0 = RegNext(io.events_sets(io.hpm_event( 9,  0)))
  val events_incr_1 = RegNext(io.events_sets(io.hpm_event(19, 10)))
  val events_incr_2 = RegNext(io.events_sets(io.hpm_event(29, 20)))
  val events_incr_3 = RegNext(io.events_sets(io.hpm_event(39, 30)))

  val event_op_0 = RegNext(io.hpm_event(44, 40))
  val event_op_1 = RegNext(io.hpm_event(49, 45))
  val event_op_2 = RegNext(io.hpm_event(54, 50))

  def combineEvents(cnt_1: UInt, cnt_2: UInt, optype: UInt): UInt =
    Mux(optype(0), cnt_1 & cnt_2,
    Mux(optype(1), cnt_1 ^ cnt_2,
    Mux(optype(2), cnt_1 + cnt_2,
                   cnt_1 | cnt_2)))

  val event_step_0 = combineEvents(events_incr_0.value, events_incr_1.value, event_op_0)
  val event_step_1 = combineEvents(events_incr_2.value, events_incr_3.value, event_op_1)

  // add registers to optimize the timing (like pipelines)
  val event_op_2_reg = RegNext(event_op_2)
  val event_step_0_reg = RegNext(event_step_0)
  val event_step_1_reg = RegNext(event_step_1)
  val selected = combineEvents(event_step_0_reg, event_step_1_reg, event_op_2_reg)

  val perfEvents = Seq(("selected", selected).withDescription("Combined increment selected by one mhpmevent register."))
  // fast mode keeps a single output register in HPerfMonitor to shorten HPM event latency.
  generatePerfEvent(noRegNext = if (fast) Some(Seq(0)) else None)
}

class HPerfMonitor(numCSRPCnt: Int, numPCnt: Int, val fast: Boolean = false)(implicit p: Parameters)
  extends Module with HasPerfEventInfos {
  val io = IO(new Bundle {
    val hpm_event   = Input(Vec(numCSRPCnt, UInt(64.W)))
    val events_sets = Input(Vec(numPCnt, new PerfEvent))
  })

  val perfEvents = io.hpm_event.zipWithIndex.map { case (hpm, i) =>
    val hpc = Module(new HPerfCounter(numPCnt, fast))
    hpc.io.events_sets <> io.events_sets
    hpc.io.hpm_event   := hpm
    val selected = hpc.getPerfEventInfos.head
    if (fast) {
      selected.copy(value = RegNext(selected.value)).withName(s"${selected.name}_$i")
    } else {
      selected.withName(s"${selected.name}_$i")
    }
  }
  if (fast) {
    generatePerfEvent(noRegNext = Some((0 until perfEvents.length).toSeq))
  } else {
    generatePerfEvent()
  }
}

object HPerfMonitor {
  def apply(
    hpm_event: Seq[UInt],
    events_sets: Seq[PerfEvent],
    fast: Boolean = false,
  )(implicit p: Parameters): HPerfMonitor = {
    val hpm = Module(new HPerfMonitor(hpm_event.length, events_sets.length, fast))
    hpm.io.hpm_event := hpm_event
    hpm.io.events_sets := events_sets
    hpm
  }
}
