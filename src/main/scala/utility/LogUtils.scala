/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2024 Institute of Computing Technology, Chinese Academy of Sciences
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

import chisel3._
import chisel3.probe
import chisel3.reflect.DataMirror.{hasProbeTypeModifier, isVisible}
import chisel3.util.experimental.BoringUtils.{bore, tapAndRead}
import chisel3.experimental.BaseModule
import org.chipsalliance.cde.config.{Field, Parameters}
import XSLogLevel.XSLogLevel

import scala.collection.mutable.ListBuffer

case object LogUtilsOptionsKey extends Field[LogUtilsOptions]
case class LogUtilsOptions
(
  enableDebug: Boolean,
  enablePerf: Boolean,
  fpgaPlatform: Boolean,
  enableXMR: Boolean = true
)

object XSLogLevel extends Enumeration {
  type XSLogLevel = Value

  val ALL   = Value(0, "ALL  ")
  val DEBUG = Value("DEBUG")
  val INFO  = Value("INFO ")
  val PERF  = Value("PERF ")
  val WARN  = Value("WARN ")
  val ERROR = Value("ERROR")
  val OFF   = Value("OFF  ")
}

// Correspond to XSLog apply
case class LogPerfParam (
  debugLevel: XSLogLevel,
  prefix: Boolean,
  cond: Bool,
  fmt: String,
  data: Seq[Data],
  moduleTag: String
)

class LogPerfIO extends Bundle {
  val timer = UInt(64.W)
  val logEnable = Bool()
  val clean = Bool()
  val dump = Bool()
}

private[utility] trait XSLogTap {
  def tapOrGet[T <: Data](data: T)(implicit p: Parameters): T = {
    if (hasProbeTypeModifier(data)) {
      if (isVisible(data)) probe.read(data)
      else tapAndRead(data)
    } else if (isVisible(data))
      data
    else if (p(LogUtilsOptionsKey).enableXMR)
      tapAndRead(data)
    else
      bore(data)
  }
}

object XSLog extends XSLogTap {
  private val logInfos = ListBuffer.empty[LogPerfParam]
  private val callBacks = ListBuffer.empty[(LogPerfIO) => Unit]
  private val callBacksWithClock = ListBuffer.empty[(LogPerfIO, Reset, Clock) => Unit]
  private val logModules = ListBuffer.empty[BaseModule]

  private def unpackPrintable(pable: Printable): (String, Seq[Data]) = {
    val fmt = ListBuffer.empty[String]
    val data = ListBuffer.empty[Data]
    pable match {
      case Printables(p) => p.foreach { pb =>
        val (subfmt, subdata) = unpackPrintable(pb)
        fmt += subfmt
        data ++= subdata
      }
      case y: FirrtlFormat => {
        data += VerificationLayers.exportIfInDebug(WireInit(y.bits))
        if      (y.isInstanceOf[Decimal])     fmt += "%d"
        else if (y.isInstanceOf[Hexadecimal]) fmt += "%x"
        else if (y.isInstanceOf[Binary])      fmt += "%b"
        else if (y.isInstanceOf[Character])   fmt += "%c"
      }
      case PString(str) => fmt += str
      case other => throw new IllegalArgumentException("XSLog not support unpack: " + other.toString)
    }
    (fmt.mkString(""), data.toSeq)
  }

  // Access source Data in or not in current Module, called in LogPerfEndpoint to wrap boring wires
  def tapInfos(implicit p: Parameters): Seq[LogPerfParam] = {
    tapMatching(_ => true)
  }

  private[utility] def tapMatching(select: LogPerfParam => Boolean)(implicit p: Parameters): Seq[LogPerfParam] = {
    logInfos.iterator.filter(select).toVector.map { info =>
      info.copy(
        cond = tapOrGet(info.cond),
        data = info.data.map(tapOrGet _)
      )
    }
  }

  // XSPerf depends on passed LogPerfIO, so they deferred apply to endpoint
  // so original module should be passed for hierarchical module name
  def apply(debugLevel: XSLogLevel, curModOpt: Option[BaseModule])
           (prefix: Boolean, cond: Bool, pable: Printable)(implicit p: Parameters): Unit = {
    val logOpts = p(LogUtilsOptionsKey)
    val enableDebug = logOpts.enableDebug && debugLevel != XSLogLevel.PERF
    val enablePerf = logOpts.enablePerf && debugLevel == XSLogLevel.PERF
    if (!logOpts.fpgaPlatform && (enableDebug || enablePerf || debugLevel == XSLogLevel.ERROR)) {
      require(chisel3.XSCompatibility.currentWhen.isEmpty,
        "XSLog to be collect not supported inside whenContext, use XSLog(cond, pable) instead")
      require(chisel3.XSCompatibility.currentModule.isDefined, "XSLog should be called inside a module")
      val curMod = curModOpt.getOrElse(chisel3.XSCompatibility.currentModule.get)
      if (!logModules.contains(curMod)) logModules += curMod
      val (fmt, data) = unpackPrintable(pable)
      val moduleTag = curMod.toString
      // Deferred and buffered apply()
      if (debugLevel == XSLogLevel.ERROR) {
        when(cond) {
          assert(false.B) //assert at current module for better error location
        }
      }
      logInfos.addOne(LogPerfParam(debugLevel, prefix, VerificationLayers.exportIfInDebug(cond), fmt, data, moduleTag))
    }
  }

  def apply(debugLevel: XSLogLevel)
           (prefix: Boolean, cond: Bool, pable: Printable)(implicit p: Parameters): Unit = {
    apply(debugLevel, None)(prefix, cond, pable)
  }

  def collect(ctrl: LogPerfIO)(implicit p: Parameters): Unit = {
    if (VerificationLayers.isEnabled) {
      require(p(LogUtilsOptionsKey).enableXMR, "Verification layers require enableXMR for Log/Perf collection")
      VerificationLayers.perf {
        val perfEndpoint = VerificationLayers.elideNestedLayers { Module(new PerfEndpoint()) }
        perfEndpoint.io := ctrl
      }
      VerificationLayers.log {
        val logEndpoint = VerificationLayers.elideNestedLayers { Module(new LogEndpoint()) }
        logEndpoint.io := ctrl
      }
    } else {
      val logEndpoint = Module(new LogPerfEndpoint())
      logEndpoint.io := ctrl
    }
  }

  def collect(timer: UInt, logEnable: Bool, clean: Bool, dump: Bool)(implicit p: Parameters): Unit = {
    val ctrl = Wire(new LogPerfIO)
    ctrl.timer := timer
    ctrl.logEnable := logEnable
    ctrl.clean := clean
    ctrl.dump := dump
    collect(ctrl)
  }

  // As XSPerf depends on LogPerfIO, their apply will be buffered until collection
  // Register collect() method from Callers when first apply, then call that during collection
  def registerCaller(caller: LogPerfIO => Unit): Unit = callBacks += caller
  def registerCallerWithClock(caller: (LogPerfIO, Reset, Clock) => Unit): Unit = callBacksWithClock += caller
  def invokeCaller(ctrl: LogPerfIO): Unit = callBacks.foreach(caller => caller(ctrl))
  def invokeCallerWithClock(ctrl: LogPerfIO, reset: Reset, clock: Clock) = callBacksWithClock.foreach(caller => caller(ctrl, reset, clock))

  private var replacements = Vector.empty[(String, String)]

  // Should only be called during firrtl phase(ChiselStage)
  // PathName can not be accessed until circuit elaboration
  def replaceFIRStr(str: String): String = {
    // Modules are only appended. Resolve paths after elaboration, once per module list.
    if (replacements.size != logModules.size) {
      replacements = logModules.iterator.map(m => (m.toString, m.pathName)).toVector
    }
    replacements.foldLeft(str) { case (acc, (tag, path)) =>
      acc.replace(tag, path)
    }
  }
}

sealed abstract class LogHelper(val logLevel: XSLogLevel){

  def apply(cond: Bool, fmt: String, data: Bits*)(implicit p: Parameters): Unit =
    apply(cond, Printable.pack(fmt, data:_*))
  def apply(cond: Bool, pable: Printable)(implicit p: Parameters): Unit = apply(true, cond, pable)
  def apply(fmt: String, data: Bits*)(implicit p: Parameters): Unit =
    apply(Printable.pack(fmt, data:_*))
  def apply(pable: Printable)(implicit p: Parameters): Unit = apply(true.B, pable)
  def apply(prefix: Boolean, cond: Bool, fmt: String, data: Bits*)(implicit p: Parameters): Unit =
    apply(prefix, cond, Printable.pack(fmt, data:_*))
  def apply(prefix: Boolean, cond: Bool, pable: Printable)(implicit p: Parameters): Unit ={
    XSLog(logLevel)(prefix, cond, pable)
  }
}

object XSDebug extends LogHelper(XSLogLevel.DEBUG)

object XSInfo extends LogHelper(XSLogLevel.INFO)

object XSWarn extends LogHelper(XSLogLevel.WARN)

object XSError extends LogHelper(XSLogLevel.ERROR)

private abstract class LogPerfEndpointBase(includePerf: Boolean, includeLog: Boolean)(implicit p: Parameters) extends Module {
  val io = IO(Input(new LogPerfIO))
  private def concatAndPrint(infos: Seq[LogPerfParam]): Unit = {
    infos.grouped(1000).foreach { infos =>
      val pable = infos.map { info =>
        val commonInfo = p"[${info.debugLevel}][time=${io.timer}] ${info.moduleTag}: "
        (if (info.prefix) commonInfo else p"") + Printable.pack(info.fmt, info.data: _*)
      }.reduce(_ + _)
      printf(pable)
    }
  }

  private def emit(entries: Seq[LogPerfParam]): Unit = {
    // Group printfs with same cond to reduce system tasks for better thread schedule
    entries.groupBy(_.cond).values.foreach { infos =>
      val cond = infos.head.cond
      val errs = infos.filter(_.debugLevel == XSLogLevel.ERROR)
      if (!errs.isEmpty) {
        when (cond) {
          concatAndPrint(errs)
          // assert at local module for better error location
        }
      }
      val logs = infos.filterNot(_.debugLevel == XSLogLevel.ERROR)
      if (!logs.isEmpty) {
        when(io.logEnable && cond) {
          concatAndPrint(logs)
        }
      }
    }
  }

  if (includePerf) {
    // To collect deferred call from XSPerf/..., invoke all registered caller
    XSLog.invokeCallerWithClock(io, reset, clock)
    XSLog.invokeCaller(io)
  }

  val entries = (includePerf, includeLog) match {
    case (true, true)   => XSLog.tapInfos
    case (true, false)  => XSLog.tapMatching(_.debugLevel == XSLogLevel.PERF)
    case (false, true)  => XSLog.tapMatching(_.debugLevel != XSLogLevel.PERF)
    case (false, false) => Seq.empty
  }
  emit(entries)
}

private class LogPerfEndpoint()(implicit p: Parameters) extends LogPerfEndpointBase(true, true)
private class PerfEndpoint()(implicit p: Parameters) extends LogPerfEndpointBase(true, false)
private class LogEndpoint()(implicit p: Parameters) extends LogPerfEndpointBase(false, true)
