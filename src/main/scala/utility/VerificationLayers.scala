package utility

import scala.collection.mutable
import scala.util.DynamicVariable

import chisel3.{Data, IO, Output, Wire, WireInit, chiselTypeOf, layer}
import chisel3.experimental.BaseModule
import chisel3.layer.{Layer, LayerConfig}
import chisel3.probe.{Probe, ProbeValue, define}
import chisel3.reflect.DataMirror
import chisel3.util.experimental.BoringUtils

private object VerificationDebugRoot {
  private implicit val parent: Layer = chisel3.layers.Verification
  object Debug extends Layer(LayerConfig.Extract())
}

object VerificationLayers {
  val Debug: Layer = VerificationDebugRoot.Debug

  private implicit val debugParent: Layer = Debug
  object DiffTest extends Layer(LayerConfig.Extract())
  object ChiselDB extends Layer(LayerConfig.Extract())
  object Log extends Layer(LayerConfig.Extract())
  object Perf extends Layer(LayerConfig.Extract())

  private val enabled = new DynamicVariable(false)
  private val inDebug = new DynamicVariable(false)
  private val probeCounters = new DynamicVariable[mutable.HashMap[BaseModule, Int]](null)

  private def nextProbeName(prefix: String): String = {
    val mod = chisel3.XSCompatibility.currentModule.get
    val counters = Option(probeCounters.value).getOrElse(mutable.HashMap.empty[BaseModule, Int])
    val idx = counters.getOrElse(mod, 0)
    counters.update(mod, idx + 1)
    s"_${prefix}_$idx"
  }

  /** Scope layer emission to one elaboration, leaving other generators unchanged. */
  def withEnabled[T](value: Boolean)(body: => T): T =
    enabled.withValue(value) {
      probeCounters.withValue(if (value) mutable.HashMap.empty[BaseModule, Int] else null) {
        body
      }
    }

  def isEnabled: Boolean = enabled.value

  /** Expose a read-only observation from a layer, or a local wire when layers are disabled. */
  def expose[T <: Data](gen: => T, target: Layer = DiffTest)(drive: T => Unit): T = {
    if (enabled.value) {
      val port = IO(Output(Probe(gen, target))).suggestName(nextProbeName("layerProbe"))
      inDebug.withValue(target == Debug) {
        layer.block(target) {
          val data = Wire(gen)
          drive(data)
          define(port, ProbeValue(data))
        }
      }
      port
    } else {
      val data = Wire(gen)
      drive(data)
      data
    }
  }

  /** Observe a descendant signal via a read-only probe when layers are enabled, or a bored wire otherwise. */
  def sample[T <: Data](source: T): T = {
    if (enabled.value) BoringUtils.tapAndRead(source)
    else BoringUtils.bore(source)
  }

  /** Export a signal created inside Verification.Debug as a Debug-colored probe so deferred
    * collectors running in child layers (Perf/Log) can tap it without adding design ports. */
  private[utility] def exportIfInDebug[T <: Data](data: T): T = {
    if (enabled.value && inDebug.value && data.litOption.isEmpty && !DataMirror.hasProbeTypeModifier(data)) {
      val wire = WireInit(data)
      val port = IO(Output(Probe(chiselTypeOf(wire), Debug))).suggestName(nextProbeName("debugProbe"))
      define(port, ProbeValue(wire))
      port
    } else {
      data
    }
  }

  def debug(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(true) { layer.block(Debug) { body } }
    else body
  }

  def diff(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(false) { layer.block(DiffTest) { body } }
    else body
  }

  def db(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(false) { layer.block(ChiselDB) { body } }
    else body
  }

  /** Place assertion-only helper state and samples in the built-in Assert layer. */
  def check(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(false) { layer.block(chisel3.layers.Verification.Assert) { body } }
    else body
  }

  def log(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(false) { layer.block(Log) { body } }
    else body
  }

  def perf(body: => Unit): Unit = {
    if (enabled.value) inDebug.withValue(false) { layer.block(Perf) { body } }
    else body
  }

  // A module instantiated inside a layer cannot contain its own layer blocks.
  // Keep its assertions in the enclosing layer instead.
  def elideNestedLayers[T](body: => T): T = if (enabled.value) layer.elideBlocks { body } else body
}
