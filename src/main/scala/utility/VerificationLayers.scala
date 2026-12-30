package utility

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.DynamicVariable

import chisel3.{Data, IO, Module, Output, Wire, WireInit, chiselTypeOf, layer}
import chisel3.experimental.{BaseModule, SourceInfo}
import chisel3.layer.{Layer, LayerConfig}
import chisel3.probe.{Probe, ProbeValue, define, read}
import chisel3.reflect.DataMirror
import chisel3.util.experimental.BoringUtils

object VerificationLayers {
  // Shared parent layer under Chisel's `Verification` so debug state consumed by multiple child
  // layers lives once in `Debug`, while single-layer logic stays isolated in its own child layer.
  // Chisel's `Layer` exposes `implicit val thiz: Layer = this`, so nested child objects inherit
  // `Debug` as their parent automatically with no extra implicit parent val needed.
  object Debug extends Layer(LayerConfig.Extract())(chisel3.layers.Verification, implicitly) {
    object DiffTest extends Layer(LayerConfig.Extract())
    object ChiselDB extends Layer(LayerConfig.Extract())
    object Log extends Layer(LayerConfig.Extract())
    object Perf extends Layer(LayerConfig.Extract())
  }
  // Short top-level aliases so callers can write `VerificationLayers.DiffTest` instead of `VerificationLayers.Debug.DiffTest`.
  val DiffTest: Layer = Debug.DiffTest
  val ChiselDB: Layer = Debug.ChiselDB
  val Log: Layer = Debug.Log
  val Perf: Layer = Debug.Perf

  /** Required 1-to-1 key for hierarchy-agnostic read-only probes tapped by an enclosing ancestor.
    * `withEnabled` fails elaboration if any exposed `ProbeKey` is left untapped. */
  class ProbeKey[T <: Data] {
    def name: String = getClass.getSimpleName.stripSuffix("$")
    override def toString: String = name
  }

  private final case class ProbeEntry(owner: BaseModule, data: Data, var tapped: Boolean = false)
  private type ProbeRegistry = mutable.HashMap[ProbeKey[_], mutable.ListBuffer[ProbeEntry]]

  private val enabled = new DynamicVariable(false)
  private val activeLayer = new DynamicVariable[Option[(BaseModule, Layer)]](None)
  private val eliding = new DynamicVariable(false)
  private val probeCounters = new DynamicVariable[mutable.HashMap[BaseModule, Int]](null)
  private val probeRegistry = new DynamicVariable[ProbeRegistry](null)

  // Generate deterministic per-module `_layerProbe_0/1/...` names to avoid colliding with user `port` signals.
  private def newProbePort[T <: Data](gen: => T, target: Layer): T = {
    val mod = chisel3.XSCompatibility.currentModule.get
    val counters = Option(probeCounters.value).getOrElse(mutable.HashMap.empty[BaseModule, Int])
    val idx = counters.getOrElse(mod, 0)
    counters.update(mod, idx + 1)
    IO(Output(Probe(gen, target))).suggestName(s"_layerProbe_$idx")
  }

  // Walk parent links so ancestor `tap(key)` matches only probes within its own subtree (multi-core safe).
  @tailrec
  private def isDescendantOrSelf(mod: BaseModule, ancestor: BaseModule): Boolean =
    if (mod eq ancestor) true
    else chisel3.XSCompatibility.parentModule(mod) match {
      case Some(parent) => isDescendantOrSelf(parent, ancestor)
      case None         => false
    }

  // Fetch the active Chisel module or fail fast when a keyed API is called outside elaboration.
  private def currentModuleOrThrow(op: String, key: ProbeKey[_]): BaseModule =
    chisel3.XSCompatibility.currentModule.getOrElse {
      throw new IllegalStateException(s"VerificationLayers.$op(${key.name}) requires an active Chisel module")
    }

  // Shared executor for all layer blocks: tracks `(currentModule, target)` for `exportIfInLayer`
  // and preserves the outer layer context when already inside an elided block.
  private def inLayerBlock(target: Layer, elide: Boolean)(body: => Unit): Unit =
    if (!enabled.value || eliding.value) body
    else {
      val cur = chisel3.XSCompatibility.currentModule.map((_, target))
      activeLayer.withValue(cur) {
        layer.block(target) {
          if (elide) eliding.withValue(true) { layer.elideBlocks { body } } else body
        }
      }
    }

  /** Scope layer emission to one elaboration and verify every required `ProbeKey` is tapped. */
  def withEnabled[T](value: Boolean)(body: => T): T =
    enabled.withValue(value) {
      probeCounters.withValue(if (value) mutable.HashMap.empty[BaseModule, Int] else null) {
        val registry: ProbeRegistry = mutable.HashMap.empty
        probeRegistry.withValue(registry) {
          val res = body
          val untapped = registry.iterator.flatMap { case (key, entries) =>
            entries.filterNot(_.tapped).map(e => s"${key.name} (in ${e.owner.desiredName})")
          }.toSeq
          require(
            untapped.isEmpty,
            s"VerificationLayers: required ProbeKey(s) exposed but never tapped by an ancestor: ${untapped.mkString(", ")}",
          )
          res
        }
      }
    }

  def isEnabled: Boolean = enabled.value

  /** Expose a read-only observation from `target`, or a local wire when layers are disabled. */
  def expose[T <: Data](gen: => T, target: Layer)(drive: T => Unit): T = {
    if (enabled.value) {
      val port = newProbePort(gen, target)
      inLayerBlock(target, elide = true) {
        val data = Wire(gen)
        drive(data)
        define(port, ProbeValue(data))
      }
      port
    } else {
      val data = Wire(gen)
      drive(data)
      data
    }
  }

  /** Expose a read-only observation from `target` under `key` for ancestor tapping. */
  def expose[T <: Data](key: ProbeKey[T], gen: => T, target: Layer)(drive: T => Unit): T =
    expose(key, expose(gen, target)(drive))

  /** Expose an existing signal or probe under `key` for ancestor tapping. */
  def expose[T <: Data](key: ProbeKey[T], source: T): T = {
    val exported = exportIfInLayer(source)
    Option(probeRegistry.value).foreach { reg =>
      val owner = currentModuleOrThrow("expose", key)
      reg.getOrElseUpdate(key, mutable.ListBuffer.empty) += ProbeEntry(owner, exported)
    }
    exported
  }

  /** Tap a signal via a read-only probe when layers are enabled, or a bored wire otherwise. */
  def tap[T <: Data](source: T): T = {
    if (enabled.value) {
      if (DataMirror.isVisible(source)) {
        if (DataMirror.hasProbeTypeModifier(source)) read(source) else source
      } else {
        BoringUtils.tapAndRead(source)
      }
    } else if (DataMirror.isVisible(source)) {
      source
    } else {
      BoringUtils.bore(source)
    }
  }

  private def collectEntries[T <: Data](op: String, key: ProbeKey[T]): (BaseModule, Seq[ProbeEntry]) = {
    val caller = currentModuleOrThrow(op, key)
    val entries = Option(probeRegistry.value)
      .flatMap(_.get(key))
      .map(_.filter(e => isDescendantOrSelf(e.owner, caller)).toSeq)
      .getOrElse(Seq.empty)
    (caller, entries)
  }

  /** Tap the unique required probe exposed under `key` within the current module's subtree. */
  def tap[T <: Data](key: ProbeKey[T]): T = {
    val (caller, entries) = collectEntries("tap", key)
    require(
      entries.size == 1,
      s"VerificationLayers.tap(${key.name}) expected 1 probe under ${caller.desiredName}, found ${entries.size}",
    )
    val entry = entries.head
    entry.tapped = true
    tap(entry.data.asInstanceOf[T])
  }

  /** Tap all required probes exposed under `key` within the current module's subtree, in exposure order. */
  def tapAll[T <: Data](key: ProbeKey[T]): Seq[T] = {
    val (caller, entries) = collectEntries("tapAll", key)
    require(
      entries.nonEmpty,
      s"VerificationLayers.tapAll(${key.name}) expected at least 1 probe under ${caller.desiredName}, found 0",
    )
    entries.foreach(_.tapped = true)
    entries.map(e => tap(e.data.asInstanceOf[T]))
  }

  /** Export a local signal created directly inside the current module's active layer block as a
    * layer-colored probe port (lowered via bind/XMR, not a real RTL port), so top-level endpoints
    * in the same or child layers can tap it across modules during deferred collection. */
  private[utility] def exportIfInLayer[T <: Data](data: T): T = {
    if (enabled.value && data.litOption.isEmpty && !DataMirror.hasProbeTypeModifier(data)) {
      activeLayer.value match {
        case Some((mod, target)) if chisel3.XSCompatibility.currentModule.contains(mod) =>
          val wire = WireInit(data)
          val port = newProbePort(chiselTypeOf(wire), target)
          define(port, ProbeValue(wire))
          port
        case _ =>
          data
      }
    } else {
      data
    }
  }

  /** Shared parent layer for debug state consumed by multiple child layers (`DiffTest`/`ChiselDB`/`Log`/`Perf`). */
  def debug(body: => Unit): Unit = inLayerBlock(Debug, elide = false)(body)

  def diff(body: => Unit): Unit = inLayerBlock(DiffTest, elide = true)(body)

  def db(body: => Unit): Unit = inLayerBlock(ChiselDB, elide = true)(body)

  /** Place assertion-only helper state and taps in the built-in Assert layer. */
  def assertion(body: => Unit): Unit = inLayerBlock(chisel3.layers.Verification.Assert, elide = true)(body)

  def log(body: => Unit): Unit = inLayerBlock(Log, elide = true)(body)

  def perf(body: => Unit): Unit = inLayerBlock(Perf, elide = true)(body)

  /** Instantiate a helper module inside a `debug` block whose body contains nested layer blocks.
    * Leaf layers (`diff`/`db`/`assertion`/`log`/`perf`) and `expose` elide nested blocks automatically. */
  def module[T <: BaseModule](bc: => T)(implicit sourceInfo: SourceInfo): T =
    if (enabled.value) eliding.withValue(true) { layer.elideBlocks { Module(bc) } } else Module(bc)
}
