package utility

import scala.util.DynamicVariable

import chisel3.layer
import chisel3.layer.{Layer, LayerConfig}

object VerificationLayers {
  private implicit val parent: Layer = chisel3.layers.Verification
  object DiffTest extends Layer(LayerConfig.Extract())
  object ChiselDB extends Layer(LayerConfig.Extract())

  private val enabled = new DynamicVariable(false)

  /** Scope layer emission to one elaboration, leaving other generators unchanged. */
  def withEnabled[T](value: Boolean)(body: => T): T = enabled.withValue(value)(body)

  def diff(body: => Unit): Unit = if (enabled.value) layer.block(DiffTest) { body } else body
  def db(body: => Unit): Unit = if (enabled.value) layer.block(ChiselDB) { body } else body

  // A module instantiated inside a layer cannot contain its own layer blocks.
  // Keep its assertions in the enclosing layer instead.
  def elideNestedLayers[T](body: => T): T = if (enabled.value) layer.elideBlocks { body } else body
}
