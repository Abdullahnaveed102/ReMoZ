/*
 * ReMoZ | protocol | Sz3TraversalTypes
 *
 * Predictor formula selected for one reference-order SZ3 interpolation visit.
 * - Definitions: Sz3InterpolationKind, Sz3InterpolationConfig, Sz3InterpolationVisit.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Predictor formula selected for one reference-order SZ3 interpolation visit. */
object Sz3InterpolationKind extends ChiselEnum {
  val Zero, Linear, CopyLeft, LinearExtrapolate = Value
}

/** Frame-scoped command for the anchor-free one-dimensional SZ3 traversal. */
class Sz3InterpolationConfig(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val frameId     = UInt(16.W)
  val sampleCount = UInt(log2Ceil(maxSamples + 1).W)
}

/**
  * One sample visit in the exact order used by the local SZ3 interpolation
  * reference. Index fields address a bounded reconstructed-value store.
  */
class Sz3InterpolationVisit(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  private val addressBits = log2Ceil(maxSamples)
  private val countBits   = log2Ceil(maxSamples + 1)
  private val levelBits   = math.max(1, log2Ceil(log2Ceil(maxSamples) + 1))

  val frameId      = UInt(16.W)
  val visitOrdinal = UInt(countBits.W)
  val currentIndex = UInt(addressBits.W)
  val firstIndex   = UInt(addressBits.W)
  val secondIndex  = UInt(addressBits.W)
  val kind         = Sz3InterpolationKind()
  val level        = UInt(levelBits.W)
  val stride       = UInt(countBits.W)
  val frameStart   = Bool()
  val frameEnd     = Bool()
}

/**
  * Buffer configuration shared by compressor preload and decoder reconstruction.
  *
  * A compressor sets `preloadSource`; a decoder starts with an empty validity
  * map and writes every sample in scheduler order.
  */
class Sz3ReconstructedBufferConfig(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val frameId       = UInt(16.W)
  val sampleCount   = UInt(log2Ceil(maxSamples + 1).W)
  val preloadSource = Bool()
}

/** Operands read atomically for one interpolation visit. */
class Sz3InterpolationOperands(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val visit         = new Sz3InterpolationVisit(maxSamples)
  val originalValue = UInt(Sz3IntConstants.SampleBits.W)
  val firstValue    = UInt(Sz3IntConstants.SampleBits.W)
  val secondValue   = UInt(Sz3IntConstants.SampleBits.W)
}

/** Reconstructed value that completes one outstanding interpolation visit. */
class Sz3ReconstructedWrite(val maxSamples: Int) extends Bundle {
  require(maxSamples >= 2 && maxSamples <= 4096)

  val frameId     = UInt(16.W)
  val sampleIndex = UInt(log2Ceil(maxSamples).W)
  val value       = UInt(Sz3IntConstants.SampleBits.W)
  val frameStart  = Bool()
  val frameEnd    = Bool()
}
