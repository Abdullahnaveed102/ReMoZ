/*
 * ReMoZ | protocol | Sz3Types
 *
 * Constants for the first deliberately bounded SZ3 integer arithmetic slice.
 * - Definitions: Sz3IntConstants, Sz3IntQuantizerConfig, Sz3PredictionSample.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Constants for the first deliberately bounded SZ3 integer arithmetic slice.
  *
  * The local software reference uses 65,536 quantization bins and therefore a
  * radius of 32,768. Index zero is reserved for an unpredictable raw value;
  * all nonzero indices reconstruct a signed displacement around the radius.
  */
object Sz3IntConstants {
  val SampleBits: Int     = 32
  val QuantIndexBits: Int = 16
  val QuantRadius: Int    = 32768
}

/** Frame-scoped positive integer absolute-error bound for the first SZ3 mode. */
class Sz3IntQuantizerConfig extends Bundle {
  val frameId       = UInt(16.W)
  val absErrorBound = UInt(32.W)
}

/**
  * One original sample paired with the interpolation prediction computed from
  * already reconstructed neighbours.
  */
class Sz3PredictionSample extends Bundle {
  val originalValue  = UInt(Sz3IntConstants.SampleBits.W)
  val predictedValue = UInt(Sz3IntConstants.SampleBits.W)
  val frameStart     = Bool()
  val frameEnd       = Bool()
}

/**
  * Atomic forward-quantizer result.
  *
  * `quantIndex == 0` and `unpredictable == true` identify a raw side-stream
  * value. Otherwise `unpredictableValue` is canonical zero. The reconstructed
  * value is fed back to the interpolation buffer immediately.
  */
class Sz3QuantizedSample extends Bundle {
  val quantIndex        = UInt(Sz3IntConstants.QuantIndexBits.W)
  val reconstructedValue = UInt(Sz3IntConstants.SampleBits.W)
  val unpredictable     = Bool()
  val unpredictableValue = UInt(Sz3IntConstants.SampleBits.W)
  val frameStart        = Bool()
  val frameEnd          = Bool()
}

/**
  * Decoder-side inputs after a quantization index has been joined with the
  * next raw side-stream value when that index is zero.
  */
class Sz3RecoverySample extends Bundle {
  val quantIndex        = UInt(Sz3IntConstants.QuantIndexBits.W)
  val predictedValue    = UInt(Sz3IntConstants.SampleBits.W)
  val unpredictableValue = UInt(Sz3IntConstants.SampleBits.W)
  val frameStart        = Bool()
  val frameEnd          = Bool()
}
