/*
 * ReMoZ | protocol | Sz3StreamTypes
 *
 * One dense SZ3 quantization-index symbol.
 * - Definitions: Sz3QuantizationIndex, Sz3UnpredictableValue, Sz3ReconstructedFeedback.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * One dense SZ3 quantization-index symbol.
  *
  * Every interpolation visit produces exactly one symbol. Index zero means the
  * inverse must consume the next entry from the sparse unpredictable stream.
  */
class Sz3QuantizationIndex extends Bundle {
  val quantIndex = UInt(Sz3IntConstants.QuantIndexBits.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * One sparse raw value associated with an index-zero symbol.
  *
  * The local format stores an explicit unpredictable-value count, so sparse
  * entries do not carry misleading frame markers of their own.
  */
class Sz3UnpredictableValue extends Bundle {
  val value = UInt(Sz3IntConstants.SampleBits.W)
}

/**
  * Reconstructed value returned by the forward quantizer.
  *
  * A later traversal adapter pairs this ordered value with the one outstanding
  * scheduler visit and converts it to a capacity-specific buffer write.
  */
class Sz3ReconstructedFeedback extends Bundle {
  val value      = UInt(Sz3IntConstants.SampleBits.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}
