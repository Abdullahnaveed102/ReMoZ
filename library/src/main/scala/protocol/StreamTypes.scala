/*
 * ReMoZ | protocol | StreamTypes
 *
 * Version constants for the first modular streaming contract.
 * - Definitions: ProtocolVersion, StreamStatus, FrameCommand.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Version constants for the first modular streaming contract. */
object ProtocolVersion {
  val current: Int = 1
}

/** Terminal status returned by an independently commanded frame module. */
object StreamStatus extends ChiselEnum {
  val Success,
      UnsupportedConfig,
      ProtocolViolation,
      ArithmeticOverflow,
      CapacityExceeded,
      MalformedStream,
      LengthMismatch,
      InvalidOffset,
      ChecksumMismatch,
      ErrorBoundViolation,
      InternalError = Value
}

/**
  * Configuration common to all independently commanded frame processors.
  *
  * `inputItemCount` describes the module's current input domain. It can be
  * unknown after a variable-rate stage. `sourceItemCount` describes the
  * original uncompressed extent and is carried separately so an inverse path
  * never has to infer it from padding.
  */
class FrameCommand extends Bundle {
  val contractVersion = UInt(8.W)
  val frameId          = UInt(16.W)
  val inputCountKnown  = Bool()
  val inputItemCount   = UInt(64.W)
  val sourceCountKnown = Bool()
  val sourceItemCount  = UInt(64.W)
  val elementBits      = UInt(7.W)
  val signedData       = Bool()
  val flags            = UInt(8.W)
}

/**
  * Completion information for a frame-processing module.
  *
  * Output counts are vectors because a codec may naturally produce multiple
  * streams (for example StreamVByte keys/data or an outlier side stream).
  */
class FrameResult(val outputPorts: Int = 1) extends Bundle {
  require(outputPorts >= 1, "FrameResult needs at least one output port")

  val frameId     = UInt(16.W)
  val status      = StreamStatus()
  val sourceId    = UInt(16.W)
  val inputItems  = UInt(64.W)
  val outputItems = Vec(outputPorts, UInt(64.W))
  val outputBytes = Vec(outputPorts, UInt(64.W))
  val blockCount  = UInt(32.W)
}

/**
  * A byte-domain transfer. Valid bytes occupy contiguous low-order lanes;
  * lane zero is the earliest byte in the stream.
  */
class ByteBeat(val busBytes: Int) extends Bundle {
  require(busBytes >= 1, "ByteBeat busBytes must be positive")

  val data       = UInt((busBytes * 8).W)
  val nBytes     = UInt(log2Ceil(busBytes + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * A lane-oriented sample transfer. Samples are right-justified; logical
  * width and signedness belong to the frame configuration, not each beat.
  */
class SampleBeat(val lanes: Int, val sampleBits: Int) extends Bundle {
  require(lanes >= 1, "SampleBeat lanes must be positive")
  require(sampleBits >= 1, "SampleBeat sampleBits must be positive")

  val samples    = Vec(lanes, UInt(sampleBits.W))
  val nSamples   = UInt(log2Ceil(lanes + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * A lane-oriented algorithmic-code transfer. The module manifest supplies
  * the code semantics (delta, quantization index, mapped integer, and so on).
  */
class CodeBeat(val lanes: Int, val codeBits: Int) extends Bundle {
  require(lanes >= 1, "CodeBeat lanes must be positive")
  require(codeBits >= 1, "CodeBeat codeBits must be positive")

  val codes      = Vec(lanes, UInt(codeBits.W))
  val nCodes     = UInt(log2Ceil(lanes + 1).W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** Common identity fields for block metadata streams. */
class BlockTag extends Bundle {
  val frameId    = UInt(16.W)
  val blockIndex = UInt(32.W)
  val itemCount  = UInt(32.W)
  val lastBlock  = Bool()
}
