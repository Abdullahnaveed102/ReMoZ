/*
 * ReMoZ | protocol | QuantizedSparseMapTypes
 *
 * Frame-scoped absolute-error contract shared by bounded lossy transforms.
 * - Definitions: AbsoluteErrorConfig, QuantizedSparseMapCodecConfig,
 *   QuantizedSparseMapDecodedHeader.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Frame-scoped absolute-error contract shared by bounded lossy transforms. */
class AbsoluteErrorConfig extends Bundle {
  val frameId = UInt(16.W)
  val errorBound = UInt(32.W)
}

/** Complete command for the unsigned `QSM1` integer codec. */
class QuantizedSparseMapCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errorBound = UInt(32.W)
}

/** Validated fields recovered from the self-describing `QSM1` header. */
class QuantizedSparseMapDecodedHeader(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val elementBits = UInt(7.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errorBound = UInt(32.W)
  val sourceItemCount = UInt(64.W)
}

/** Frame metadata supplied to the validating `QSM1` block parser. */
class QuantizedSparseMapBlockParseConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frameId = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errorBound = UInt(32.W)
  val sourceItemCount = UInt(64.W)
}

object QuantizedSparseMapMode {
  val Raw = 0
  val DenseQuantized = 1
  val SparseQuantized = 2
}

/**
  * One selected `QSM1` block before or after byte serialization.
  *
  * Raw mode stores exact source samples in `rawValues`. Quantized modes store
  * LSB-first fixed-width indices in `payload`; dense mode has one index per
  * item, while sparse mode uses `bitmap` and stores only its nonzero indices.
  * The index width applies to the packed payload, not to the raw samples.
  * Use the bitmap to recover omitted zero indices in sparse mode.
  */
class QuantizedSparseMapBlock(val maxBlockSize: Int, val sampleBits: Int)
    extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(Seq(8, 16, 32).contains(sampleBits))

  private val maxPayloadBits = maxBlockSize * sampleBits

  val tag = new BlockTag
  val mode = UInt(2.W)
  val bitWidth = UInt(log2Ceil(sampleBits + 1).W)
  val bitmap = UInt(maxBlockSize.W)
  val valueCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val rawValues = Vec(maxBlockSize, UInt(sampleBits.W))
  val payload = UInt(maxPayloadBits.W)
}
