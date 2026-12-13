/*
 * ReMoZ | protocol | SparseMapTypes
 *
 * Complete command for the lossless SparseMap integer codec.
 * - Definitions: SparseMapCodecConfig, SparseMapDecodedHeader, SparseMapBlockParseConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Complete command for the lossless SparseMap integer codec. */
class SparseMapCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frame = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/** Validated fields recovered from the self-describing `SPM1` header. */
class SparseMapDecodedHeader(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val elementBits = UInt(7.W)
  val signedData = Bool()
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val sourceItemCount = UInt(64.W)
}

/** Frame identity and runtime block bound supplied to the block parser. */
class SparseMapBlockParseConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frameId = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/**
  * A reversible zero-bitmap block independent of its external byte layout.
  *
  * In sparse mode, `bitmap(i)` identifies a nonzero source position and the
  * active prefix of `values` contains those samples in source order. In raw
  * mode the bitmap is zero and the active prefix contains every source sample.
  * Keeping the representation explicit lets other sparse formats reuse the
  * split/join modules without inheriting the `SPM1` container.
  */
class SparseMapBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(sampleBits >= 1)

  val tag = new BlockTag
  val raw = Bool()
  val bitmap = UInt(maxBlockSize.W)
  val valueCount = UInt(log2Ceil(maxBlockSize + 1).W)
  val values = Vec(maxBlockSize, UInt(sampleBits.W))
}
