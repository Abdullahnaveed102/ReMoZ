/*
 * ReMoZ | protocol | SzpTypes
 *
 * Constants shared by the project-local SZp integer format and arithmetic path.
 * - Definitions: SzpConstants, SzpRationalConfig, SzpCodecConfig.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Constants shared by the project-local SZp integer format and arithmetic path. */
object SzpConstants {
  val HeaderBytes: Int = 14
  val QuantizedBits: Int = 32
  val DeltaBits: Int = 33
  val MagnitudeBits: Int = 32
}

/** Exact positive rational error bound used by the SZp arithmetic pair. */
class SzpRationalConfig extends Bundle {
  val frameId  = UInt(16.W)
  val errNumer = UInt(32.W)
  val errDenom = UInt(32.W)
}

/** Complete command for the bounded SZp simple integer codec. */
class SzpCodecConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frame     = new FrameCommand
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errNumer  = UInt(32.W)
  val errDenom  = UInt(32.W)
}

/** Runtime delta-block size and frame identity. */
class SzpBlockConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frameId   = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/** One signed prediction delta represented canonically as sign plus magnitude. */
class SzpSignMagnitudeBeat extends Bundle {
  val sign       = Bool()
  val magnitude  = UInt(SzpConstants.MagnitudeBits.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** A bounded complete block of SZp delta signs and magnitudes. */
class SzpSignMagnitudeBlock(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val tag        = new BlockTag
  val signs      = Vec(maxBlockSize, Bool())
  val magnitudes = Vec(maxBlockSize, UInt(SzpConstants.MagnitudeBits.W))
}

/** A sign/magnitude block augmented with its maximum-derived fixed width. */
class SzpAnalyzedBlock(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  val tag        = new BlockTag
  val signs      = Vec(maxBlockSize, Bool())
  val magnitudes = Vec(maxBlockSize, UInt(SzpConstants.MagnitudeBits.W))
  val bitWidth   = UInt(log2Ceil(SzpConstants.MagnitudeBits + 1).W)
}

/** An analyzed block after canonical MSB-first sign-bit packing. */
class SzpSignedBlock(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  private val maxSignBytes = (maxBlockSize + 7) / 8

  val tag        = new BlockTag
  val magnitudes = Vec(maxBlockSize, UInt(SzpConstants.MagnitudeBits.W))
  val bitWidth   = UInt(log2Ceil(SzpConstants.MagnitudeBits + 1).W)
  val signBytes  = UInt(log2Ceil(maxSignBytes + 1).W)
  val signPayload = UInt((maxSignBytes * 8).W)
}

/** Complete bounded SZp block record ready for byte serialization. */
class SzpPackedBlock(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1)

  private val maxSignBytes = (maxBlockSize + 7) / 8
  private val maxMagnitudeBytes = maxBlockSize * 4

  val tag              = new BlockTag
  val bitWidth         = UInt(log2Ceil(SzpConstants.MagnitudeBits + 1).W)
  val signBytes        = UInt(log2Ceil(maxSignBytes + 1).W)
  val signPayload      = UInt((maxSignBytes * 8).W)
  val magnitudeBytes   = UInt(log2Ceil(maxMagnitudeBytes + 1).W)
  val magnitudePayload = UInt((maxMagnitudeBytes * 8).W)
}

/** Validated fields recovered from the 14-byte project-local SZp header. */
class SzpDecodedHeader(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val elementBits = UInt(7.W)
  val blockSize   = UInt(log2Ceil(maxBlockSize + 1).W)
  val errNumer    = UInt(32.W)
  val errDenom    = UInt(32.W)
  val firstQuant  = UInt(32.W)
}

/** External count needed to validate an SZp header, which does not store it. */
class SzpHeaderParseConfig extends Bundle {
  val frameId         = UInt(16.W)
  val sourceItemCount = UInt(64.W)
}

/** Frame and block accounting supplied to the SZp body parser. */
class SzpBlockParseConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val frameId         = UInt(16.W)
  val sourceItemCount = UInt(64.W)
  val blockSize       = UInt(log2Ceil(maxBlockSize + 1).W)
}
