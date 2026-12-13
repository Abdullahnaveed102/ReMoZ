/*
 * ReMoZ | protocol | ZfpTypes
 *
 * One padded four-sample block in zfp's signed int32 spatial domain.
 * - Definitions: ZfpInt32SpatialBlock, ZfpInt32LiftedBlock, ZfpInt32MappedBlock.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * One padded four-sample block in zfp's signed int32 spatial domain.
  *
  * `tag.itemCount` records the number of real samples (one through four);
  * `values` always has four lanes because the reversible 1D transform is fixed
  * at four.  Keeping this type separate from the lifted coefficient type makes
  * an accidental double transform a compile-time wiring error.
  */
class ZfpInt32SpatialBlock extends Bundle {
  val tag    = new BlockTag
  val values = Vec(4, UInt(32.W))
}

/**
  * One four-coefficient block after zfp's reversible Lorenzo/Pascal lift.
  *
  * Coefficients carry raw 32-bit two's-complement bit patterns.  Every lifting
  * operation wraps modulo 2^32, matching the reference C implementation's
  * explicit uint32 arithmetic.
  */
class ZfpInt32LiftedBlock extends Bundle {
  val tag          = new BlockTag
  val coefficients = Vec(4, UInt(32.W))
}

/**
  * Four lifted coefficients after zfp's identity-order negabinary mapping.
  *
  * Values are unsigned coding words, not two's-complement samples. Keeping this
  * carrier distinct prevents a transform or signed arithmetic stage consuming it.
  */
class ZfpInt32MappedBlock extends Bundle {
  val tag          = new BlockTag
  val coefficients = Vec(4, UInt(32.W))
}

/**
  * Mapped coefficients plus the reversible number of encoded bit planes.
  *
  * `precision` is in 1..32 and equals 32 minus the trailing-zero count of the
  * coefficient OR; the all-zero block is deliberately promoted to precision one.
  */
class ZfpInt32PrecisionBlock extends Bundle {
  val tag          = new BlockTag
  val coefficients = Vec(4, UInt(32.W))
  val precision    = UInt(6.W)
}

/**
  * Mapped coefficients carrying zfp's physical five-bit precision prefix.
  *
  * `precisionCode` is exactly `precision - 1`. The following bit-plane module
  * will consume this bounded record before a stream writer serializes its fields.
  */
class ZfpInt32PrefixedBlock extends Bundle {
  val tag           = new BlockTag
  val coefficients  = Vec(4, UInt(32.W))
  val precisionCode = UInt(5.W)
}

/** Physical bounds of the reversible four-lane int32 embedded payload. */
object ZfpInt32EmbeddedFormat {
  val MaxPayloadBits = 131
  val PayloadBitCountBits = 8
}

/**
  * One precision-prefixed block after zfp embedded bit-plane coding.
  *
  * The prefix remains a separate five-bit field; `payload(0)` is the first
  * LSB-first payload bit that the later stream reservoir must write.
  * `payloadBitCount` is in 1..131 and prevents unused high storage bits from
  * becoming format data. The 131-bit bound is exact for four int32 lanes.
  */
class ZfpInt32EmbeddedBlock extends Bundle {
  import ZfpInt32EmbeddedFormat._

  val tag             = new BlockTag
  val precisionCode   = UInt(5.W)
  val payload         = UInt(MaxPayloadBits.W)
  val payloadBitCount = UInt(PayloadBitCountBits.W)
}

/**
  * External extent required to parse contiguous zfp embedded records.
  *
  * Record payload lengths are implicit in the embedded code, so a physical
  * stream cannot infer its block count from terminal zero padding. The later
  * zfp header parser supplies this exact nonzero source count.
  */
class ZfpInt32EmbeddedStreamConfig extends Bundle {
  val frameId         = UInt(16.W)
  val sourceItemCount = UInt(64.W)
}
