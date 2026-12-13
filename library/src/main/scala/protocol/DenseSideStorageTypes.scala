/*
 * ReMoZ | protocol | DenseSideStorageTypes
 *
 * Frame configuration for a generic dense stream with an ordered side stream.
 * - Definitions: DenseSideFrameConfig, DenseSideDenseBeat, DenseSideValue.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/**
  * Frame configuration for a generic dense stream with an ordered side stream.
  *
  * `metadata` is intentionally opaque to storage. A family adapter can preserve
  * an error bound, mode word, or other frame-scoped value without teaching the
  * storage implementation about a compressor.
  */
class DenseSideFrameConfig(
    val maxDenseItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Bundle {
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  val frameId    = UInt(frameIdBits.W)
  val denseCount = UInt(log2Ceil(maxDenseItems + 1).W)
  val metadata   = UInt(metadataBits.W)
}

/** One dense symbol and whether reconstruction consumes one ordered side value. */
class DenseSideDenseBeat(val dataBits: Int) extends Bundle {
  require(dataBits >= 1)

  val data       = UInt(dataBits.W)
  val needsSide  = Bool()
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** One value in the ordered side stream. */
class DenseSideValue(val dataBits: Int) extends Bundle {
  require(dataBits >= 1)

  val data = UInt(dataBits.W)
}

/**
  * One atomic dense symbol plus its optional ordered side value.
  *
  * This is the semantic boundary before a compressor separates the always-
  * present dense stream from a sparse side stream, and after an inverse path
  * joins those streams again. `sideData` must be zero when `needsSide` is
  * false; keeping that representation canonical makes malformed input
  * detectable without assigning family-specific meaning to the dense code.
  */
class DenseSideAtom(val denseBits: Int, val sideBits: Int) extends Bundle {
  require(denseBits >= 1)
  require(sideBits >= 1)

  val denseData  = UInt(denseBits.W)
  val needsSide  = Bool()
  val sideData   = UInt(sideBits.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/**
  * Canonical bounded storage record shared by writer and reader modules.
  *
  * Unused vector entries are required to be zero. The side count must equal the
  * number of valid dense entries whose `needsSide` bit is set.
  */
class DenseSideStoredFrame(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Bundle {
  require(denseBits >= 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1,
    "maxSideItems exceeds the safe +1 counter range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  val frameId        = UInt(frameIdBits.W)
  val denseCount     = UInt(log2Ceil(maxDenseItems + 1).W)
  val sideCount      = UInt(log2Ceil(maxSideItems + 1).W)
  val metadata       = UInt(metadataBits.W)
  val denseData      = Vec(maxDenseItems, UInt(denseBits.W))
  val denseNeedsSide = Vec(maxDenseItems, Bool())
  val sideData       = Vec(maxSideItems, UInt(sideBits.W))
}

/**
  * Compact fixed-width representation of a canonical dense/side frame.
  *
  * Dense item zero occupies the least-significant `denseBits` of
  * `densePayload`; bit zero of `denseNeedsSide` belongs to the same item.
  * Unused payload fields, bitmap bits, and side entries must be zero. This is
  * an internal reusable record: a compressor format still decides how these
  * fields are serialized into bytes.
  */
class FixedWidthDenseSideStoredFrame(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Bundle {
  require(denseBits >= 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1,
    "maxSideItems exceeds the safe +1 counter range")
  require(BigInt(maxDenseItems) * BigInt(denseBits) <= Int.MaxValue,
    "dense payload width exceeds the supported Int range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  val frameId        = UInt(frameIdBits.W)
  val denseCount     = UInt(log2Ceil(maxDenseItems + 1).W)
  val sideCount      = UInt(log2Ceil(maxSideItems + 1).W)
  val metadata       = UInt(metadataBits.W)
  val densePayload   = UInt((maxDenseItems * denseBits).W)
  val denseNeedsSide = UInt(maxDenseItems.W)
  val sideData       = Vec(maxSideItems, UInt(sideBits.W))
}

/** Metadata released before a stored frame is replayed. */
class DenseSideFrameMetadata(
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Bundle {
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1,
    "maxSideItems exceeds the safe +1 counter range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  val frameId    = UInt(frameIdBits.W)
  val denseCount = UInt(log2Ceil(maxDenseItems + 1).W)
  val sideCount  = UInt(log2Ceil(maxSideItems + 1).W)
  val metadata   = UInt(metadataBits.W)
}
