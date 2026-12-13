/*
 * ReMoZ | protocol | BlockTypes
 *
 * Runtime block size and frame identity consumed by BlockScheduler.
 * - Definitions: BlockConfig, BlockSample, SampleBlock.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Runtime block size and frame identity consumed by BlockScheduler. */
class BlockConfig(val maxBlockSize: Int) extends Bundle {
  require(maxBlockSize >= 1, "BlockConfig maxBlockSize must be positive")

  val frameId   = UInt(16.W)
  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
}

/**
  * Scalar sample annotated with frame and block boundaries.
  *
  * This is the streaming boundary between a frame-level input adapter and
  * block-local modules. The scheduler derives block markers and a monotonic
  * block index; downstream modules must not reconstruct them from timing.
  */
class BlockSample(val sampleBits: Int) extends Bundle {
  require(sampleBits >= 1, "BlockSample sampleBits must be positive")

  val sample     = UInt(sampleBits.W)
  val frameId    = UInt(16.W)
  val blockIndex = UInt(32.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
  val blockStart = Bool()
  val blockEnd   = Bool()
}

/** A block and its valid sample count travel together. */
class SampleBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && sampleBits >= 1)

  val tag     = new BlockTag
  val samples = Vec(maxBlockSize, UInt(sampleBits.W))
}

/** Complete sample block augmented with exact minimum and maximum values. */
class MinMaxBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && sampleBits >= 1)

  val tag     = new BlockTag
  val samples = Vec(maxBlockSize, UInt(sampleBits.W))
  val min     = UInt(sampleBits.W)
  val max     = UInt(sampleBits.W)
}

/**
  * Complete block after range and fixed-width analysis.
  *
  * `range` is the unsigned distance from minimum to maximum even when samples
  * use signed ordering. A constant block has range and bitWidth equal to zero.
  */
class AnalyzedBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && sampleBits >= 1)

  val tag      = new BlockTag
  val samples  = Vec(maxBlockSize, UInt(sampleBits.W))
  val min      = UInt(sampleBits.W)
  val max      = UInt(sampleBits.W)
  val range    = UInt(sampleBits.W)
  val bitWidth = UInt(log2Ceil(sampleBits + 1).W)
  val constant = Bool()
}

/**
  * Base-relative nonnegative integer codes ready for fixed-width packing.
  *
  * The physical record is shared by exact minimum offsets and rounded
  * quantization indices. Module manifests distinguish those two meanings so a
  * graph cannot accidentally pair a quantizer with the exact offset inverse.
  */
class OffsetBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && sampleBits >= 1)

  val tag      = new BlockTag
  val base     = UInt(sampleBits.W)
  val bitWidth = UInt(log2Ceil(sampleBits + 1).W)
  val offsets  = Vec(maxBlockSize, UInt(sampleBits.W))
}

/**
  * One complete LSB-first fixed-width block payload and its inverse metadata.
  *
  * The payload is intentionally a bounded internal record. A later serializer
  * decides where the tag, base, bit width, and payload bytes appear in an
  * external format.
  */
class PackedBlock(val maxBlockSize: Int, val sampleBits: Int) extends Bundle {
  require(maxBlockSize >= 1 && sampleBits >= 1)

  private val maxPayloadBits  = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8

  val tag      = new BlockTag
  val base     = UInt(sampleBits.W)
  val bitWidth = UInt(log2Ceil(sampleBits + 1).W)
  val nBits    = UInt(log2Ceil(maxPayloadBits + 1).W)
  val nBytes   = UInt(log2Ceil(maxPayloadBytes + 1).W)
  val payload  = UInt(maxPayloadBits.W)
}
