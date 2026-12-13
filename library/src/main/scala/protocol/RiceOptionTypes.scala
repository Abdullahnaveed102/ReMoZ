/*
 * ReMoZ | protocol | RiceOptionTypes
 *
 * Width calculations shared by the Rice/raw option analyzer and its users.
 * - Methods: requireParameters, countBits, splitParameterBits.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Width calculations shared by the Rice/raw option analyzer and its users. */
object RiceRawBlockOptionCostWidths {
  def requireParameters(
      sampleBits: Int,
      maxBlockSamples: Int,
      maxSplitK: Int,
      optionIdBits: Int
  ): Unit = {
    require(sampleBits >= 2 && sampleBits <= 32,
      "Rice/raw option analysis supports code widths 2 through 32")
    require(maxBlockSamples >= 1 && maxBlockSamples <= 4096,
      "Rice/raw option block capacity must be in [1, 4096]")
    require(maxSplitK >= 0 && maxSplitK < sampleBits,
      "Rice/raw maximum split parameter must be in [0, sampleBits)")
    require(optionIdBits >= 1 && optionIdBits <= 8,
      "Rice/raw option identifier width must be in [1, 8]")

    val maximum = BigInt(optionIdBits) + BigInt(sampleBits) +
      BigInt(maxBlockSamples - 1) * (BigInt(1) << sampleBits)
    require(maximum.bitLength <= 64,
      "Rice/raw maximum bit cost must fit UInt64")
  }

  def countBits(maxBlockSamples: Int): Int =
    math.max(1, log2Ceil(maxBlockSamples + 1))

  def splitParameterBits(maxSplitK: Int): Int =
    math.max(1, log2Ceil(maxSplitK + 1))

  def costBits(
      sampleBits: Int,
      maxBlockSamples: Int,
      optionIdBits: Int
  ): Int = {
    val maximum = BigInt(optionIdBits) + BigInt(sampleBits) +
      BigInt(maxBlockSamples - 1) * (BigInt(1) << sampleBits)
    math.max(1, maximum.bitLength)
  }
}

/**
  * Exact result for one reference-plus-mapped-residual coding block.
  *
  * `selectedK` is canonical zero when raw mode wins.  Counts include the
  * uncoded reference in `sampleCount` and exclude it from `mappedCount`.
  * Every cost includes the common option identifier and reference fields.
  */
final class RiceRawBlockOptionCostResult(
    val sampleBits: Int,
    val maxBlockSamples: Int,
    val maxSplitK: Int,
    val optionIdBits: Int
) extends Bundle {
  RiceRawBlockOptionCostWidths.requireParameters(
    sampleBits, maxBlockSamples, maxSplitK, optionIdBits)

  private val CountBits =
    RiceRawBlockOptionCostWidths.countBits(maxBlockSamples)
  private val SplitParameterBits =
    RiceRawBlockOptionCostWidths.splitParameterBits(maxSplitK)
  private val CostBits = RiceRawBlockOptionCostWidths.costBits(
    sampleBits, maxBlockSamples, optionIdBits)

  val sampleCount = UInt(CountBits.W)
  val mappedCount = UInt(CountBits.W)
  val rawBits = UInt(CostBits.W)
  val bestSplitBits = UInt(CostBits.W)
  val selectedBits = UInt(CostBits.W)
  val selectedRaw = Bool()
  val selectedK = UInt(SplitParameterBits.W)
}
