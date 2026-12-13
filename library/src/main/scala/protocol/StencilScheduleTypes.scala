/*
 * ReMoZ | protocol | StencilScheduleTypes
 *
 * One entry in an elaboration-fixed addressed stencil traversal.
 * - Definitions: StencilScheduleBeat.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** One entry in an elaboration-fixed addressed stencil traversal. */
final class StencilScheduleBeat(
    val scheduleLength: Int,
    val addressSpaceSize: Int,
    val levelCount: Int,
    val maxOperands: Int,
    val kernelTagBits: Int) extends Bundle {
  require(scheduleLength >= 2)
  require(addressSpaceSize >= 2)
  require(levelCount >= 1)
  require(maxOperands >= 1)
  require(kernelTagBits >= 1)

  private val positionBits = math.max(1, log2Ceil(scheduleLength))
  private val addressBits = math.max(1, log2Ceil(addressSpaceSize))
  private val levelBits = math.max(1, log2Ceil(levelCount))
  private val operandCountBits = math.max(1, log2Ceil(maxOperands + 1))

  val frameId = UInt(16.W)
  val schedulePosition = UInt(positionBits.W)
  val address = UInt(addressBits.W)
  val level = UInt(levelBits.W)
  val kernelTag = UInt(kernelTagBits.W)
  val operandCount = UInt(operandCountBits.W)
  val operandAddresses = Vec(maxOperands, UInt(addressBits.W))
  val frameStart = Bool()
  val frameEnd = Bool()
}
