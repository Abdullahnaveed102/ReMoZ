/*
 * ReMoZ | protocol | HierarchyScheduleTypes
 *
 * Starts one traversal of an elaboration-fixed address/level schedule.
 * - Definitions: IndexLevelScheduleCommand, IndexLevelScheduleBeat.
 */

package modularhwcomp.protocol

import chisel3._
import chisel3.util.log2Ceil

/** Starts one traversal of an elaboration-fixed address/level schedule. */
final class IndexLevelScheduleCommand extends Bundle {
  val frameId = UInt(16.W)
  val reverse = Bool()
}

/**
  * One position in a deterministic hierarchical traversal.
  *
  * `schedulePosition` is the canonical forward-order position even during a
  * reverse traversal. `address` names the external item, while `level` names
  * the hierarchy level that first owns that item. Frame markers describe the
  * transfer order and therefore remain correct in both directions.
  */
final class IndexLevelScheduleBeat(
    val itemCount: Int,
    val levelCount: Int) extends Bundle {
  require(itemCount >= 2, "hierarchy schedule needs at least two items")
  require(levelCount >= 1, "hierarchy schedule needs at least one level")

  private val positionBits = math.max(1, log2Ceil(itemCount))
  private val levelBits = math.max(1, log2Ceil(levelCount))

  val frameId = UInt(16.W)
  val schedulePosition = UInt(positionBits.W)
  val address = UInt(positionBits.W)
  val level = UInt(levelBits.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}
