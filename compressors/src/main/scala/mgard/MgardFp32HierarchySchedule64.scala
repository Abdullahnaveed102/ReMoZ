/*
 * ReMoZ | mgard | MgardFp32HierarchySchedule64
 *
 * Family binding of the generic schedule primitive to MGARD's exact seven-level
 * 64-position permutation.
 * - Definitions: MgardFp32HierarchyProfile64, EmitMgardFp32HierarchySchedule64.
 */

package modularhwcomp.families.mgard

import modularhwcomp.blocking.StaticIndexLevelScheduler

/** Constants for the selected upstream MGARD FP32 1-D 64-sample profile. */
object MgardFp32HierarchyProfile64 {
  val SampleCount: Int = 64
  val LevelShapes: Seq[Int] = Seq(2, 3, 5, 9, 17, 33, 64)

  // Exact ShuffledTensorNodeRange order from MGARD 1.6.0.
  val AddressOrder: Seq[Int] = Seq(
    0, 63, 31, 15, 47, 7, 23, 39, 55,
    3, 11, 19, 27, 35, 43, 51, 59,
    1, 5, 9, 13, 17, 21, 25, 29, 33, 37, 41, 45, 49, 53, 57, 61,
    2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 28, 30, 32,
    34, 36, 38, 40, 42, 44, 46, 48, 50, 52, 54, 56, 58, 60, 62)

  val OwningLevels: Seq[Int] =
    Seq(0, 0, 1) ++ Seq.fill(2)(2) ++ Seq.fill(4)(3) ++
      Seq.fill(8)(4) ++ Seq.fill(16)(5) ++ Seq.fill(31)(6)

  require(AddressOrder.size == SampleCount)
  require(OwningLevels.size == SampleCount)
}

/**
  * Family binding of the generic schedule primitive to MGARD's exact
  * seven-level 64-position permutation. It contains no arithmetic or storage.
  */
class MgardFp32HierarchySchedule64 extends StaticIndexLevelScheduler(
  MgardFp32HierarchyProfile64.AddressOrder,
  MgardFp32HierarchyProfile64.OwningLevels)

object EmitMgardFp32HierarchySchedule64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32HierarchySchedule64,
    Array("--target-dir", "build/mgard_fp32_hierarchy_schedule64")
  )
}
