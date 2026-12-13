/*
 * ReMoZ | mgard | MgardFp32HierarchyPermutation64
 *
 * Natural-position FP32 frame to MGARD 1.6.0 shuffled hierarchy order.
 * - Definitions: MgardFp32HierarchyShuffle64, MgardFp32HierarchyUnshuffle64,
 *   EmitMgardFp32HierarchyShuffle64.
 */

package modularhwcomp.families.mgard

import modularhwcomp.blocking.FramedStaticPermutation

/** Natural-position FP32 frame to MGARD 1.6.0 shuffled hierarchy order. */
class MgardFp32HierarchyShuffle64 extends FramedStaticPermutation(
  MgardFp32HierarchyProfile64.SampleCount,
  32,
  MgardFp32HierarchyProfile64.AddressOrder)

/** Exact inverse: MGARD shuffled hierarchy order to natural positions. */
class MgardFp32HierarchyUnshuffle64 extends FramedStaticPermutation(
  MgardFp32HierarchyProfile64.SampleCount,
  32,
  MgardFp32HierarchyProfile64.AddressOrder.indices.map { naturalAddress =>
    MgardFp32HierarchyProfile64.AddressOrder.indexOf(naturalAddress)
  })

object EmitMgardFp32HierarchyShuffle64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32HierarchyShuffle64,
    Array("--target-dir", "build/mgard_fp32_hierarchy_shuffle64"))
}

object EmitMgardFp32HierarchyUnshuffle64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32HierarchyUnshuffle64,
    Array("--target-dir", "build/mgard_fp32_hierarchy_unshuffle64"))
}
