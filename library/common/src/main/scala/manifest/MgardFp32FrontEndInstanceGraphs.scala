/*
 * ReMoZ | manifest | MgardFp32FrontEndInstanceGraphs
 *
 * Fully native MGARD algorithmic graphs before the lossless byte backend.
 * - Methods: compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Fully native MGARD algorithmic graphs before the lossless byte backend. */
object MgardFp32FrontEndInstanceGraphs {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-front-end-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-front-end-decompressor")

  private def entry(key: String, contract: ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def compressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val shuffle = entry(
      "shuffle", FramedStaticPermutationContracts.mgardShuffle64)
    val transform = entry(
      "decompose", MgardFp32TransformContracts.forward)
    val quantizer = entry(
      "quantize", MgardFp32CoefficientCodecContracts.quantizer)
    ModuleInstanceGraph.build(
      compressorIdentity,
      Vector(shuffle, transform, quantizer),
      Vector(
        ModuleInstanceEdge(shuffle.identity, "out", transform.identity, "in"),
        ModuleInstanceEdge(transform.identity, "out", quantizer.identity, "in")))
  }

  def decompressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val dequantizer = entry(
      "dequantize", MgardFp32CoefficientCodecContracts.dequantizer)
    val transform = entry(
      "recompose", MgardFp32TransformContracts.inverse)
    val unshuffle = entry(
      "unshuffle", FramedStaticPermutationContracts.mgardUnshuffle64)
    ModuleInstanceGraph.build(
      decompressorIdentity,
      Vector(dequantizer, transform, unshuffle),
      Vector(
        ModuleInstanceEdge(
          dequantizer.identity, "out", transform.identity, "in"),
        ModuleInstanceEdge(
          transform.identity, "out", unshuffle.identity, "in")))
  }
}
