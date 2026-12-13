/*
 * ReMoZ | manifest | Sz3EntropyCompositionModuleManifestSpec
 *
 * - Keep generic byte coding separate from SZ3 tree format.
 * - Expose the forward and staged inverse family boundaries.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks reuse scope and typed edges for the new SZ3 entropy middle layer. */
class Sz3EntropyCompositionModuleManifestSpec extends AnyFlatSpec {
  behavior of "the composed SZ3 entropy manifests"

  it should "keep generic byte coding separate from SZ3 tree format" in {
    import ImplementedModuleManifests._
    import ReuseScope._
    import Sz3EntropyCompositionModuleManifests._

    val encoder = huffmanPrefixEncoder(16, 64, 16, 16)
    val packer = framedMsbEntropyBitToByte(1024)
    val decoder = huffmanMsbByteDecoder(16, 64, 16, 16, 128)
    val tree = sz3HuffmanTreeToCodebook(16, 64, 16, 16)

    assert(CompositionRules.connect(
      encoder, "out", packer, "in") == Right(()))
    assert(CompositionRules.connect(
      packer, "out", decoder, "in") == Right(()))
    assert(CompositionRules.connect(
      tree, "out", decoder, "codebook") == Right(()))
    assert(packer.reuseScope == GenericPrimitive)
    assert(decoder.reuseScope == GenericPrimitive)
    assert(tree.reuseScope == FormatBoundary("sz3"))
  }

  it should "expose the forward and staged inverse family boundaries" in {
    import ReuseScope._
    import Sz3EntropyCompositionModuleManifests._

    val forward = sz3BoundedEntropyEncoder(64, 16, 16)
    val inverse = sz3StagedEntropyReader(64, 16, 16, 128, 1024)

    assert(forward.reuseScope == FamilyCore("sz3"))
    assert(inverse.reuseScope == FormatBoundary("sz3"))
    assert(forward.outputs.map(_.name) ==
      Vector("tree", "info", "out"))
    assert(inverse.outputs.map(_.name) ==
      Vector("descriptor", "unpredictable", "index"))
  }
}
