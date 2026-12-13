/*
 * ReMoZ | manifest | Sz3StreamModuleManifestSpec
 *
 * - Connect only the typed forward and inverse transaction path.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the new predictor and dense/sparse stream boundaries into the graph. */
class Sz3StreamModuleManifestSpec extends AnyFlatSpec {
  behavior of "SZ3 predictor and stream-boundary manifests"

  it should "connect only the typed forward and inverse transaction path" in {
    import ImplementedModuleManifests._

    val buffer64 = sz3ReconstructedValueBuffer(64)
    val predictor64 = sz3InterpolationPredictor(64)
    val predictor128 = sz3InterpolationPredictor(128)
    val quantizer = sz3LinearQuantizer
    val splitter = sz3QuantizedSampleSplitter
    val joiner = sz3RecoverySampleJoiner
    val reconstructor = sz3LinearReconstructor

    assert(CompositionRules.connect(
      buffer64, "out", predictor64, "in") == Right(()))
    assert(CompositionRules.connect(
      buffer64, "out", predictor128, "in").isLeft)
    assert(CompositionRules.connect(
      predictor64, "out", quantizer, "in") == Right(()))
    assert(CompositionRules.connect(
      quantizer, "out", splitter, "in") == Right(()))
    assert(CompositionRules.connect(
      predictor64, "out", joiner, "prediction") == Right(()))
    assert(CompositionRules.connect(
      splitter, "index", joiner, "index") == Right(()))
    assert(CompositionRules.connect(
      splitter, "unpredictable", joiner, "unpredictable") == Right(()))
    assert(CompositionRules.connect(
      joiner, "out", reconstructor, "in") == Right(()))

    // Ordered feedback still needs a visit-aware adapter before buffer writes.
    assert(CompositionRules.connect(
      splitter, "feedback", buffer64, "write").isLeft)
    assert(splitter.inverse.contains(joiner.name))
    assert(joiner.inverse.contains(splitter.name))
  }
}
