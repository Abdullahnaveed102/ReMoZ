/*
 * ReMoZ | manifest | Sz3TraversalModuleManifestSpec
 *
 * - Connect the scheduler to the matching buffer and reject bypasses.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Checks that only exact bounded traversal domains reach the feedback store. */
class Sz3TraversalModuleManifestSpec extends AnyFlatSpec {
  behavior of "SZ3 traversal module manifests"

  it should "connect the scheduler to the matching buffer and reject bypasses" in {
    import ImplementedModuleManifests._

    val scheduler = sz3InterpolationScheduler(128)
    val buffer = sz3ReconstructedValueBuffer(128)
    val syncBuffer = sz3ReconstructedValueBufferSyncMem(128)
    val otherBuffer = sz3ReconstructedValueBuffer(64)
    val quantizer = sz3LinearQuantizer
    val adapter = sz3VisitFeedbackAdapter(128)
    val otherAdapter = sz3VisitFeedbackAdapter(64)
    val predictor = sz3InterpolationPredictor(128)
    val splitter = sz3QuantizedSampleSplitter
    val reorder = sz3DecodedFrameReorderBuffer(128)
    val compressor = sz3TraversalCompressor(128)
    val decompressor = sz3TraversalDecompressor(128)

    assert(CompositionRules.connect(
      scheduler, "out", buffer, "visit") == Right(()))
    assert(CompositionRules.connect(
      scheduler, "out", syncBuffer, "visit") == Right(()))
    assert(CompositionRules.connect(
      syncBuffer, "out", adapter, "in") == Right(()))
    assert(CompositionRules.connect(
      scheduler, "out", otherBuffer, "visit").isLeft)
    assert(CompositionRules.connect(
      scheduler, "out", quantizer, "in").isLeft)
    assert(CompositionRules.connect(
      buffer, "out", adapter, "in") == Right(()))
    assert(CompositionRules.connect(
      buffer, "out", otherAdapter, "in").isLeft)
    assert(CompositionRules.connect(
      adapter, "operands", predictor, "in") == Right(()))
    assert(CompositionRules.connect(
      splitter, "feedback", adapter, "feedback") == Right(()))
    assert(CompositionRules.connect(
      adapter, "write", buffer, "write") == Right(()))
    assert(CompositionRules.connect(
      adapter, "write", reorder, "commit") == Right(()))
    assert(CompositionRules.connect(
      compressor, "index", decompressor, "index") == Right(()))
    assert(CompositionRules.connect(
      compressor, "unpredictable", decompressor, "unpredictable") == Right(()))
    assert(CompositionRules.connect(
      quantizer, "out", buffer, "write").isLeft)
    assert(scheduler.inverse.contains(scheduler.name))
    assert(adapter.inverse.contains(adapter.name))
    assert(compressor.inverse.contains(decompressor.name))
    assert(decompressor.inverse.contains(compressor.name))
  }
}
