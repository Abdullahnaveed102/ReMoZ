/*
 * ReMoZ | manifest | Sz3ModuleManifestSpec
 *
 * - Require a scheduler-side join between the forward and inverse domains.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Checks the intentionally explicit prediction/feedback/recovery boundaries. */
class Sz3ModuleManifestSpec extends AnyFlatSpec {
  behavior of "SZ3 arithmetic module manifests"

  it should "require a scheduler-side join between the forward and inverse domains" in {
    import CorrectnessClass._
    import ImplementedModuleManifests._
    import StallBehavior._
    import StateScope._

    val quantizer = sz3LinearQuantizer
    val reconstructor = sz3LinearReconstructor
    val pipelinedReconstructor = sz3LinearReconstructorPipelined
    val recoveryJoin = ModuleManifest(
      "Sz3TestRecoveryJoin",
      1,
      Vector(PortSchema("in", Sz3QuantizedSampleDomain)),
      Vector(PortSchema("out", Sz3RecoverySampleDomain)),
      Frame,
      FullyStallable,
      Structural,
      Some(1),
      None
    )

    assert(CompositionRules.connect(
      quantizer, "out", recoveryJoin, "in") == Right(()))
    assert(CompositionRules.connect(
      recoveryJoin, "out", reconstructor, "in") == Right(()))
    assert(CompositionRules.connect(
      recoveryJoin, "out", pipelinedReconstructor, "in") == Right(()))
    assert(CompositionRules.connect(
      quantizer, "out", reconstructor, "in").isLeft)
    assert(quantizer.inverse.contains(reconstructor.name))
    assert(reconstructor.inverse.contains(quantizer.name))
  }
}
