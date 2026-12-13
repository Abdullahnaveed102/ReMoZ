/*
 * ReMoZ | manifest | ZfpModuleManifestSpec
 *
 * - Accept the reversible block chain and reject semantic stage errors.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the zfp spatial/lifted distinction into generator-level graph checks. */
class ZfpModuleManifestSpec extends AnyFlatSpec {
  behavior of "zfp module manifests"

  it should "accept the reversible block chain and reject semantic stage errors" in {
    import ImplementedModuleManifests._

    val scheduler = blockScheduler(32, 4, signed = true)
    val collector = zfpBlockCollector
    val forward = zfpReversibleLorenzoTransform
    val inverse = zfpInverseReversibleLorenzoTransform
    val expander = zfpBlockExpander

    assert(CompositionRules.connect(scheduler, "out", collector, "in") == Right(()))
    assert(CompositionRules.connect(collector, "out", forward, "in") == Right(()))
    assert(CompositionRules.connect(forward, "out", inverse, "in") == Right(()))
    assert(CompositionRules.connect(inverse, "out", expander, "in") == Right(()))

    assert(CompositionRules.connect(forward, "out", forward, "in").isLeft)
    assert(CompositionRules.connect(collector, "out", inverse, "in").isLeft)
    assert(CompositionRules.connect(
      blockScheduler(32, 4, signed = false), "out", collector, "in"
    ).isLeft)
    assert(CompositionRules.connect(
      blockScheduler(16, 4, signed = true), "out", collector, "in"
    ).isLeft)
  }
}
