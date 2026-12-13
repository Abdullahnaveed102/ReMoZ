/*
 * ReMoZ | manifest | FramedBinary32BlockScaledInt64InstanceGraphs
 *
 * Strict two-stream native graph for the exact scaler/unscaler reciprocal.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict two-stream native graph for the exact scaler/unscaler reciprocal. */
object FramedBinary32BlockScaledInt64InstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-binary32-block-scaled-int64-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** Decision and scalar data are explicit independent physical edges. */
  def roundTrip(
      maxBlockSize: Int = 64
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val scaler = entry(
      "scaler",
      FramedBinary32BlockScaledInt64Contracts.scaler(maxBlockSize)
    )
    val unscaler = entry(
      "unscaler",
      FramedBinary32BlockScaledInt64Contracts.unscaler(maxBlockSize)
    )
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(scaler, unscaler),
      Vector(
        ModuleInstanceEdge(
          scaler.identity,
          "decision",
          unscaler.identity,
          "descriptor"
        ),
        ModuleInstanceEdge(
          scaler.identity,
          "out",
          unscaler.identity,
          "in"
        )
      )
    )
  }
}
