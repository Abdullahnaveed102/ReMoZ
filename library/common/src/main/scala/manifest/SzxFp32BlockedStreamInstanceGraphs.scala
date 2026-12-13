/*
 * ReMoZ | manifest | SzxFp32BlockedStreamInstanceGraphs
 *
 * Exact reciprocal graph for the selected upstream SZx byte format.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Exact reciprocal graph for the selected upstream SZx byte format. */
object SzxFp32BlockedStreamInstanceGraphs {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-block128-format-roundtrip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def roundTrip(
      maxFrameSamples: Int = 4096
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val serializer = entry(
      "serializer",
      SzxFp32BlockedStreamContracts.serializer(maxFrameSamples))
    val parser = entry(
      "parser",
      SzxFp32BlockedStreamContracts.parser(maxFrameSamples))
    ModuleInstanceGraph.build(
      identity,
      Vector(serializer, parser),
      Vector(ModuleInstanceEdge(
        serializer.identity, "out", parser.identity, "in")))
  }
}
