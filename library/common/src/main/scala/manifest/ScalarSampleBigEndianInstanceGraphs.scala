/*
 * ReMoZ | manifest | ScalarSampleBigEndianInstanceGraphs
 *
 * Native direct data graph for reciprocal opaque big-endian transport.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native direct data graph for reciprocal opaque big-endian transport. */
object ScalarSampleBigEndianInstanceGraphs {
  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.generic.scalar-sample-big-endian-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def roundTrip(
      sampleBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val serializer = entry(
      "serializer",
      ScalarSampleBigEndianContracts.serializer(sampleBits)
    )
    val parser = entry(
      "parser",
      ScalarSampleBigEndianContracts.parser(sampleBits)
    )
    ModuleInstanceGraph.build(
      identity,
      Vector(serializer, parser),
      Vector(ModuleInstanceEdge(
        serializer.identity,
        "out",
        parser.identity,
        "in"
      ))
    )
  }
}
