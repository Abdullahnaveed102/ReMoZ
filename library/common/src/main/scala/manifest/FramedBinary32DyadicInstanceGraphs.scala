/*
 * ReMoZ | manifest | FramedBinary32DyadicInstanceGraphs
 *
 * Strict native graphs for the reciprocal canonical binary32 dyadic slice.
 * - Methods: domainRoundTrip, storedRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Strict native graphs for the reciprocal canonical binary32 dyadic slice. */
object FramedBinary32DyadicInstanceGraphs {
  val domainRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-binary32-dyadic-domain-round-trip"
  )
  val storedRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.framed-binary32-dyadic-stored-round-trip"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** Canonical domain record -> exact dyadic record -> domain record. */
  def domainRoundTrip(
      lanes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "encoder",
      FramedBinary32DyadicContracts.encoder(lanes)
    )
    val decoder = entry(
      "decoder",
      FramedBinary32DyadicContracts.decoder(lanes)
    )
    ModuleInstanceGraph.build(
      domainRoundTripIdentity,
      Vector(encoder, decoder),
      Vector(ModuleInstanceEdge(encoder.identity, "out", decoder.identity, "in"))
    )
  }

  /**
    * Binary32 SampleBeat -> finite/bypass split -> exact dyadic reciprocal ->
    * exact same stored-pattern SampleBeat.
    */
  def storedRoundTrip(
      lanes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val splitter = entry(
      "splitter",
      FramedFloatingDomainBoundaryContracts.splitter(
        ScalarFormat.binary32,
        lanes
      )
    )
    val encoder = entry(
      "encoder",
      FramedBinary32DyadicContracts.encoder(lanes)
    )
    val decoder = entry(
      "decoder",
      FramedBinary32DyadicContracts.decoder(lanes)
    )
    val joiner = entry(
      "joiner",
      FramedFloatingDomainBoundaryContracts.joiner(
        ScalarFormat.binary32,
        lanes
      )
    )
    val entries = Vector(splitter, encoder, decoder, joiner)
    val edges = entries.sliding(2).map { pair =>
      ModuleInstanceEdge(pair.head.identity, "out", pair.last.identity, "in")
    }.toVector
    ModuleInstanceGraph.build(storedRoundTripIdentity, entries, edges)
  }
}
