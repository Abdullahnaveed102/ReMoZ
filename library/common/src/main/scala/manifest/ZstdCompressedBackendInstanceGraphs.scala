/*
 * ReMoZ | manifest | ZstdCompressedBackendInstanceGraphs
 *
 * Declared direct connection between the selected compressed-Zstd backends.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Declared direct connection between the selected compressed-Zstd backends.
  *
  * Physical AMD stream widths remain inside each module. The only graph edge
  * is the canonical RFC 8878 scalar-byte frame, so SZ3 and future clients do
  * not inherit vendor-specific FIFO records or lifecycle signaling.
  */
object ZstdCompressedBackendInstanceGraphs {
  val graphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.graph.zstd.compressed-backend-round-trip")

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  def roundTrip()
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "encoder",
      ZstdCompressedBackendContracts.encoder
    )
    val decoder = entry(
      "decoder",
      ZstdCompressedBackendContracts.decoder
    )

    ModuleInstanceGraph.build(
      graphIdentity,
      Vector(encoder, decoder),
      Vector(ModuleInstanceEdge(
        encoder.identity,
        "out",
        decoder.identity,
        "in"
      ))
    )
  }
}
