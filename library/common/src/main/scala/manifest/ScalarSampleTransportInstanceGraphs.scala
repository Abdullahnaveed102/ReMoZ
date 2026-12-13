/*
 * ReMoZ | manifest | ScalarSampleTransportInstanceGraphs
 *
 * Native data-only graphs for exact opaque scalar-sample byte transport.
 * - Methods: roundTrip, packedRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native data-only graphs for exact opaque scalar-sample byte transport.
  *
  * These graphs cover legal, nonempty, whole-sample frames. Error propagation,
  * reset/abort, command length, and silence-based truncation detection remain
  * parent-controller responsibilities and are not invented as data edges.
  */
object ScalarSampleTransportInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.scalar-sample-little-endian-round-trip"
  )
  val packedRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.scalar-sample-little-endian-packed-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Exact two-node stored-pattern round trip. */
  def roundTrip(
      sampleBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val serializer = entry(
      "serializer",
      ScalarSampleTransportContracts.serializer(sampleBits)
    )
    val parser = entry(
      "parser",
      ScalarSampleTransportContracts.parser(sampleBits)
    )
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(serializer, parser),
      Vector(ModuleInstanceEdge(
        serializer.identity,
        "out",
        parser.identity,
        "in"
      ))
    )
  }

  /**
    * Exact four-node path proving that byte-bus widening preserves the scalar
    * grouping identity across the generic BytePacker/ByteUnpacker pair.
    */
  def packedRoundTrip(
      sampleBits: Int,
      busBytes: Int = 4
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    require(busBytes >= 1, "packed scalar-sample bus width must be positive")
    val format = Some(
      ScalarSampleTransportContracts.byteFormatIdentity(sampleBits)
    )
    val serializer = entry(
      "serializer",
      ScalarSampleTransportContracts.serializer(sampleBits)
    )
    val packer = entry(
      "byte-packer",
      BytePackingContracts.packer(busBytes, format)
    )
    val unpacker = entry(
      "byte-unpacker",
      BytePackingContracts.unpacker(busBytes, format)
    )
    val parser = entry(
      "parser",
      ScalarSampleTransportContracts.parser(sampleBits)
    )

    ModuleInstanceGraph.build(
      packedRoundTripIdentity,
      Vector(serializer, packer, unpacker, parser),
      Vector(
        ModuleInstanceEdge(serializer.identity, "out", packer.identity, "in"),
        ModuleInstanceEdge(packer.identity, "out", unpacker.identity, "in"),
        ModuleInstanceEdge(unpacker.identity, "out", parser.identity, "in")
      )
    )
  }
}
