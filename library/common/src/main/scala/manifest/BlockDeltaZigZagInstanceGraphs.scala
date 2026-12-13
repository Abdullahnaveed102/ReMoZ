/*
 * ReMoZ | manifest | BlockDeltaZigZagInstanceGraphs
 *
 * Native forward-only data graphs for block-local delta and ZigZag coding.
 * - Methods: packedRoundTripInstances, roundTrip, packedRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native forward-only data graphs for block-local delta and ZigZag coding.
  *
  * The graphs state exact reconstruction for canonical source blocks. They do
  * not add a reverse decoder-to-encoder edge because independently supplied
  * decoder records may be valid but noncanonical. Decoder status, reset, abort,
  * and parent lifecycle control remain external rather than invented as edges.
  */
object BlockDeltaZigZagInstanceGraphs {
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.block-delta-zigzag-round-trip"
  )
  val packedRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.block-delta-zigzag-packed-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Exact instantiated contracts shared by declaration and physical wiring. */
  final case class PackedRoundTripInstances(
      encoder: ModuleInstanceEntry,
      packer: ModuleInstanceEntry,
      unpacker: ModuleInstanceEntry,
      decoder: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] =
      Vector(encoder, packer, unpacker, decoder)
  }

  def packedRoundTripInstances(
      format: ScalarFormat,
      maxBlockSize: Int
  ): PackedRoundTripInstances = {
    require(format != null, "block delta ZigZag sample format cannot be null")
    val codeBits = format.storageBits + 1
    val codeMeaning = ExactBlockBitPackingContracts.blockDeltaZigZagMeaning
    val baseMeaning = ExactBlockBitPackingContracts.blockAnchorBaseMeaning
    PackedRoundTripInstances(
      entry("encoder", BlockDeltaZigZagContracts.encoder(format, maxBlockSize)),
      entry("packer", ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        format, maxBlockSize, codeMeaning, baseMeaning, codeBits)),
      entry("unpacker", ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        format, maxBlockSize, leadingZeroLane = false,
        codeMeaning = codeMeaning,
        baseMeaning = baseMeaning,
        codeBits = codeBits)),
      entry("decoder", BlockDeltaZigZagContracts.decoder(format, maxBlockSize))
    )
  }

  /** Canonical source block -> delta codes -> exact source block. */
  def roundTrip(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "encoder",
      BlockDeltaZigZagContracts.encoder(format, maxBlockSize)
    )
    val decoder = entry(
      "decoder",
      BlockDeltaZigZagContracts.decoder(format, maxBlockSize)
    )
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(encoder, decoder),
      Vector(
        ModuleInstanceEdge(encoder.identity, "out", decoder.identity, "in")
      )
    )
  }

  /**
    * Canonical round trip through the reusable all-lanes LSB-first fixed-width
    * packer and matching unpacker. Lane zero remains physically present; using
    * an implicit-leading-zero unpacker would describe a different payload.
    */
  def packedRoundTrip(
      format: ScalarFormat,
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val instances = packedRoundTripInstances(format, maxBlockSize)
    val edges = instances.entries.sliding(2).map { pair =>
      ModuleInstanceEdge(
        pair.head.identity,
        "out",
        pair.last.identity,
        "in"
      )
    }.toVector

    ModuleInstanceGraph.build(
      packedRoundTripIdentity, instances.entries, edges)
  }
}
