/*
 * ReMoZ | manifest | DeltaVarIntInstanceGraphs
 *
 * Strict primitive data-path graphs for the internal Delta-VarInt demo codec.
 * - Methods: compressor, decompressor, roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.ModuleIdentity

/**
  * Strict primitive data-path graphs for the internal Delta-VarInt demo codec.
  *
  * These graphs mirror the child-module `<>` connections in the compressor and
  * inverse RTL. Command/result lifecycle control remains in the two complete
  * top modules and is verified by their existing end-to-end tests; it is not
  * misrepresented here as an implicit data edge.
  */
object DeltaVarIntInstanceGraphs {
  val compressorGraphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.delta-varint-data-path-compressor"
  )
  val decompressorGraphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.delta-varint-data-path-decompressor"
  )
  val roundTripGraphIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.delta-varint-data-path-round-trip"
  )

  private final case class Path(
      entries: Vector[ModuleInstanceEntry],
      edges: Vector[ModuleInstanceEdge],
      first: ModuleInstanceEntry,
      last: ModuleInstanceEntry
  )

  private def entry(
      key: String,
      contract: modularhwcomp.manifest.schema.ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  private def forward(sampleBits: Int, outBytes: Int): Path = {
    require(sampleBits >= 8 && sampleBits <= 64)
    require(outBytes >= 1)
    val codeBits = sampleBits + 1

    val delta = entry(
      "compressor.delta",
      DeltaVarIntContracts.deltaEncoder(sampleBits)
    )
    val zigzag = entry(
      "compressor.zigzag",
      DeltaVarIntContracts.zigZagEncoder(codeBits)
    )
    val uleb = entry(
      "compressor.uleb128",
      DeltaVarIntContracts.uleb128Encoder(codeBits)
    )
    val packer = entry(
      "compressor.byte-packer",
      BytePackingContracts.packer(
        outBytes,
        Some(DeltaVarIntContracts.uleb128FormatIdentity(codeBits))
      )
    )
    val entries = Vector(delta, zigzag, uleb, packer)
    Path(
      entries,
      Vector(
        ModuleInstanceEdge(delta.identity, "out", zigzag.identity, "in"),
        ModuleInstanceEdge(zigzag.identity, "out", uleb.identity, "in"),
        ModuleInstanceEdge(uleb.identity, "out", packer.identity, "in")
      ),
      delta,
      packer
    )
  }

  private def reverse(sampleBits: Int, inBytes: Int): Path = {
    require(sampleBits >= 8 && sampleBits <= 64)
    require(inBytes >= 1)
    val codeBits = sampleBits + 1

    val unpacker = entry(
      "decompressor.byte-unpacker",
      BytePackingContracts.unpacker(
        inBytes,
        Some(DeltaVarIntContracts.uleb128FormatIdentity(codeBits))
      )
    )
    val uleb = entry(
      "decompressor.uleb128",
      DeltaVarIntContracts.uleb128Decoder(codeBits)
    )
    val zigzag = entry(
      "decompressor.zigzag",
      DeltaVarIntContracts.zigZagDecoder(codeBits)
    )
    val delta = entry(
      "decompressor.delta",
      DeltaVarIntContracts.deltaDecoder(sampleBits)
    )
    val entries = Vector(unpacker, uleb, zigzag, delta)
    Path(
      entries,
      Vector(
        ModuleInstanceEdge(unpacker.identity, "out", uleb.identity, "in"),
        ModuleInstanceEdge(uleb.identity, "out", zigzag.identity, "in"),
        ModuleInstanceEdge(zigzag.identity, "out", delta.identity, "in")
      ),
      unpacker,
      delta
    )
  }

  def compressor(
      sampleBits: Int,
      outBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val path = forward(sampleBits, outBytes)
    ModuleInstanceGraph.build(compressorGraphIdentity, path.entries, path.edges)
  }

  def decompressor(
      sampleBits: Int,
      inBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val path = reverse(sampleBits, inBytes)
    ModuleInstanceGraph.build(decompressorGraphIdentity, path.entries, path.edges)
  }

  /** Fully native eight-node, seven-edge stored-byte round trip. */
  def roundTrip(
      sampleBits: Int,
      busBytes: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val compressorPath = forward(sampleBits, busBytes)
    val decompressorPath = reverse(sampleBits, busBytes)
    val bridge = ModuleInstanceEdge(
      compressorPath.last.identity,
      "out",
      decompressorPath.first.identity,
      "in"
    )
    ModuleInstanceGraph.build(
      roundTripGraphIdentity,
      compressorPath.entries ++ decompressorPath.entries,
      compressorPath.edges ++ Vector(bridge) ++ decompressorPath.edges
    )
  }
}
