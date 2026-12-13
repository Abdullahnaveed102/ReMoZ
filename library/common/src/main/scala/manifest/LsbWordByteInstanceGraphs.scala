/*
 * ReMoZ | manifest | LsbWordByteInstanceGraphs
 *
 * Native data-only graphs for fixed 64-bit LSB storage materialization.
 * - Methods: storageNormalizationInstances, storageNormalizationPath,
 *   scheduledStoredBitPath.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/**
  * Native data-only graphs for fixed 64-bit LSB storage materialization.
  *
  * The graphs deliberately exclude reset, abort, errors, length/header state,
  * reservoir read requests, and finish. A parent controller must own those
  * lifecycle edges and the authoritative logical-bit schedule.
  */
object LsbWordByteInstanceGraphs {
  val storageNormalizationIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.lsb-storage-normalization-path"
    )
  val scheduledStoredBitPathIdentity: ModuleIdentity =
    ModuleIdentity.requireValid(
      "modularhwcomp.composition.lsb-scheduled-stored-bit-path"
    )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  /** Exact instantiated contracts shared by declaration and physical wiring. */
  final case class StorageNormalizationInstances(
      serializer: ModuleInstanceEntry,
      parser: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] = Vector(serializer, parser)
  }

  def storageNormalizationInstances: StorageNormalizationInstances =
    StorageNormalizationInstances(
      entry("word-to-byte", LsbWordByteContracts.wordToByte),
      entry("byte-to-word", LsbWordByteContracts.byteToWord)
    )

  /**
    * Physical two-adapter path.
    *
    * Byte -> word -> byte is exact for legal complete groups. Word -> byte ->
    * word normalizes a partial terminal word to validBits=64, so this must not
    * be interpreted as record identity.
    */
  def storageNormalizationPath
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val instances = storageNormalizationInstances
    ModuleInstanceGraph.build(
      storageNormalizationIdentity,
      instances.entries,
      Vector(
        ModuleInstanceEdge(
          instances.serializer.identity,
          "out",
          instances.parser.identity,
          "in"
        )
      )
    )
  }

  /**
    * Production-style physical spine using fixed 64-bit storage words.
    *
    * Exact logical recovery additionally requires normal reader requests whose
    * total is the authoritative logical length followed by finish. The writer's
    * field boundaries and the terminal valid-bit count are not recovered by
    * the three direct data edges.
    */
  def scheduledStoredBitPath(
      maxFieldBits: Int,
      maxReadBits: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val writer = entry(
      "reservoir-writer",
      LsbReservoirContracts.writer(maxFieldBits, 64)
    )
    val serializer = entry(
      "word-to-byte",
      LsbWordByteContracts.wordToByte
    )
    val parser = entry(
      "byte-to-word",
      LsbWordByteContracts.byteToWord
    )
    val reader = entry(
      "reservoir-reader",
      LsbReservoirContracts.reader(maxReadBits, 64)
    )

    ModuleInstanceGraph.build(
      scheduledStoredBitPathIdentity,
      Vector(writer, serializer, parser, reader),
      Vector(
        ModuleInstanceEdge(
          writer.identity,
          "out",
          serializer.identity,
          "in"
        ),
        ModuleInstanceEdge(
          serializer.identity,
          "out",
          parser.identity,
          "in"
        ),
        ModuleInstanceEdge(
          parser.identity,
          "out",
          reader.identity,
          "in"
        )
      )
    )
  }
}
