/*
 * ReMoZ | manifest | PublicationContractBindings20261001R17
 *
 * Same deterministic nine-column schema as every dated binding table.
 * - Methods: registry, tsv.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}

/**
  * Additive R17 successor containing the shared prefetched addressed-byte
  * store used by the LZ4 and Snappy inverse paths.  The predecessor is the
  * immutable September 29 Step-4 catalog; keeping that boundary explicit
  * prevents later live-catalog additions from rewriting prior evidence.
  */
object PublicationContractBindings20261001R17 {
  val sharedReaderBindings: Vector[PublicationContractBinding] =
    PublicationContractBindings.r17Bindings

  val bindings: Vector[PublicationContractBinding] =
    PublicationContractBindings20260929Step4.bindings ++ sharedReaderBindings

  def registry:
      Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)

  /** Same deterministic nine-column schema as every dated binding table. */
  def tsv: String = {
    val rows = bindings.sortBy(row => (row.sourceType, row.profileId)).map { row =>
      Vector(
        row.sourceType,
        row.profileId,
        row.usage,
        row.implementationSource,
        row.contractSource,
        row.contract.identity.value,
        row.contract.category.id,
        row.contract.interfaceProfile.id,
        row.parameterSet.value
      ).mkString("\t")
    }
    (PublicationContractBindings.tsvHeader.mkString("\t") +: rows)
      .mkString("\n") + "\n"
  }
}

/** Export R17 without modifying any predecessor or the live workspace table. */
object EmitPublicationContractBindings20261001R17 extends App {
  require(args.isEmpty, "this exporter does not accept output arguments")
  val start = Paths.get("").toAbsolutePath.normalize
  val root = Iterator.iterate(start)(_.getParent).takeWhile(_ != null)
    .find(path => Files.isDirectory(path.resolve("evaluation/config")))
    .getOrElse(throw new IllegalStateException("cannot locate evaluation/config"))
  val output = root.resolve(
    "evaluation/results/r17_public_contract_successor_20261001/" +
      "public_contract_bindings.tsv")
  Files.createDirectories(output.getParent)
  require(!Files.isSymbolicLink(output), "refusing symbolic-link binding table")
  Files.write(output,
    PublicationContractBindings20261001R17.tsv.getBytes(StandardCharsets.UTF_8))
}
