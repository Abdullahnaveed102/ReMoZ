/*
 * ReMoZ | manifest | PublicationContractBindings20260923
 *
 * Dated, additive public-binding scope for the two HPEZ-used format helpers.
 * - Methods: registry, tsv.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}

/**
  * Add the two HPEZ format helpers without modifying the base registry
  * or its canonical TSV. Both versions remain available for replay.
  */
object PublicationContractBindings20260923 {
  val bindings: Vector[PublicationContractBinding] =
    PublicationContractBindings.preR17Bindings ++
      CountedByteSectionsCandidatePublicationBindings.bindings

  def registry:
      Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)

  /** Same nine-column schema as the frozen publication-binding table. */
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
