/*
 * ReMoZ | manifest | CountedByteSectionsCandidatePublicationBindings
 *
 * Prospective public-format addendum; deliberately not part of the frozen September 20
 * publication catalog.
 * - Method: registry.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}

/**
  * Prospective public-format addendum; deliberately not part of the frozen
  * September 20 publication catalog. Both exact 3x1024 profiles occur in the
  * HPEZ entropy-byte composition. A release-scope change needs a new inventory
  * disposition, claim matrix, and evidence freeze before these are counted.
  */
object CountedByteSectionsCandidatePublicationBindings {
  private val implementation = "formats/CountedByteSections.scala"
  private val contracts = "manifest/CountedByteSectionsContracts.scala"

  val bindings: Vector[PublicationContractBinding] = Vector(
    PublicationContractBinding.requireValid(
      "CountedByteSectionConcatenator", "three_sections_1024",
      "connected-codec-internal", implementation, contracts,
      CountedByteSectionsContracts.concatenator(3, 1024)),
    PublicationContractBinding.requireValid(
      "CountedByteSectionSplitter", "three_sections_1024",
      "connected-codec-internal", implementation, contracts,
      CountedByteSectionsContracts.splitter(3, 1024))
  )

  def registry:
      Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)
}
