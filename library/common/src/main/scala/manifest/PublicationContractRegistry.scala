/*
 * ReMoZ | manifest | PublicationContractRegistry
 *
 * Validated, immutable view of explicit source-type/contract bindings.
 * - Methods: key, create, requireValid.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema.{ContractSchema, ModuleContract, ModuleIdentity}

/**
  * Explicit publication binding between one Chisel source type and one
  * parameterized native contract.
  *
  * A public source type is counted once, while this record may occur many
  * times for supported parameter profiles.  Keeping those identities separate
  * prevents a tested UInt16 instance from silently qualifying UInt32 or FP32.
  */
final case class PublicationContractBinding private (
    sourceType: String,
    profileId: String,
    usage: String,
    implementationSource: String,
    contractSource: String,
    contract: ModuleContract,
    parameterSet: ParameterSetIdentity
) {
  def key: String = s"$sourceType@$profileId"
}

object PublicationContractBinding {
  private val SourceTypePattern = "[A-Z][A-Za-z0-9]*"
  private val ProfilePattern = "[a-z][a-z0-9_]*"
  val supportedUsages: Set[String] = Set(
    "advertised-codec-boundary",
    "connected-codec-internal",
    "standalone-service"
  )

  private def safeScalaPath(path: String): Boolean = {
    val parts = Option(path).getOrElse("").split("/", -1).toVector
    path != null && path.endsWith(".scala") && !path.startsWith("/") &&
      parts.nonEmpty && !parts.contains("") && !parts.contains("..") &&
      parts.forall(_.matches("[A-Za-z0-9_.-]+"))
  }

  def create(
      sourceType: String,
      profileId: String,
      usage: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): Either[String, PublicationContractBinding] = {
    if (sourceType == null || !sourceType.matches(SourceTypePattern))
      Left(s"invalid public source type '$sourceType'")
    else if (profileId == null || !profileId.matches(ProfilePattern))
      Left(s"invalid profile ID '$profileId'")
    else if (!supportedUsages.contains(usage))
      Left(s"unknown publication-binding usage '$usage'")
    else if (!safeScalaPath(implementationSource))
      Left(s"unsafe implementation source '$implementationSource'")
    else if (!safeScalaPath(contractSource))
      Left(s"unsafe contract source '$contractSource'")
    else if (contract == null)
      Left("publication binding contract cannot be null")
    else
      ParameterSetIdentity.from(contract.elaborationParameters.map(binding =>
        binding.name -> binding.value).toMap).map(parameterSet =>
        PublicationContractBinding(
          sourceType,
          profileId,
          usage,
          implementationSource,
          contractSource,
          contract,
          parameterSet
        ))
  }

  def requireValid(
      sourceType: String,
      profileId: String,
      usage: String,
      implementationSource: String,
      contractSource: String,
      contract: ModuleContract
  ): PublicationContractBinding =
    create(sourceType, profileId, usage, implementationSource, contractSource, contract)
      .fold(message => throw new IllegalArgumentException(message), identity)
}

final case class PublicationContractRegistryIssue(code: String, message: String) {
  require(code.nonEmpty)
  require(message.nonEmpty)
}

/** Validated, immutable view of explicit source-type/contract bindings. */
final class PublicationContractRegistry private (
    val bindings: Vector[PublicationContractBinding]
) {
  def size: Int = bindings.size
  def sourceTypes: Vector[String] = bindings.map(_.sourceType).distinct.sorted
  def forSourceType(sourceType: String): Vector[PublicationContractBinding] =
    bindings.filter(_.sourceType == sourceType)
}

object PublicationContractRegistry {
  /**
    * Validate schema/category/profile/parameter identity and reciprocal
    * contracts.  This establishes declaration identity only; it does not
    * elaborate RTL or promote functional/physical evidence.
    */
  def build(
      input: Seq[PublicationContractBinding]
  ): Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] = {
    val bindings = input.toVector
    val issues = Vector.newBuilder[PublicationContractRegistryIssue]

    bindings.groupBy(_.key).foreach { case (key, duplicates) =>
      if (duplicates.size > 1)
        issues += PublicationContractRegistryIssue(
          "duplicate-binding", s"publication binding '$key' occurs ${duplicates.size} times")
    }

    bindings.groupBy(_.sourceType).foreach { case (sourceType, rows) =>
      val identities = rows.map(_.contract.identity).distinct
      if (identities.size != 1)
        issues += PublicationContractRegistryIssue(
          "source-type-contract-identity",
          s"$sourceType maps to ${identities.map(_.value).sorted.mkString(",")}")
      if (rows.map(_.implementationSource).distinct.size != 1)
        issues += PublicationContractRegistryIssue(
          "source-type-implementation-source",
          s"$sourceType maps to more than one implementation source")
      if (rows.map(_.contractSource).distinct.size != 1)
        issues += PublicationContractRegistryIssue(
          "source-type-contract-source",
          s"$sourceType maps to more than one contract source")
    }

    bindings.foreach { row =>
      ContractSchema.latestModuleContract.accepts(row.contract.schema).left.foreach(message =>
        issues += PublicationContractRegistryIssue(
          "unsupported-contract-schema", s"${row.key}: $message"))
      CategoryContractPolicy.validate(row.contract).foreach(issue =>
        issues += PublicationContractRegistryIssue(
          "category-contract-policy", s"${row.key}: ${issue.code}: ${issue.message}"))
      val recomputed = ParameterSetIdentity.from(
        row.contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap)
      if (!recomputed.contains(row.parameterSet))
        issues += PublicationContractRegistryIssue(
          "parameter-set-mismatch", s"${row.key} does not match its native contract parameters")
    }

    // Validate one type-level registry per profile.  This catches missing or
    // nonreciprocal inverse variants without treating parameter variants as
    // duplicate module type definitions.
    bindings.groupBy(_.profileId).foreach { case (profile, rows) =>
      ModuleRegistry.build(rows.map(row => RegistryEntry(row.contract))) match {
        case Left(registryIssues) => registryIssues.foreach(issue =>
          issues += PublicationContractRegistryIssue(
            s"profile-${issue.code}", s"$profile: ${issue.message}"))
        case Right(_) =>
      }
    }

    val result = issues.result()
    if (result.nonEmpty) Left(result)
    else Right(new PublicationContractRegistry(bindings.sortBy(row =>
      (row.sourceType, row.profileId))))
  }
}
