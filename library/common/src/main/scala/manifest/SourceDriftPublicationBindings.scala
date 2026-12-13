/*
 * ReMoZ | manifest | SourceDriftPublicationBindings
 *
 * Advertised stored-bit boundary profiles plus MGARD's internal SInt64 stream.
 * - Methods: registry, tsv.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import modularhwcomp.api.{ScalarFormat, ScalarFormatId}
import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}

/**
  * Explicit native-contract bindings for the five public definitions whose
  * current implementation hashes differ from the retained September 6 source
  * snapshot.
  *
  * This is deliberately a bounded affected-source registry, not a declaration
  * that the other 166 definitions lack contracts.  It provides executable
  * identities for dependency/replay analysis while the full 171-type export is
  * completed incrementally.
  */
object SourceDriftPublicationBindings {
  private val scalarFormatImplementation =
    "adapters/ScalarFormatLittleEndian.scala"
  private val scalarFormatContract =
    "manifest/ScalarFormatTransportContracts.scala"
  private val scalarSampleImplementation =
    "adapters/ScalarSampleLittleEndian.scala"
  private val scalarSampleContract =
    "manifest/ScalarSampleTransportContracts.scala"
  private val dividerImplementation = "quantization/Binary32DivRne.scala"
  private val dividerContract = "manifest/Binary32DivRneContracts.scala"

  /** Advertised stored-bit boundary profiles plus MGARD's internal SInt64 stream. */
  val scalarFormats: Vector[(String, ScalarFormat, String)] = Vector(
    "opaque_byte8" -> ScalarFormatId.opaqueByte8 -> "advertised-codec-boundary",
    "uint8" -> ScalarFormat.UInt(8) -> "advertised-codec-boundary",
    "uint16" -> ScalarFormat.UInt(16) -> "advertised-codec-boundary",
    "uint32" -> ScalarFormat.UInt(32) -> "advertised-codec-boundary",
    "sint8" -> ScalarFormat.SInt(8) -> "advertised-codec-boundary",
    "sint16" -> ScalarFormat.SInt(16) -> "advertised-codec-boundary",
    "sint32" -> ScalarFormat.SInt(32) -> "advertised-codec-boundary",
    "ieee_binary16" -> ScalarFormat.binary16 -> "advertised-codec-boundary",
    "bfloat16" -> ScalarFormat.BFloat16 -> "advertised-codec-boundary",
    "ieee_binary32" -> ScalarFormat.binary32 -> "advertised-codec-boundary",
    "sint64" -> ScalarFormat.SInt(64) -> "connected-codec-internal"
  ).map { case ((profile, format), usage) => (profile, format, usage) }

  private def bind(
      sourceType: String,
      profileId: String,
      usage: String,
      implementationSource: String,
      contractSource: String,
      contract: modularhwcomp.manifest.schema.ModuleContract
  ): PublicationContractBinding = PublicationContractBinding.requireValid(
    sourceType, profileId, usage, implementationSource, contractSource, contract)

  val bindings: Vector[PublicationContractBinding] = {
    val typedTransport = scalarFormats.flatMap { case (profile, format, usage) =>
      Vector(
        bind(
          "ScalarFormatLittleEndianSerializer", profile, usage,
          scalarFormatImplementation, scalarFormatContract,
          ScalarFormatTransportContracts.serializer(format)),
        bind(
          "ScalarFormatLittleEndianParser", profile, usage,
          scalarFormatImplementation, scalarFormatContract,
          ScalarFormatTransportContracts.parser(format))
      )
    }
    val opaqueTransport = Vector(8, 16, 32).flatMap { bits =>
      val profile = s"stored_pattern_$bits"
      Vector(
        bind(
          "ScalarSampleLittleEndianSerializer", profile, "connected-codec-internal",
          scalarSampleImplementation, scalarSampleContract,
          ScalarSampleTransportContracts.serializer(bits)),
        bind(
          "ScalarSampleLittleEndianParser", profile, "connected-codec-internal",
          scalarSampleImplementation, scalarSampleContract,
          ScalarSampleTransportContracts.parser(bits))
      )
    }
    typedTransport ++ opaqueTransport ++ Vector(bind(
      "Binary32DivRne", "ieee_binary32", "connected-codec-internal",
      dividerImplementation, dividerContract, Binary32DivRneContracts.service))
  }

  def registry: Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)

  val tsvHeader: Vector[String] = Vector(
    "source_type", "profile_id", "usage", "implementation_source",
    "contract_source", "contract_identity", "semantic_category",
    "interface_profile", "parameter_set")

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
    (tsvHeader.mkString("\t") +: rows).mkString("\n") + "\n"
  }
}

/** Rebuild only the canonical workspace table; no arbitrary output paths. */
object EmitSourceDriftPublicationBindings extends App {
  require(args.isEmpty, "this exporter does not accept output arguments")
  val start = Paths.get("").toAbsolutePath.normalize
  val root = Iterator.iterate(start)(_.getParent).takeWhile(_ != null)
    .find(path => Files.isDirectory(path.resolve("evaluation/config")))
    .getOrElse(throw new IllegalStateException("cannot locate workspace evaluation/config"))
  val output = root.resolve("evaluation/config/source_drift_contract_bindings.tsv")
  require(!Files.isSymbolicLink(output), "refusing symbolic-link binding table")
  Files.write(
    output,
    SourceDriftPublicationBindings.tsv.getBytes(StandardCharsets.UTF_8)
  )
}
