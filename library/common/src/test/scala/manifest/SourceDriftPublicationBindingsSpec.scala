/*
 * ReMoZ | manifest | SourceDriftPublicationBindingsSpec
 *
 * - Bind all five affected public source types without profile ambiguity.
 * - Derive semantic category, interface profile, and canonical parameters.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry
}
import modularhwcomp.manifest.schema.{InterfaceProfile, ModuleCategory}
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies the source-type/parameter/contract records consumed by CP02. */
class SourceDriftPublicationBindingsSpec extends AnyFlatSpec {
  behavior of "source-drift publication contract bindings"

  private def requireRegistry(
      rows: Seq[PublicationContractBinding]
  ): PublicationContractRegistry = PublicationContractRegistry.build(rows).fold(
    issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  private def workspaceRoot: Path = {
    Iterator.iterate(Paths.get("").toAbsolutePath.normalize)(_.getParent)
      .takeWhile(_ != null)
      .find(path => Files.isRegularFile(path.resolve(
        "evaluation/config/source_drift_contract_bindings.tsv")))
      .getOrElse(fail("cannot locate workspace binding table"))
  }

  it should "bind all five affected public source types without profile ambiguity" in {
    val registry = requireRegistry(SourceDriftPublicationBindings.bindings)
    assert(registry.sourceTypes == Vector(
      "Binary32DivRne",
      "ScalarFormatLittleEndianParser",
      "ScalarFormatLittleEndianSerializer",
      "ScalarSampleLittleEndianParser",
      "ScalarSampleLittleEndianSerializer"
    ))
    assert(registry.size == 29)
    assert(registry.bindings.map(_.key).distinct.size == registry.size)
  }

  it should "derive semantic category, interface profile, and canonical parameters" in {
    SourceDriftPublicationBindings.bindings.foreach { row =>
      assert(row.contract.legacy.isEmpty)
      assert(row.contract.elaborationParameters.map(binding =>
        binding.name -> binding.value) == row.parameterSet.bindings)
      assert(row.contract.category == (
        if (row.sourceType == "Binary32DivRne") ModuleCategory.QuantizationTransform
        else ModuleCategory.InterfaceAdapter))
      assert(row.contract.interfaceProfile == (
        if (row.sourceType == "Binary32DivRne") InterfaceProfile.BeatTransform
        else InterfaceProfile.FormatBoundary))
    }
  }

  it should "retain reciprocal transport contracts independently for every profile" in {
    SourceDriftPublicationBindings.bindings.groupBy(_.profileId).foreach {
      case (_, rows) =>
        assert(modularhwcomp.manifest.registry.ModuleRegistry.build(
          rows.map(row => modularhwcomp.manifest.registry.RegistryEntry(row.contract))).isRight)
    }
  }

  it should "match the checked-in machine-readable table byte for byte" in {
    val path = workspaceRoot.resolve(
      "evaluation/config/source_drift_contract_bindings.tsv")
    val retained = new String(Files.readAllBytes(path), StandardCharsets.UTF_8)
    assert(retained == SourceDriftPublicationBindings.tsv)
  }

  it should "reject duplicate, unsafe, mislabeled, and incomplete reciprocal bindings" in {
    val first = SourceDriftPublicationBindings.bindings.head
    assert(PublicationContractRegistry.build(Vector(first, first)).isLeft)
    assert(modularhwcomp.manifest.registry.PublicationContractBinding.create(
      "bad-name", "uint16", "advertised-codec-boundary", "../bad.scala",
      "manifest/ScalarFormatTransportContracts.scala", first.contract).isLeft)
    assert(modularhwcomp.manifest.registry.PublicationContractBinding.create(
      first.sourceType, "uint16", "unknown", first.implementationSource,
      first.contractSource, first.contract).isLeft)
    assert(PublicationContractRegistry.build(Vector(first)).isLeft)
  }
}
