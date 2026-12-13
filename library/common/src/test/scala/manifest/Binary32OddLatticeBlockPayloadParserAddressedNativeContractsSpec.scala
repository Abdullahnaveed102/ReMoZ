/*
 * ReMoZ | manifest | Binary32OddLatticeBlockPayloadParserAddressedNativeContractsSpec
 *
 * - Publish one deterministic exact schema-1.7 format contract.
 * - Freeze every public command descriptor read and release field.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the strict BOL1 parsed-artifact boundary without a codec claim. */
class Binary32OddLatticeBlockPayloadParserAddressedNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native addressed BOL1 block payload parser contract"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def bindings(payload: PayloadType.Record): Map[String, String] =
    payload.parameters.map(binding => binding.name -> binding.value).toMap

  it should "publish one deterministic exact schema-1.7 format contract" in {
    val first =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(
        MaxBlockSize)
    val second =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(
        MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.ports.map(_.name) == Vector(
      "command", "in", "descriptor", "read", "read_out", "release",
      "error", "busy"))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.isEmpty)
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "freeze every public command descriptor read and release field" in {
    val command = bindings(
      Binary32OddLatticeBlockPayloadParserAddressedContracts.command(
        MaxBlockSize))
    val descriptor = bindings(
      Binary32OddLatticeBlockPayloadParserAddressedContracts.descriptor(
        MaxBlockSize))
    val read = bindings(
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readRequest(
        MaxBlockSize))
    val response = bindings(
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readResponse(
        MaxBlockSize))
    val release = bindings(
      Binary32OddLatticeBlockPayloadParserAddressedContracts.release(
        MaxBlockSize))

    assert(command("field-00") == "error-bound-bits-binary32")
    assert(command("field-04") == "tag-frame-id-uint16")
    assert(command("identity") == "exact-full-block-tag")

    assert(descriptor("field-00") == "parsed-block-byte-count-uint64")
    assert(descriptor("field-01") == "numeric-count-uint7")
    assert(descriptor("field-02") == "bypass-count-uint7")
    assert(descriptor("field-03") == "bit-width-uint7")
    assert(descriptor("field-04") == "step-uint64")
    assert(descriptor("field-05") == "base-sint64")
    assert(descriptor("field-06") == "scale-sint9")
    assert(descriptor("field-07") == "mode-uint8")
    assert(descriptor("field-08") == "parse-status-uint4")
    assert(descriptor("field-09") == "artifact-available-uint1")
    assert(descriptor("field-13") == "tag-frame-id-uint16")

    assert(read("field-00") == "position-uint6")
    assert(read("identity") == "exact-full-block-tag")
    assert(response("field-00") == "bypass-uint1")
    assert(response("field-01") == "bypass-bits-binary32")
    assert(response("field-02") == "code-uint64")
    assert(response("field-03") == "raw-bits-binary32")
    assert(response("field-04") == "position-uint6")
    assert(response("field-08") == "tag-frame-id-uint16")
    assert(release("field-00") == "tag-last-block-uint1")
    assert(release("field-03") == "tag-frame-id-uint16")
    assert(release("ownership-rule") ==
      "exact-full-block-tag-after-read-drain")
  }

  it should "bind exact payload types and addressed ownership semantics" in {
    val contract =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(
        MaxBlockSize)

    assert(input(contract, "command").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.command(
        MaxBlockSize))
    assert(input(contract, "in").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "descriptor").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.descriptor(
        MaxBlockSize))
    assert(input(contract, "read").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readRequest(
        MaxBlockSize))
    assert(output(contract, "read_out").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readResponse(
        MaxBlockSize))
    assert(input(contract, "release").payload ==
      Binary32OddLatticeBlockPayloadParserAddressedContracts.release(
        MaxBlockSize))

    assert(input(contract, "in").semantics == PortSemantics(
      PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Block, OrderingSemantics.InOrder))
    assert(input(contract, "read").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(input(contract, "read").semantics.ordering ==
      OrderingSemantics.ExplicitAddress)
    assert(output(contract, "read_out").semantics.boundary ==
      BoundarySemantics.Addressed)
    assert(input(contract, "release").semantics.role ==
      PortRole.Configuration)
    assert(input(contract, "release").semantics.boundary ==
      BoundarySemantics.Configuration)
  }

  it should "state the strict grammar no-leak rule and whole-frame failure scope" in {
    val contract =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(
        MaxBlockSize)
    val commandText = input(contract, "command").description.toLowerCase
    val inputText = input(contract, "in").description.toLowerCase
    val descriptorText = output(contract, "descriptor").description.toLowerCase
    val readText = input(contract, "read").description.toLowerCase
    val responseText = output(contract, "read_out").description.toLowerCase
    val releaseText = input(contract, "release").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase

    Vector("full blocktag", "positive finite nonzero", "[1,maxblocksize]",
      "frame parent", "one owning or non-owning descriptor")
      .foreach(text => assert(commandText.contains(text), text))
    Vector("raw", "numeric and mixed", "13-byte", "lsb-position-first",
      "canonical-zero high padding", "lsb-first", "maximum-code width",
      "strictly fewer than raw", "frameend", "local bitmap",
      "reservoir subframes").foreach(text =>
      assert(inputText.contains(text), text))
    Vector("stable atomic", "re-derived positive odd step",
      "only after every prefix", "captured before validation",
      "unconditional single-write commit", "finish acknowledgement",
      "registered byte-count", "candidate-count",
      "canonical-width witnesses", "before ownership publication",
      "no descriptor", "no readable position", "unvalidated",
      "canonical-zero format metadata").foreach(text =>
      assert(descriptorText.contains(text), text))
    Vector("one request may be outstanding", "exact full block tag",
      "asserted request fences release", "preserving the live")
      .foreach(text => assert(readText.contains(text), text))
    Vector("rawbits", "canonical code", "non-finite-normal",
      "stable under backpressure").foreach(text =>
      assert(responseText.contains(text), text))
    Vector("no request", "backpressured response", "exact full-tag match",
      "wrong-tag", "preserves the live").foreach(text =>
      assert(releaseText.contains(text), text))
    Vector("one-shot", "aborts all unpublished private state",
      "no partial block", "no local resynchronization marker",
      "abort and discard the whole surrounding bol1 frame")
      .foreach(text => assert(errorText.contains(text), text))
  }

  it should "name reusable internals without inventing public graph edges" in {
    val contract =
      Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(
        MaxBlockSize)
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(parameters("format") == ScalarFormat.binary32.canonicalName)
    assert(parameters("max-block-size") == "64")
    assert(parameters("internal-bitmap-parser") ==
      PositionFlagBitmapContracts.parserIdentity.value)
    assert(parameters("internal-bitmap-parser-max-positions") == "64")
    assert(parameters("internal-code-reader") ==
      LsbReservoirContracts.readerIdentity.value)
    assert(parameters("internal-code-reader-max-field-bits") == "64")
    assert(parameters("internal-code-reader-word-bits") == "8")
    assert(parameters("internal-code-finish-retirement") ==
      "capture-validate")
    assert(parameters("internal-code-response-retirement") ==
      "capture-validate-unconditional-single-write-commit")
    assert(parameters("internal-final-validation") ==
      "registered-byte-count-candidate-count-canonical-width-witnesses")
    assert(parameters("internal-error-bound-decoder") ==
      PositiveBinary32ErrorBoundDecoderContracts.identity.value)
    assert(parameters("internal-radius-deriver") ==
      Binary32OddLatticeRadiusDeriverContracts.identity.value)
    assert(parameters("internal-addressed-store") ==
      DenseSideFrameStorageContracts.addressedStoreIdentity.value)
    assert(parameters("ownership") == "single-private-full-tag-addressed")

    val graph =
      Binary32OddLatticeBlockPayloadParserAddressedInstanceGraphs.service64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeBlockPayloadParserAddressedInstanceGraphs
        .service64Identity)
    assert(graph.nodeCount == 1)
    assert(graph.edgeCount == 0)
    assert(graph.nativeNodeCount == 1)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey) == Vector("parser64"))
  }

  it should "reject capacities outside the physical one-through-64 domain" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(capacity)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeBlockPayloadParserAddressedContracts.command(capacity)
      }
    }
    Seq(1, 2, 63, 64).foreach { capacity =>
      val contract =
        Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(capacity)
      assert(contract.elaborationParameters.exists(binding =>
        binding.name == "max-block-size" &&
          binding.value == capacity.toString))
    }
  }
}
