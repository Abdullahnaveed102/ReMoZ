/*
 * ReMoZ | manifest | Binary32OddLatticeFrameDecompressorNativeContractsSpec
 *
 * - Reuse exact physical frame, BOL1 byte, and binary32 sample payloads.
 * - Publish one deterministic complete-frame schema-1.7 format contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{ByteBeat, FrameCommand, FrameResult, SampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native contract and connected implementation graph of the BOL1 inverse. */
class Binary32OddLatticeFrameDecompressorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native complete BOL1 frame decompressor manifest"

  private val MaxBlockSize = 64
  private val ModuleId = 741

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def bindings(payload: PayloadType.Record): Map[String, String] =
    payload.parameters.map(binding => binding.name -> binding.value).toMap

  it should "reuse exact physical frame, BOL1 byte, and binary32 sample payloads" in {
    val command = new FrameCommand
    val result = new FrameResult(1)
    val bytes = new ByteBeat(1)
    val samples = new SampleBeat(1, 32)

    assert(command.contractVersion.getWidth == 8)
    assert(command.frameId.getWidth == 16)
    assert(command.inputItemCount.getWidth == 64)
    assert(command.sourceItemCount.getWidth == 64)
    assert(command.elementBits.getWidth == 7)
    assert(command.flags.getWidth == 8)
    assert(result.outputItems.length == 1)
    assert(result.outputBytes.length == 1)
    assert(result.blockCount.getWidth == 32)
    assert(bytes.data.getWidth == 8)
    assert(samples.samples.length == 1)
    assert(samples.samples.head.getWidth == 32)

    val contract = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, ModuleId)
    assert(input(contract, "cfg").payload ==
      Binary32OddLatticeFrameDecompressorContracts.command)
    assert(bindings(Binary32OddLatticeFrameDecompressorContracts.command) == Map(
      "count-domain" -> "compressed-byte",
      "element-bits" -> "32",
      "flags" -> "0",
      "input-count-domain" -> "unknown-or-uint64-at-least-20",
      "signed-data" -> "false",
      "source-count-domain" -> "unknown-or-equal-bol1-header"
    ))
    assert(input(contract, "in").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "out").payload ==
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.reconstructed)
    assert(Binary32OddLatticeFrameDecompressorContracts.reconstructed.format ==
      ScalarFormat.binary32)
    assert(output(contract, "result").payload == PayloadType.Record(
      "modularhwcomp.record.frame-result",
      Vector(RecordParameterBinding("output-ports", "1"))
    ))
  }

  it should "publish one deterministic complete-frame schema-1.7 format contract" in {
    val first = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, ModuleId)
    val second = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, ModuleId)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity == Binary32OddLatticeFrameDecompressorContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.inputs.map(_.name) == Vector("cfg", "in"))
    assert(first.outputs.map(_.name) == Vector("out", "result"))
    assert(first.stateScope == StateScope.Frame)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.contains(
      Binary32OddLatticeFrameCompressorContracts.identity))
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    val compressor = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, moduleId = 740)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(first), RegistryEntry(compressor))).isRight)
  }

  it should "freeze command, envelope, block atomicity, and authoritative result semantics" in {
    val contract = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, ModuleId)
    val cfgText = input(contract, "cfg").description.toLowerCase
    val inText = input(contract, "in").description.toLowerCase
    val outText = output(contract, "out").description.toLowerCase
    val resultText = output(contract, "result").description.toLowerCase

    Vector("elementbits must be 32", "signeddata false", "flags zero",
      "at least the 20-byte bol1 header", "known sourceitemcount",
      "unsupportedconfig", "requires 2^32 blocks", "capacityexceeded",
      "uint32 frameresult.blockcount", "at most 2^32-1")
      .foreach(text => assert(cfgText.contains(text), text))
    Vector("nbytes is always one", "framestart", "frameend",
      "known command input count is exact", "uninterrupted independently",
      "no block-local resynchronization", "included in result.inputitems",
      "registered one-bit witnesses", "wide accounting count")
      .foreach(text => assert(inText.contains(text), text))
    Vector("nsamples equal to one", "whole-frame markers", "each block is fully",
      "earlier blocks may already have transferred", "authoritative frame commit",
      "does not itself prove an error bound")
      .foreach(text => assert(outText.contains(text), text))
    Vector("exactly one stable backpressured frameresult", "sourceid is moduleid",
      "inputitems counts", "outputitems(0)", "outputbytes(0) is zero",
      "blockcount", "resets both children")
      .foreach(text => assert(resultText.contains(text), text))
  }

  it should "declare the parent routing FSM explicitly without exposing it as a codec" in {
    val controller = Binary32OddLatticeFrameDecompressorContracts
      .controller(MaxBlockSize, ModuleId)

    assert(controller.schema == ContractSchema.moduleContract17)
    assert(controller.contractRevision == SchemaRevision(1, 1))
    assert(controller.identity ==
      Binary32OddLatticeFrameDecompressorContracts.controllerIdentity)
    assert(controller.category == ModuleCategory.ProtocolController)
    assert(controller.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(controller.inputs.map(_.name) == Vector(
      "cfg", "frame_in", "header", "header_error", "block_decision",
      "block_reconstructed", "block_error", "block_busy"
    ))
    assert(controller.outputs.map(_.name) == Vector(
      "frame_out", "result", "header_in", "block_command", "block_in"
    ))
    assert(input(controller, "header").payload ==
      Binary32OddLatticeFrameHeaderContracts.header(MaxBlockSize))
    assert(output(controller, "block_command").payload ==
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.command(
        MaxBlockSize))
    assert(input(controller, "block_decision").payload ==
      Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.decision(
        MaxBlockSize))
    assert(controller.reuseScope == ReuseScope.PipelineRecipe("binary32proof"))
    assert(CategoryContractPolicy.validate(controller).isEmpty,
      CategoryContractPolicy.validate(controller).mkString(", "))
    val parameters = controller.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(parameters("controller-responsibility") ==
      "header-routing-tag-derivation-envelope-validation-error-join-child-reset")
    assert(parameters("max-block-size") == "64")
    assert(parameters("module-id") == ModuleId.toString)
  }

  it should "connect the controller, header parser, and strict block inverse with nine native edges" in {
    val graph = Binary32OddLatticeFrameDecompressorInstanceGraphs
      .connected64(ModuleId).fold(issues => fail(issues.mkString(", ")), identity)

    assert(graph.identity == Binary32OddLatticeFrameDecompressorContracts.identity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 9)
    assert(graph.nativeNodeCount == 3)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "controller", "header-parser64", "block-inverse64"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "block-inverse64.busy->controller.block_busy",
      "block-inverse64.decision->controller.block_decision",
      "block-inverse64.error->controller.block_error",
      "block-inverse64.reconstructed->controller.block_reconstructed",
      "controller.block_command->block-inverse64.command",
      "controller.block_in->block-inverse64.in",
      "controller.header_in->header-parser64.in",
      "header-parser64.error->controller.header_error",
      "header-parser64.out->controller.header"
    ))
  }

  it should "record the exact selected children and serialized owner lifetime" in {
    val contract = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, ModuleId)
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(parameters == Map(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> "20",
      "internal-block-inverse" ->
        Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.identity.value,
      "internal-header-parser" ->
        Binary32OddLatticeFrameHeaderContracts.parserIdentity.value,
      "known-input-envelope-validation" ->
        "registered-one-bit-end-and-exhausted-witnesses",
      "max-block-size" -> "64",
      "module-id" -> ModuleId.toString,
      "serialized-block-scheduling" -> "one-private-artifact-at-a-time"
    ))
  }

  it should "enforce the physical block-capacity and UInt16 module-id domains" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameDecompressorContracts
          .decompressor(capacity, ModuleId)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameDecompressorContracts
          .controller(capacity, ModuleId)
      }
    }
    Seq(-1, 65536, Int.MaxValue).foreach { moduleId =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameDecompressorContracts
          .decompressor(MaxBlockSize, moduleId)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameDecompressorInstanceGraphs.connected64(moduleId)
      }
    }
    Seq(0, 1, 65535).foreach { moduleId =>
      assert(Binary32OddLatticeFrameDecompressorContracts
        .decompressor(1, moduleId).elaborationParameters
        .exists(binding => binding.name == "module-id" &&
          binding.value == moduleId.toString))
    }
  }
}
