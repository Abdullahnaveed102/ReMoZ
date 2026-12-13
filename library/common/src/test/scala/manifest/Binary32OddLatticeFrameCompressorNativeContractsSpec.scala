/*
 * ReMoZ | manifest | Binary32OddLatticeFrameCompressorNativeContractsSpec
 *
 * - Freeze the physical config, scalar, byte, and result payloads.
 * - Publish one deterministic bounded schema-1.7 frame-format contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  Binary32OddLatticeFrameCompressionConfig,
  ByteBeat,
  FrameResult,
  SampleBeat
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native contract and connected implementation graph of the BOL1 forward path. */
class Binary32OddLatticeFrameCompressorNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native complete BOL1 frame compressor manifest"

  private val MaxBlockSize = 64
  private val ModuleId = 740

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def bindings(payload: PayloadType.Record): Map[String, String] =
    payload.parameters.map(binding => binding.name -> binding.value).toMap

  it should "freeze the physical config, scalar, byte, and result payloads" in {
    val cfg = new Binary32OddLatticeFrameCompressionConfig(MaxBlockSize)
    val samples = new SampleBeat(1, 32)
    val bytes = new ByteBeat(1)
    val result = new FrameResult(1)

    assert(cfg.frame.contractVersion.getWidth == 8)
    assert(cfg.frame.frameId.getWidth == 16)
    assert(cfg.frame.inputItemCount.getWidth == 64)
    assert(cfg.frame.sourceItemCount.getWidth == 64)
    assert(cfg.blockSize.getWidth == 7)
    assert(cfg.errorBoundBits.getWidth == 32)
    assert(samples.samples.length == 1)
    assert(samples.samples.head.getWidth == 32)
    assert(bytes.data.getWidth == 8)
    assert(result.outputItems.length == 1)
    assert(result.outputBytes.length == 1)

    val contract = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    assert(input(contract, "cfg").payload ==
      Binary32OddLatticeFrameCompressorContracts.config(MaxBlockSize))
    assert(input(contract, "in").payload ==
      Binary32OddLatticeBlockCompressorAddressedContracts.input(MaxBlockSize))
    assert(output(contract, "out").payload ==
      Binary32OddLatticeFrameHeaderContracts.bytes)
    assert(output(contract, "result").payload ==
      Binary32OddLatticeFrameCompressorContracts.result)
    assert(Binary32OddLatticeFrameCompressorContracts.input(MaxBlockSize).format ==
      ScalarFormat.binary32)
  }

  it should "publish one deterministic bounded schema-1.7 frame-format contract" in {
    val first = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    val second = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 1))
    assert(first.identity == Binary32OddLatticeFrameCompressorContracts.identity)
    assert(first.category == ModuleCategory.FormatEncapsulation)
    assert(first.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(first.inputs.map(_.name) == Vector("cfg", "in"))
    assert(first.outputs.map(_.name) == Vector("out", "result"))
    assert(first.stateScope == StateScope.Frame)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.AbsoluteErrorBound(
      "cfg.error_bound_bits for every successfully encoded finite numeric position; raw and nonfinite bypass positions preserve exact stored bits"))
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.contains(
      Binary32OddLatticeFrameDecompressorContracts.identity))
    assert(first.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    val decompressor = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, moduleId = 741)
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(first), RegistryEntry(decompressor))).isRight)
  }

  it should "freeze configuration, known-count, marker, and truncation rules" in {
    val contract = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    assert(bindings(Binary32OddLatticeFrameCompressorContracts
      .config(MaxBlockSize)) == Map(
      "block-capacity" -> "64",
      "block-size-bits" -> "7",
      "block-size-domain" -> "one-through-64",
      "contract-version" -> "current",
      "element-bits" -> "32",
      "error-bound-domain" ->
        "positive-finite-nonzero-binary32-stored-pattern",
      "field-00" -> "frame-command-known-equal-input-and-source-counts",
      "field-01" -> "block-size-uint7",
      "field-02" -> "error-bound-binary32-stored-bits",
      "flags" -> "0",
      "signed-data" -> "false",
      "source-count-domain" ->
        "known-zero-through-block-size-times-two-to-32-minus-one-block"
    ))

    val cfgText = input(contract, "cfg").description.toLowerCase
    val inText = input(contract, "in").description.toLowerCase
    Vector("inputcountknown", "sourcecountknown", "equal uint64",
      "elementbits must be 32", "blocksize*(2^32-1)",
      "positive finite nonzero",
      "unsupportedconfig").foreach(text => assert(cfgText.contains(text), text))
    Vector("declared sourceitemcount", "nsamples equal to one", "framestart",
      "frameend", "active nsamples", "no timeout or abort input",
      "stalls the frame", "enclosing reset").foreach(text =>
      assert(inText.contains(text), text))
  }

  it should "separate exact records from bounded reconstruction and freeze result accounting" in {
    val contract = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    val outText = output(contract, "out").description.toLowerCase
    val resultText = output(contract, "result").description.toLowerCase

    Vector("exact canonical scalar-byte bol1", "fixed 20-byte header",
      "raw, numeric, or mixed", "nbytes equals one", "bounded-lossy",
      "raw or nonfinite bypass", "no synthetic frameend",
      "discard the entire failed frame").foreach(text =>
      assert(outText.contains(text), text))
    Vector("stable backpressured frameresult", "sourceid is moduleid",
      "inputitems", "outputitems(0)", "outputbytes(0)", "blockcount",
      "successfully committed blocks", "final block owners are released",
      "failed-frame discard").foreach(text =>
      assert(resultText.contains(text), text))
  }

  it should "declare exact parent-local routing and omit unconsumed child observations" in {
    val controller = Binary32OddLatticeFrameCompressorContracts
      .controller(MaxBlockSize, ModuleId)

    assert(controller.schema == ContractSchema.moduleContract17)
    assert(controller.contractRevision == SchemaRevision(1, 2))
    assert(controller.identity ==
      Binary32OddLatticeFrameCompressorContracts.controllerIdentity)
    assert(controller.category == ModuleCategory.ProtocolController)
    assert(controller.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(controller.correctness == CorrectnessClass.Exact)
    assert(controller.inputs.map(_.name) == Vector(
      "cfg", "frame_in", "header_out", "header_error", "block_out",
      "block_completion"))
    assert(controller.outputs.map(_.name) == Vector(
      "frame_out", "result", "header_command", "block_command", "block_in"))
    assert(output(controller, "header_command").payload ==
      Binary32OddLatticeFrameHeaderContracts.header(MaxBlockSize))
    assert(output(controller, "block_command").payload ==
      Binary32OddLatticeBlockCompressorAddressedContracts.command(MaxBlockSize))
    assert(input(controller, "block_completion").payload ==
      Binary32OddLatticeBlockCompressorAddressedContracts.completion)
    val completionText =
      input(controller, "block_completion").description.toLowerCase
    Vector("every advertised live owner", "rawownerreleased",
      "raw ownership is mandatory", "candidateownerreleased",
      "no candidate artifact").foreach(text =>
      assert(completionText.contains(text), text))
    assert(CategoryContractPolicy.validate(controller).isEmpty,
      CategoryContractPolicy.validate(controller).mkString(", "))

    val parameters = controller.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap
    assert(parameters("controller-correctness-scope") ==
      "exact-record-routing-validation-and-accounting-not-lossless-source-transform")
    assert(parameters("parent-local-routing-omissions") ==
      "config-to-header-and-block-field-construction-header-block-output-mux")
    assert(parameters("unconsumed-child-observations") ==
      "header-done-block-error-block-busy")
  }

  it should "connect the controller, header serializer, and block compressor with seven native edges" in {
    val graph = Binary32OddLatticeFrameCompressorInstanceGraphs
      .connected64(ModuleId).fold(issues => fail(issues.mkString(", ")), identity)

    assert(graph.identity == Binary32OddLatticeFrameCompressorContracts.identity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 7)
    assert(graph.nativeNodeCount == 3)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set(
      "controller", "header-serializer64", "block-compressor64"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").sorted == Vector(
      "block-compressor64.completion->controller.block_completion",
      "block-compressor64.out->controller.block_out",
      "controller.block_command->block-compressor64.command",
      "controller.block_in->block-compressor64.in",
      "controller.header_command->header-serializer64.in",
      "header-serializer64.error->controller.header_error",
      "header-serializer64.out->controller.header_out"
    ))
  }

  it should "record exact selected children, widths, scheduling, and result source" in {
    val contract = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    val parameters = contract.elaborationParameters
      .map(binding => binding.name -> binding.value).toMap

    assert(parameters == Map(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> "20",
      "input-lanes" -> "1",
      "input-nsamples" -> "exactly-one",
      "internal-block-compressor" ->
        Binary32OddLatticeBlockCompressorAddressedContracts.identity.value,
      "internal-header-serializer" ->
        Binary32OddLatticeFrameHeaderContracts.serializerIdentity.value,
      "max-block-size" -> "64",
      "module-id" -> ModuleId.toString,
      "output-bytes-per-beat" -> "1",
      "serialized-block-scheduling" -> "one-block-at-a-time",
      "scheduler-retiming" ->
        "registered-input-countdown-block-tag-and-block-completion",
      "truncation-policy" ->
        "parent-must-deliver-known-source-count-no-local-timeout"
    ))
  }

  it should "link the complete forward and inverse identities reciprocally" in {
    val compressor = Binary32OddLatticeFrameCompressorContracts
      .compressor(MaxBlockSize, ModuleId)
    val decompressor = Binary32OddLatticeFrameDecompressorContracts
      .decompressor(MaxBlockSize, moduleId = 741)

    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
  }

  it should "enforce the physical block-capacity and UInt16 module-id domains" in {
    Seq(0, -1, 65, 4096).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameCompressorContracts
          .compressor(capacity, ModuleId)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameCompressorContracts
          .controller(capacity, ModuleId)
      }
    }
    Seq(-1, 65536, Int.MaxValue).foreach { moduleId =>
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameCompressorContracts
          .compressor(MaxBlockSize, moduleId)
      }
      assertThrows[IllegalArgumentException] {
        Binary32OddLatticeFrameCompressorInstanceGraphs.connected64(moduleId)
      }
    }
    Seq(0, 1, 65535).foreach { moduleId =>
      assert(Binary32OddLatticeFrameCompressorContracts
        .compressor(1, moduleId).elaborationParameters
        .exists(binding => binding.name == "module-id" &&
          binding.value == moduleId.toString))
    }
  }
}
