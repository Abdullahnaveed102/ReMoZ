/*
 * ReMoZ | manifest | IterativeCheckedOddLatticeQuantizerNativeContractsSpec
 *
 * - Match physical field order, signedness, and width exactly.
 * - Publish a deterministic schema-1.7 parameterless native identity.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.quantization.{
  CheckedOddLatticeQuantizerRequest,
  CheckedOddLatticeQuantizerResult
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native boundary and non-reciprocal composition semantics. */
class IterativeCheckedOddLatticeQuantizerNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native iterative checked odd-lattice quantizer contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)

  it should "match physical field order, signedness, and width exactly" in {
    val contract = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val request = new CheckedOddLatticeQuantizerRequest
    val result = new CheckedOddLatticeQuantizerResult
    val expectedRequest = PayloadType.NumericRecord(
      IterativeCheckedOddLatticeQuantizerContracts.requestSchema,
      Vector(
        NumericRecordField("step", ScalarFormat.UInt(64)),
        NumericRecordField("radius", ScalarFormat.UInt(63)),
        NumericRecordField("base", ScalarFormat.SInt(64)),
        NumericRecordField("value", ScalarFormat.SInt(64))
      )
    )
    val expectedResult = PayloadType.NumericRecord(
      IterativeCheckedOddLatticeQuantizerContracts.resultSchema,
      Vector(
        NumericRecordField("status", ScalarFormat.UInt(4)),
        NumericRecordField("reconstructed", ScalarFormat.SInt(64)),
        NumericRecordField("code", ScalarFormat.UInt(64)),
        NumericRecordField("success", ScalarFormat.UInt(1))
      )
    )

    assert(request.elements.keys.toVector == Vector("step", "radius", "base", "value"))
    assert(Vector(request.value.getWidth, request.base.getWidth,
      request.radius.getWidth, request.step.getWidth) == Vector(64, 64, 63, 64))
    assert(result.elements.keys.toVector ==
      Vector("status", "reconstructed", "code", "success"))
    assert(Vector(result.success.getWidth, result.code.getWidth,
      result.reconstructed.getWidth, result.status.getWidth) == Vector(1, 64, 64, 4))
    assert(IterativeCheckedOddLatticeQuantizerContracts.requestPayload == expectedRequest)
    assert(IterativeCheckedOddLatticeQuantizerContracts.resultPayload == expectedResult)
    assert(input(contract).payload == expectedRequest)
    assert(output(contract).payload == expectedResult)
  }

  it should "publish a deterministic schema-1.7 parameterless native identity" in {
    val first = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val second = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val semantics = PortSemantics(PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Beat, OrderingSemantics.InOrder)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity == IterativeCheckedOddLatticeQuantizerContracts.identity)
    assert(first.category == ModuleCategory.QuantizationTransform)
    assert(first.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(first.ports.map(_.name) == Vector("in", "out"))
    assert(first.ports.forall(_.semantics == semantics))
    assert(first.stateScope == StateScope.Beat)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.AbsoluteErrorBound("radius on success"))
    assert(first.maxOutputPerInput.contains(1))
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.GenericPrimitive)
    assert(first.elaborationParameters.isEmpty)
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "lock validation, rounding, arithmetic, status, and timing semantics" in {
    val contract = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val inText = input(contract).description.toLowerCase
    val outText = output(contract).description.toLowerCase
    Vector("nonzero odd step exactly equal to 2*radius+1", "signed-65",
      "nonnegative", "iterativeunsigneddivider(64)", "next-cycle failure",
      "no same-edge replacement").foreach(p => assert(inText.contains(p), p))
    Vector("exactly 64 one-bit", "rem<=radius", "rem>radius", "no midpoint tie",
      "delta-rem", "delta+(step-rem)", "product<=2^63-1", "signed-65",
      "unsupportedconfig", "malformedstream", "arithmeticoverflow",
      "canonical-zero", "bit-stable", "cannot accept a replacement").foreach(
      p => assert(outText.contains(p), p))
  }

  it should "build one deterministic standalone native service node" in {
    val first = IterativeCheckedOddLatticeQuantizerInstanceGraphs.service
      .fold(issues => fail(issues.mkString(", ")), identity)
    val second = IterativeCheckedOddLatticeQuantizerInstanceGraphs.service
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(first.identity ==
      IterativeCheckedOddLatticeQuantizerInstanceGraphs.serviceIdentity)
    assert(first.nodeCount == 1)
    assert(first.edgeCount == 0)
    assert(first.nativeNodeCount == 1)
    assert(first.isFullyNative)
    assert(first.registry.identities.map(_.instanceKey) == Vector("quantizer"))
    assert(first.registry.identities == second.registry.identities)
    assert(first.edges == second.edges)
  }

  it should "reject direct radius-deriver and reconstructor edges" in {
    val deriver = entry("deriver", Binary32OddLatticeRadiusDeriverContracts.deriver)
    val quantizer = entry("quantizer", IterativeCheckedOddLatticeQuantizerContracts.quantizer)
    val reconstructor = entry("reconstructor",
      IterativeCheckedUnsignedProductToSigned64Contracts.reconstructor)
    val graphId = ModuleIdentity.requireValid(
      "modularhwcomp.composition.invalid-odd-lattice-direct-wiring")
    val result = ModuleInstanceGraph.build(
      graphId,
      Vector(deriver, quantizer, reconstructor),
      Vector(
        ModuleInstanceEdge(deriver.identity, "out", quantizer.identity, "in"),
        ModuleInstanceEdge(quantizer.identity, "out", reconstructor.identity, "in")
      )
    )
    assert(result.isLeft)
    val issues = result.left.toOption.get
    assert(issues.count(_.code == "invalid-edge") == 2)
    assert(issues.exists(_.message.contains("deriver.out -> quantizer.in")))
    assert(issues.exists(_.message.contains("quantizer.out -> reconstructor.in")))
  }

  it should "state the retained-parent boundary and avoid inverse or codec overclaims" in {
    val contract = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val text = output(contract).description.toLowerCase
    Vector("does not retain base or step", "not directly connectable",
      "parent scheduler must retain and explicitly join", "no inverse",
      "no whole-block proof", "codec", "format", "raw-fallback claim")
      .foreach(p => assert(text.contains(p), p))
    assert(contract.inverse.isEmpty)
  }
}
