/*
 * ReMoZ | manifest | Binary32OddLatticeRadiusDeriverNativeContractsSpec
 *
 * - Publish every physical request and result field exactly.
 * - Model an elastic one-entry metadata request and result service.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{
  ModuleInstanceIdentity,
  ModuleRegistry,
  RegistryEntry
}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.Binary32DyadicConstants
import modularhwcomp.quantization.{
  Binary32OddLatticeRadiusRequest,
  Binary32OddLatticeRadiusResult
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the native metadata boundary of the odd-lattice radius service. */
class Binary32OddLatticeRadiusDeriverNativeContractsSpec
    extends AnyFlatSpec {
  behavior of "native binary32 odd-lattice radius deriver contract"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing request input"))

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing result output"))

  it should "publish every physical request and result field exactly" in {
    val contract = Binary32OddLatticeRadiusDeriverContracts.deriver
    val expectedRequest = PayloadType.NumericRecord(
      Binary32OddLatticeRadiusDeriverContracts.requestSchema,
      Vector(
        NumericRecordField("coefficient", ScalarFormat.SInt(25)),
        NumericRecordField("binary_exponent", ScalarFormat.SInt(9)),
        NumericRecordField("block_scale", ScalarFormat.SInt(9))
      )
    )
    val expectedResult = PayloadType.NumericRecord(
      Binary32OddLatticeRadiusDeriverContracts.resultSchema,
      Vector(
        NumericRecordField("metadata_valid", ScalarFormat.UInt(1)),
        NumericRecordField("capacity_available", ScalarFormat.UInt(1)),
        NumericRecordField("radius", ScalarFormat.UInt(63)),
        NumericRecordField("step", ScalarFormat.UInt(64))
      )
    )
    val rtlRequest = new Binary32OddLatticeRadiusRequest
    val rtlResult = new Binary32OddLatticeRadiusResult

    assert(rtlRequest.elements.keySet ==
      Set("coefficient", "binaryExponent", "blockScale"))
    assert(rtlRequest.coefficient.getWidth == 25)
    assert(rtlRequest.binaryExponent.getWidth == 9)
    assert(rtlRequest.blockScale.getWidth == 9)
    assert(rtlResult.elements.keySet ==
      Set("metadataValid", "capacityAvailable", "radius", "step"))
    assert(rtlResult.metadataValid.getWidth == 1)
    assert(rtlResult.capacityAvailable.getWidth == 1)
    assert(rtlResult.radius.getWidth == 63)
    assert(rtlResult.step.getWidth == 64)

    assert(Binary32OddLatticeRadiusDeriverContracts.requestPayload ==
      expectedRequest)
    assert(Binary32OddLatticeRadiusDeriverContracts.resultPayload ==
      expectedResult)
    assert(input(contract).payload == expectedRequest)
    assert(output(contract).payload == expectedResult)
    assert(expectedRequest.fields.map(_.format) == Vector(
      ScalarFormat.SInt(Binary32DyadicConstants.CoefficientBits),
      ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits),
      ScalarFormat.SInt(Binary32DyadicConstants.ExponentBits)
    ))
  }

  it should "model an elastic one-entry metadata request and result service" in {
    val contract = Binary32OddLatticeRadiusDeriverContracts.deriver
    val semantics = PortSemantics(
      role = PortRole.Metadata,
      transfer = TransferProtocol.ReadyValid,
      boundary = BoundarySemantics.Beat,
      ordering = OrderingSemantics.InOrder
    )

    assert(contract.schema.revision == SchemaRevision(1, 6))
    assert(contract.contractRevision == SchemaRevision(1, 0))
    assert(contract.identity == Binary32OddLatticeRadiusDeriverContracts.identity)
    assert(contract.category == ModuleCategory.ProtocolController)
    assert(contract.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(contract.inputs.map(_.name) == Vector("in"))
    assert(contract.outputs.map(_.name) == Vector("out"))
    assert(input(contract).semantics == semantics)
    assert(output(contract).semantics == semantics)
    assert(contract.stateScope == StateScope.Beat)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.elaborationParameters.isEmpty)
    assert(contract.numericOperationPolicy.isEmpty)
    assert(contract.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)

    val request = input(contract).description.toLowerCase
    val result = output(contract).description.toLowerCase
    assert(request.contains("empty one-entry reservation accepts immediately"))
    assert(request.contains("full reservation accepts only when"))
    assert(request.contains("prior result retires in the same cycle"))
    assert(result.contains("registered stable backpressured"))
    assert(result.contains("one-entry result remains stable"))
    assert(result.contains("replacement request is accepted in the same cycle"))
  }

  it should "lock the canonical metadata and independent capacity outcomes" in {
    val contract = Binary32OddLatticeRadiusDeriverContracts.deriver
    val request = input(contract).description.toLowerCase
    val result = output(contract).description.toLowerCase

    Vector(
      "coefficient in [1,0xffffff] and odd",
      "binary_exponent and block_scale each in [-149,127]",
      "highest-set-bit index at most 127"
    ).foreach(phrase => assert(request.contains(phrase), phrase + ": " + request))

    Vector(
      "malformed metadata produces metadata_valid=false",
      "capacity_available=false",
      "radius=0",
      "step=0",
      "well-formed request whose exact radius does not fit",
      "metadata_valid=true"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
  }

  it should "state the exact floor and odd-step formulas without codec claims" in {
    val contract = Binary32OddLatticeRadiusDeriverContracts.deriver
    val result = output(contract).description.toLowerCase

    Vector(
      "radius equals floor(e divided by two raised to block_scale) exactly",
      "step equals two times radius plus one",
      "nonzero odd uint64",
      "d>=0 requires d<63",
      "((2^63-1)>>d)",
      "d<0 right-shifts coefficient",
      "shift of 24 or more produces radius zero and step one",
      "introduces no default e",
      "not a sample quantizer",
      "reconstruction stage",
      "compressor",
      "decompressor",
      "whole-block proof",
      "codec error-bound guarantee",
      "raw-fallback decision"
    ).foreach(phrase => assert(result.contains(phrase), phrase + ": " + result))
    assert(contract.numericOperationPolicy.isEmpty)
    assert(contract.inverse.isEmpty)
  }

  it should "provide a deterministic parameterless factory with exact type compatibility" in {
    val first = Binary32OddLatticeRadiusDeriverContracts.deriver
    val second = Binary32OddLatticeRadiusDeriverContracts.deriver
    val firstInstance = ModuleInstanceIdentity.requireForContract("first", first)
    val secondInstance = ModuleInstanceIdentity.requireForContract("second", second)

    assert(first == second)
    assert(firstInstance.parameterSet.value == "none")
    assert(secondInstance.parameterSet.value == "none")
    assert(firstInstance.parameterSet.bindings.isEmpty)
    assert(secondInstance.parameterSet.bindings.isEmpty)
    assert(firstInstance.module == secondInstance.module)
    assert(firstInstance != secondInstance)
    assert(TypeCompatibility.payload(input(first).payload, input(second).payload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(output(first).payload, output(second).payload) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(input(first).payload, output(second).payload)
      .isInstanceOf[TypeCompatibility.Incompatible])

    val wrongScale = PayloadType.NumericRecord(
      Binary32OddLatticeRadiusDeriverContracts.requestSchema,
      Vector(
        NumericRecordField("coefficient", ScalarFormat.SInt(25)),
        NumericRecordField("binary_exponent", ScalarFormat.SInt(9)),
        NumericRecordField("block_scale", ScalarFormat.SInt(8))
      )
    )
    assert(TypeCompatibility.payload(input(first).payload, wrongScale)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }
}
