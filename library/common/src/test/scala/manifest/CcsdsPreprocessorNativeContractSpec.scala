/*
 * ReMoZ | manifest | CcsdsPreprocessorNativeContractSpec
 *
 * - Derive distinct UInt, SInt, prediction-error, and mapped payloads.
 * - Lock reciprocal identities, state, stalls, and exactness.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the typed native boundaries and the complete reusable data graph. */
class CcsdsPreprocessorNativeContractSpec extends AnyFlatSpec {
  behavior of "CCSDS preprocessor native contracts"

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  private def port(
      contract: ModuleContract,
      direction: PortDirection,
      name: String
  ): PortContract = contract.ports.find(item =>
    item.direction == direction && item.name == name).getOrElse(
    fail(s"${contract.identity} has no $direction port $name"))

  it should "derive distinct UInt, SInt, prediction-error, and mapped payloads" in {
    Vector[ScalarFormat.IntegerFormat](
      ScalarFormat.UInt(16), ScalarFormat.SInt(16)).foreach { format =>
      val predictor = CcsdsPreprocessorContracts.unitDelayEncoder(format)
      val reconstructor = CcsdsPreprocessorContracts.unitDelayDecoder(format)
      val mapper = CcsdsPreprocessorContracts.boundaryMapper(format)
      val unmapper = CcsdsPreprocessorContracts.boundaryUnmapper(format)

      val samples = PayloadType.Scalar(
        format, envelope = ScalarEnvelope.FramedSampleBeat)
      val sourceParameter = Vector(
        RecordParameterBinding("source-format", format.canonicalName))
      val errors = PayloadType.FramedNumericRecord(
        "modularhwcomp.record.unit-delay-prediction-error",
        Vector(NumericRecordField("code", ScalarFormat.SInt(17))),
        lanes = 1,
        parameters = sourceParameter)
      val mapped = PayloadType.FramedNumericRecord(
        "modularhwcomp.record.ccsds-boundary-mapped-error",
        Vector(NumericRecordField("code", ScalarFormat.UInt(16))),
        lanes = 1,
        parameters = sourceParameter)

      assert(port(predictor, PortDirection.Input, "in").payload == samples)
      assert(port(predictor, PortDirection.Output, "out").payload == errors)
      assert(port(mapper, PortDirection.Input, "in").payload == errors)
      assert(port(mapper, PortDirection.Output, "out").payload == mapped)
      assert(port(unmapper, PortDirection.Input, "in").payload == mapped)
      assert(port(unmapper, PortDirection.Output, "out").payload == errors)
      assert(port(reconstructor, PortDirection.Input, "in").payload == errors)
      assert(port(reconstructor, PortDirection.Output, "out").payload == samples)
    }
  }

  it should "lock reciprocal identities, state, stalls, and exactness" in {
    val format = ScalarFormat.UInt(16)
    val contracts = Vector(
      CcsdsPreprocessorContracts.unitDelayEncoder(format),
      CcsdsPreprocessorContracts.unitDelayDecoder(format),
      CcsdsPreprocessorContracts.boundaryMapper(format),
      CcsdsPreprocessorContracts.boundaryUnmapper(format)
    )

    contracts.foreach { contract =>
      assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.FullyStallable)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.elaborationParameters.map(item => item.name -> item.value).toMap ==
        Map("format" -> "uint16", "lanes" -> "1"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        s"${contract.identity}: ${CategoryContractPolicy.validate(contract)}")
    }

    assert(contracts(0).inverse.contains(contracts(1).identity))
    assert(contracts(1).inverse.contains(contracts(0).identity))
    assert(contracts(2).inverse.contains(contracts(3).identity))
    assert(contracts(3).inverse.contains(contracts(2).identity))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "build a fully native four-node typed round trip" in {
    val graph = requireGraph(
      CcsdsPreprocessorContracts.roundTrip(ScalarFormat.UInt(16)))
    val edges = graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}")

    assert(graph.identity == CcsdsPreprocessorContracts.roundTripIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 3)
    assert(graph.nativeNodeCount == 4)
    assert(graph.isFullyNative)
    assert(edges == Vector(
      "predictor.out->mapper.in",
      "mapper.out->unmapper.in",
      "unmapper.out->reconstructor.in"
    ))
  }

  it should "publish the exact generic Rice/raw analyzer decision contract" in {
    val contract = CcsdsPreprocessorContracts.optionCostAnalyzer(
      ScalarFormat.UInt(16), 64, 13, 4)
    val input = port(contract, PortDirection.Input, "in")
    val output = port(contract, PortDirection.Output, "out")
    val bindings = output.payload.asInstanceOf[PayloadType.Record]
      .parameters.map(item => item.name -> item.value).toMap

    assert(input.payload == CcsdsPreprocessorContracts.mappedPayload(
      ScalarFormat.UInt(16)))
    assert(output.payload.asInstanceOf[PayloadType.Record].schemaIdentity ==
      CcsdsPreprocessorContracts.optionCostResultSchema)
    assert(bindings("field-00") == "sample-count-uint7")
    assert(bindings("field-01") == "mapped-count-uint7")
    assert(bindings("field-02") == "raw-bits-uint22")
    assert(bindings("field-06") == "selected-k-uint4")
    assert(bindings("split-tie-rule") == "smallest-k")
    assert(bindings("raw-tie-rule") == "raw-wins-equality-with-best-split")
    assert(bindings("selected-k-raw-rule") == "canonical-zero")

    assert(contract.category == ModuleCategory.BitstreamEntropy)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(CategoryContractPolicy.validate(contract).isEmpty,
      CategoryContractPolicy.validate(contract).mkString("; "))
    assert(ModuleRegistry.build(Vector(RegistryEntry(contract))).isRight)
  }

  it should "build a fully native one-way option-analysis path" in {
    val graph = requireGraph(CcsdsPreprocessorContracts.optionAnalysisPath(
      ScalarFormat.UInt(16), 64, 13, 4))
    val edges = graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}")

    assert(graph.identity == CcsdsPreprocessorContracts.optionAnalysisPathIdentity)
    assert(graph.nodeCount == 3)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 3)
    assert(graph.isFullyNative)
    assert(edges == Vector(
      "predictor.out->mapper.in",
      "mapper.out->analyzer.in"
    ))
  }

  it should "reject implicit datatype and width substitutions" in {
    val uint16 = CcsdsPreprocessorContracts.unitDelayEncoder(
      ScalarFormat.UInt(16))
    val sint16 = CcsdsPreprocessorContracts.unitDelayDecoder(
      ScalarFormat.SInt(16))
    val uint8 = CcsdsPreprocessorContracts.unitDelayDecoder(
      ScalarFormat.UInt(8))

    assert(TypeCompatibility.ports(
      port(uint16, PortDirection.Output, "out"),
      port(sint16, PortDirection.Input, "in")
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.ports(
      port(uint16, PortDirection.Output, "out"),
      port(uint8, PortDirection.Input, "in")
    ).isInstanceOf[TypeCompatibility.Incompatible])

    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.unitDelayEncoder(ScalarFormat.UInt(1)))
    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.boundaryMapper(ScalarFormat.UInt(33)))
    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.boundaryMapper(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.boundaryMapper(null))
    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.optionCostAnalyzer(
        ScalarFormat.UInt(16), 64, 16, 4))
    assertThrows[IllegalArgumentException](
      CcsdsPreprocessorContracts.optionCostAnalyzer(
        ScalarFormat.binary32, 64, 13, 4))
  }
}
