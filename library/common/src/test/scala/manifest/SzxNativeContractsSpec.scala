/*
 * ReMoZ | manifest | SzxNativeContractsSpec
 *
 * - Publish bounded reciprocal complete-codec contracts.
 * - Bind ZXI1 identity to width and block capacity.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the SZx contributor example to its implemented native boundaries. */
class SzxNativeContractsSpec extends AnyFlatSpec {
  behavior of "SZx native contracts and instance graphs"

  private val UInt16 = ScalarFormat.UInt(16)

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output $name")
    )

  it should "publish bounded reciprocal complete-codec contracts" in {
    val serializer = SzxNativeContracts.offsetBlockSerializer(UInt16, 64)
    val parser = SzxNativeContracts.blockParser(UInt16, 64)
    val compressor = SzxNativeContracts.compressor(UInt16, 64, 4)
    val decompressor = SzxNativeContracts.decompressor(UInt16, 64, 4)

    val registry = ModuleRegistry.build(Vector(
      RegistryEntry(serializer),
      RegistryEntry(parser),
      RegistryEntry(compressor),
      RegistryEntry(decompressor)
    )).fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(registry.connect(
      compressor.identity, "out", decompressor.identity, "in").isRight)

    Vector(serializer, parser, compressor, decompressor).foreach { contract =>
      assert(contract.legacy.isEmpty)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(ContractSchema.latestModuleContract.accepts(
        contract.schema).isRight)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
    assert(serializer.correctness == CorrectnessClass.Exact)
    assert(parser.correctness == CorrectnessClass.Exact)
    assert(compressor.correctness ==
      CorrectnessClass.AbsoluteErrorBound("floor(quantStep/2)"))
    assert(decompressor.correctness == compressor.correctness)
  }

  it should "bind ZXI1 identity to width and block capacity" in {
    val source = SzxNativeContracts.compressor(UInt16, 64, 4)
    val uint8 = SzxNativeContracts.decompressor(
      ScalarFormat.UInt(8), 64, 4)
    val uint32 = SzxNativeContracts.decompressor(
      ScalarFormat.UInt(32), 64, 4)
    val block32 = SzxNativeContracts.decompressor(UInt16, 32, 4)

    assert(output(source, "out").payload == PayloadType.Bytes(
      4,
      Some("modularhwcomp.format.zxi1.uint16.block-64")
    ))
    Vector(uint8, uint32, block32).foreach { sink =>
      val compatibility = TypeCompatibility.ports(
        output(source, "out"), input(sink, "in"))
      assert(!compatibility.directlyConnectable)
    }
  }

  it should "build native forward inverse and complete-pair graphs" in {
    val forward = requireGraph(SzxInstanceGraphs.forwardBody(UInt16, 64))
    val inverse = requireGraph(SzxInstanceGraphs.inverseBody(UInt16, 64))
    val pair = requireGraph(SzxInstanceGraphs.codecPair(UInt16, 64, 4))

    assert(forward.isFullyNative)
    assert(forward.nodeCount == 5)
    assert(forward.edgeCount == 4)
    assert(forward.edges.map(edge =>
      s"${edge.producer.instanceKey}->${edge.consumer.instanceKey}") ==
      Vector(
        "compressor.scheduler->compressor.collector",
        "compressor.collector->compressor.min-max",
        "compressor.min-max->compressor.rounded-step-quantizer",
        "compressor.rounded-step-quantizer->compressor.offset-block-serializer"
      ))

    assert(inverse.isFullyNative)
    assert(inverse.nodeCount == 4)
    assert(inverse.edgeCount == 3)
    assert(inverse.edges.map(edge =>
      s"${edge.producer.instanceKey}->${edge.consumer.instanceKey}") ==
      Vector(
        "decompressor.block-parser->decompressor.fixed-width-unpacker",
        "decompressor.fixed-width-unpacker->decompressor.rounded-step-dequantizer",
        "decompressor.rounded-step-dequantizer->decompressor.expander"
      ))

    assert(pair.isFullyNative)
    assert(pair.nodeCount == 2)
    assert(pair.edgeCount == 1)
  }

  it should "reject a same-width code block with the wrong semantic meaning" in {
    val quantizer =
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64)
    val exactOffsetPacker =
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(UInt16, 64)
    val compatibility = TypeCompatibility.ports(
      output(quantizer, "out"), input(exactOffsetPacker, "in"))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "keep generic arithmetic reusable and ZXI1 framing specialized" in {
    Vector(
      BlockOrchestrationContracts.scheduler(UInt16, 64),
      BlockOrchestrationContracts.collector(UInt16, 64),
      ExactBlockBitPackingContracts.sequentialBlockMinMax(UInt16, 64),
      BoundedLossyQuantizationContracts
        .parallelIterativeBlockStepQuantizer(UInt16, 64),
      ExactBlockBitPackingContracts.serialFixedWidthBlockUnpacker(
        UInt16,
        64,
        codeMeaning =
          BoundedLossyQuantizationContracts.RoundedBlockMinimumStep.codeMeaning,
        baseMeaning =
          BoundedLossyQuantizationContracts.RoundedBlockMinimumStep.baseMeaning
      ),
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16, 64),
      BlockOrchestrationContracts.expander(UInt16, 64)
    ).foreach(contract =>
      assert(contract.reuseScope == ReuseScope.GenericPrimitive))
    assert(SzxNativeContracts.offsetBlockSerializer(UInt16, 64).reuseScope ==
      ReuseScope.FormatBoundary("szx"))
    assert(SzxNativeContracts.compressor(UInt16, 64, 4).reuseScope ==
      ReuseScope.PipelineRecipe("szx"))
  }

  it should "reject signed floating unsupported-width block and bus profiles" in {
    assertThrows[IllegalArgumentException](
      SzxNativeContracts.compressor(ScalarFormat.SInt(16), 64, 4))
    assertThrows[IllegalArgumentException](
      SzxNativeContracts.compressor(ScalarFormat.binary16, 64, 4))
    assertThrows[IllegalArgumentException](
      SzxNativeContracts.compressor(ScalarFormat.UInt(7), 64, 4))
    assertThrows[IllegalArgumentException](
      SzxNativeContracts.compressor(UInt16, 0, 4))
    assertThrows[IllegalArgumentException](
      SzxNativeContracts.compressor(UInt16, 64, 0))
  }
}
