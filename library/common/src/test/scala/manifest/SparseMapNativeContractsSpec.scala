/*
 * ReMoZ | manifest | SparseMapNativeContractsSpec
 *
 * - Publish reciprocal exact block and complete-codec contracts.
 * - Bind the complete SPM1 format to datatype and block capacity.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public SPM contributor example to truthful native boundaries. */
class SparseMapNativeContractsSpec extends AnyFlatSpec {
  behavior of "SPM native contracts and instance graphs"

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

  it should "publish reciprocal exact block and complete-codec contracts" in {
    val blockWrite = SparseMapNativeContracts.blockSerializer(UInt16, 64)
    val blockRead = SparseMapNativeContracts.blockParser(UInt16, 64)
    val compress = SparseMapNativeContracts.compressor(UInt16, 64, 4)
    val decompress = SparseMapNativeContracts.decompressor(UInt16, 64, 4)

    val registry = ModuleRegistry.build(Vector(
      RegistryEntry(blockWrite),
      RegistryEntry(blockRead),
      RegistryEntry(compress),
      RegistryEntry(decompress)
    )).fold(
      issues => fail(issues.map(issue =>
        s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

    assert(blockWrite.inverse.contains(blockRead.identity))
    assert(blockRead.inverse.contains(blockWrite.identity))
    assert(compress.inverse.contains(decompress.identity))
    assert(decompress.inverse.contains(compress.identity))
    assert(registry.connect(compress.identity, "out", decompress.identity, "in").isRight)

    Vector(blockWrite, blockRead, compress, decompress).foreach { contract =>
      assert(contract.legacy.isEmpty)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(ContractSchema.latestModuleContract.accepts(contract.schema).isRight)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
    assert(blockWrite.reuseScope == ReuseScope.FormatBoundary("sparsemap"))
    assert(compress.reuseScope == ReuseScope.PipelineRecipe("sparsemap"))
  }

  it should "bind the complete SPM1 format to datatype and block capacity" in {
    val uint16 = SparseMapNativeContracts.compressor(UInt16, 64, 4)
    val sint16 = SparseMapNativeContracts.decompressor(
      ScalarFormat.SInt(16), 64, 4)
    val uint32 = SparseMapNativeContracts.decompressor(
      ScalarFormat.UInt(32), 64, 4)
    val uint16Block32 = SparseMapNativeContracts.decompressor(UInt16, 32, 4)

    assert(output(uint16, "out").payload == PayloadType.Bytes(
      4,
      Some("modularhwcomp.format.spm1.uint16.block-64")
    ))
    Vector(sint16, uint32, uint16Block32).foreach { sink =>
      val compatibility = TypeCompatibility.ports(
        output(uint16, "out"), input(sink, "in"))
      assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
      assert(!compatibility.directlyConnectable)
    }
  }

  it should "build fully native forward, inverse, and complete pair graphs" in {
    val forward = requireGraph(SparseMapInstanceGraphs.forwardBody(UInt16, 64))
    val inverse = requireGraph(SparseMapInstanceGraphs.inverseBody(UInt16, 64))
    val pair = requireGraph(SparseMapInstanceGraphs.codecPair(UInt16, 64, 4))

    assert(forward.isFullyNative)
    assert(forward.nodeCount == 4)
    assert(forward.edgeCount == 3)
    assert(forward.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "compressor.scheduler.out->compressor.collector.in",
      "compressor.collector.out->compressor.zero-bitmap-splitter.in",
      "compressor.zero-bitmap-splitter.out->compressor.block-serializer.in"
    ))

    assert(inverse.isFullyNative)
    assert(inverse.nodeCount == 3)
    assert(inverse.edgeCount == 2)
    assert(inverse.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "decompressor.block-parser.out->decompressor.zero-bitmap-joiner.in",
      "decompressor.zero-bitmap-joiner.out->decompressor.expander.in"
    ))

    assert(pair.isFullyNative)
    assert(pair.nodeCount == 2)
    assert(pair.edgeCount == 1)
    assert(pair.edges.head.producer.instanceKey == "compressor")
    assert(pair.edges.head.consumer.instanceKey == "decompressor")
  }

  it should "keep reusable primitives generic and SPM framing specialized" in {
    val reusable = Vector(
      BlockOrchestrationContracts.scheduler(UInt16, 64),
      BlockOrchestrationContracts.collector(UInt16, 64),
      ZeroBitmapContracts.splitter(UInt16, 64),
      BytePackingContracts.packer(
        4,
        Some(SparseMapNativeContracts.frameFormatIdentity(UInt16, 64))
      ),
      BytePackingContracts.unpacker(
        4,
        Some(SparseMapNativeContracts.frameFormatIdentity(UInt16, 64))
      ),
      ZeroBitmapContracts.joiner(UInt16, 64),
      BlockOrchestrationContracts.expander(UInt16, 64)
    )
    reusable.foreach(contract =>
      assert(contract.reuseScope == ReuseScope.GenericPrimitive))
    assert(SparseMapNativeContracts.blockSerializer(UInt16, 64).reuseScope ==
      ReuseScope.FormatBoundary("sparsemap"))
    assert(SparseMapNativeContracts.compressor(UInt16, 64, 4).reuseScope ==
      ReuseScope.PipelineRecipe("sparsemap"))
  }

  it should "reject unsupported floating, width, block, and bus profiles" in {
    assertThrows[IllegalArgumentException](
      SparseMapNativeContracts.compressor(ScalarFormat.binary16, 64, 4)
    )
    assertThrows[IllegalArgumentException](
      SparseMapNativeContracts.compressor(ScalarFormat.UInt(7), 64, 4)
    )
    assertThrows[IllegalArgumentException](
      SparseMapNativeContracts.compressor(UInt16, 0, 4)
    )
    assertThrows[IllegalArgumentException](
      SparseMapNativeContracts.compressor(UInt16, 256, 4)
    )
    assertThrows[IllegalArgumentException](
      SparseMapNativeContracts.compressor(UInt16, 64, 0)
    )
  }
}
