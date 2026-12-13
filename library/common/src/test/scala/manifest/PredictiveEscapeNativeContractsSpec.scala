/*
 * ReMoZ | manifest | PredictiveEscapeNativeContractsSpec
 *
 * - Publish reciprocal bounded complete-codec contracts.
 * - Bind PEH1 identity to type and structural capacities.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the heavy PEH contributor example to truthful native boundaries. */
class PredictiveEscapeNativeContractsSpec extends AnyFlatSpec {
  behavior of "PEH native contracts and instance graphs"
  private val UInt16 = ScalarFormat.UInt(16)

  private def graph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(i => s"${i.code}: ${i.message}").mkString("; ")),
    identity
  )
  private def in(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").get
  private def out(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").get

  it should "publish reciprocal bounded complete-codec contracts" in {
    val compressor = PredictiveEscapeNativeContracts.compressor(
      UInt16, 4096, 128, 127, 1)
    val decompressor = PredictiveEscapeNativeContracts.decompressor(
      UInt16, 4096, 128, 127, 1)
    val registry = ModuleRegistry.build(Vector(
      RegistryEntry(compressor), RegistryEntry(decompressor)
    )).fold(issues => fail(issues.mkString("; ")), identity)

    assert(compressor.inverse.contains(decompressor.identity))
    assert(decompressor.inverse.contains(compressor.identity))
    assert(registry.connect(
      compressor.identity, "out", decompressor.identity, "in").isRight)
    Vector(compressor, decompressor).foreach { contract =>
      assert(contract.legacy.isEmpty)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(contract.correctness ==
        CorrectnessClass.AbsoluteErrorBound("runtime E"))
      assert(contract.reuseScope ==
        ReuseScope.PipelineRecipe("predictiveescapehuffman"))
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
  }

  it should "bind PEH1 identity to type and structural capacities" in {
    val source = PredictiveEscapeNativeContracts.compressor(
      UInt16, 4096, 128, 127, 1)
    assert(out(source).payload == PayloadType.Bytes(
      1,
      Some("modularhwcomp.format.peh1.uint16.frame-4096.codes-128.depth-127")
    ))
    Vector(
      PredictiveEscapeNativeContracts.decompressor(
        ScalarFormat.SInt(16), 4096, 128, 127, 1),
      PredictiveEscapeNativeContracts.decompressor(
        ScalarFormat.UInt(32), 4096, 128, 127, 1),
      PredictiveEscapeNativeContracts.decompressor(
        UInt16, 2048, 128, 127, 1),
      PredictiveEscapeNativeContracts.decompressor(
        UInt16, 4096, 64, 127, 1)
    ).foreach(sink =>
      assert(!TypeCompatibility.ports(out(source), in(sink)).directlyConnectable))
  }

  it should "publish only the truthful complete-pair edge" in {
    val pair = graph(PredictiveEscapeInstanceGraphs.codecPair(
      UInt16, 4096, 128, 127, 1))
    assert(pair.isFullyNative)
    assert(pair.nodeCount == 2 && pair.edgeCount == 1)
    assert(pair.edges.head.producer.instanceKey == "compressor")
    assert(pair.edges.head.consumer.instanceKey == "decompressor")
  }

  it should "retain separately proven reusable subsystem graphs" in {
    val denseSide = graph(DenseSideInstanceGraphs.splitJoin(7, 16))
    val artifact = graph(
      SparseHuffmanArtifactInstanceGraphs.validatedTreeToCodebook(
        7, 4096, 128, 127))
    val prefix = graph(
      MsbHuffmanInstanceGraphs.addressedFramedPrefixPackSpine(
        7, 4096, 128, 127))
    assert(denseSide.isFullyNative && denseSide.edgeCount == 2)
    assert(artifact.isFullyNative && artifact.edgeCount == 2)
    assert(prefix.isFullyNative && prefix.edgeCount == 1)
  }

  it should "reject a byte-compatible but semantically different format" in {
    val peh = PredictiveEscapeNativeContracts.compressor(
      UInt16, 4096, 128, 127, 1)
    val szx = SzxNativeContracts.decompressor(UInt16, 64, 1)
    val compatibility = TypeCompatibility.ports(out(peh), in(szx))
    assert(!compatibility.directlyConnectable)
    assert(compatibility.isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "accept implemented integer types and reject bad profiles" in {
    Vector(
      ScalarFormat.UInt(8), ScalarFormat.UInt(16), ScalarFormat.UInt(32),
      ScalarFormat.SInt(8), ScalarFormat.SInt(16), ScalarFormat.SInt(32)
    ).foreach(format => PredictiveEscapeNativeContracts.compressor(
      format, 64, 16, 15, 1))
    assertThrows[IllegalArgumentException](
      PredictiveEscapeNativeContracts.compressor(
        ScalarFormat.binary32, 64, 16, 15, 1))
    assertThrows[IllegalArgumentException](
      PredictiveEscapeNativeContracts.compressor(UInt16, 1, 2, 1, 1))
    assertThrows[IllegalArgumentException](
      PredictiveEscapeNativeContracts.compressor(UInt16, 64, 129, 127, 1))
    assertThrows[IllegalArgumentException](
      PredictiveEscapeNativeContracts.compressor(UInt16, 64, 16, 14, 1))
    assertThrows[IllegalArgumentException](
      PredictiveEscapeNativeContracts.compressor(UInt16, 64, 16, 15, 0))
  }
}
