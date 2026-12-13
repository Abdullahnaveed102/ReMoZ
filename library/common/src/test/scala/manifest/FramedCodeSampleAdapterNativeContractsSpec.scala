/*
 * ReMoZ | manifest | FramedCodeSampleAdapterNativeContractsSpec
 *
 * - Publish exact generic reciprocal SInt64 boundaries.
 * - Connect directly to the generic SInt64 little-endian transport.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleInstanceEdge, ModuleInstanceEntry, ModuleInstanceGraph, ModuleInstanceIdentity}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Proves strict reciprocal contracts and the intended serializer connection. */
class FramedCodeSampleAdapterNativeContractsSpec extends AnyFlatSpec {
  behavior of "framed code/sample adapter contracts"

  it should "publish exact generic reciprocal SInt64 boundaries" in {
    val format = ScalarFormat.SInt(64)
    val forward = FramedCodeSampleAdapterContracts.codeToSample(format)
    val inverse = FramedCodeSampleAdapterContracts.sampleToCode(format)
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(forward.reuseScope == ReuseScope.GenericPrimitive)
    assert(inverse.reuseScope == ReuseScope.GenericPrimitive)
    assert(forward.inputs.head.payload == PayloadType.Scalar(
      format, 1, ScalarEnvelope.FramedCodeBeat))
    assert(forward.outputs.head.payload == PayloadType.Scalar(
      format, 1, ScalarEnvelope.FramedSampleBeat))
    assert(CategoryContractPolicy.validate(forward).isEmpty)
    assert(CategoryContractPolicy.validate(inverse).isEmpty)
  }

  it should "connect directly to the generic SInt64 little-endian transport" in {
    val format = ScalarFormat.SInt(64)
    val adapter = FramedCodeSampleAdapterContracts.codeToSample(format)
    val serializer = ScalarFormatTransportContracts.serializer(format)
    def entry(key: String, contract: ModuleContract) = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)
    val a = entry("envelope", adapter)
    val s = entry("serialize", serializer)
    val graph = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid("modularhwcomp.test.code-byte-boundary"),
      Vector(a, s),
      Vector(ModuleInstanceEdge(a.identity, "out", s.identity, "in")))
    assert(graph.isRight, graph.left.toOption.getOrElse(Vector.empty).mkString("; "))
  }
}
