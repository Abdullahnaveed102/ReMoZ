/*
 * ReMoZ | manifest | DeltaVarIntNativeGraphSpec
 *
 * - Declare exact SampleBeat, CodeBeat, and width-bounded ULEB shapes.
 * - Accept all six native contracts under category and inverse rules.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class DeltaVarIntNativeGraphSpec extends AnyFlatSpec {
  behavior of "the native Delta-VarInt primitive data-path graph"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  private def requireGraph(
      result: Either[
        Vector[modularhwcomp.manifest.registry.ModuleInstanceGraphIssue],
        modularhwcomp.manifest.registry.ModuleInstanceGraph
      ]
  ): modularhwcomp.manifest.registry.ModuleInstanceGraph =
    result.fold(
      issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
      identity
    )

  it should "declare exact SampleBeat, CodeBeat, and width-bounded ULEB shapes" in {
    val delta = DeltaVarIntContracts.deltaEncoder(32)
    val zigzag = DeltaVarIntContracts.zigZagEncoder(33)
    val uleb = DeltaVarIntContracts.uleb128Encoder(33)

    assert(input(delta, "in").payload == PayloadType.Scalar(
      ScalarFormat.SInt(32),
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
    assert(output(delta, "out").payload == PayloadType.Scalar(
      ScalarFormat.SInt(33),
      envelope = ScalarEnvelope.FramedCodeBeat
    ))
    assert(input(zigzag, "in").payload == output(delta, "out").payload)
    assert(output(zigzag, "out").payload == PayloadType.Scalar(
      ScalarFormat.UInt(33),
      envelope = ScalarEnvelope.FramedCodeBeat
    ))
    assert(input(uleb, "in").payload == output(zigzag, "out").payload)
    assert(output(uleb, "out").payload == PayloadType.Bytes(
      1,
      Some("modularhwcomp.format.uleb128.uint-33")
    ))
    assert(uleb.maxOutputPerInput.contains(5))

    val decoder = DeltaVarIntContracts.uleb128Decoder(33)
    val error = output(decoder, "error")
    assert(decoder.outputs.map(_.name) == Vector("out", "error"))
    assert(error.payload == PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(error.semantics.role == PortRole.Status)
    assert(error.semantics.transfer == TransferProtocol.ValidPulse)
  }

  it should "accept all six native contracts under category and inverse rules" in {
    val contracts = Seq(
      DeltaVarIntContracts.deltaEncoder(32),
      DeltaVarIntContracts.deltaDecoder(32),
      DeltaVarIntContracts.zigZagEncoder(33),
      DeltaVarIntContracts.zigZagDecoder(33),
      DeltaVarIntContracts.uleb128Encoder(33),
      DeltaVarIntContracts.uleb128Decoder(33)
    )

    contracts.foreach(contract => assert(
      CategoryContractPolicy.validate(contract).isEmpty,
      s"category policy rejected ${contract.identity}"
    ))
    assert(ModuleRegistry.build(contracts.map(RegistryEntry(_))).isRight)
  }

  it should "build the two four-node paths and the eight-node round trip" in {
    val compressor = requireGraph(DeltaVarIntInstanceGraphs.compressor(32, 4))
    val decompressor = requireGraph(DeltaVarIntInstanceGraphs.decompressor(32, 4))
    val roundTrip = requireGraph(DeltaVarIntInstanceGraphs.roundTrip(32, 4))

    assert(compressor.nodeCount == 4 && compressor.edgeCount == 3)
    assert(decompressor.nodeCount == 4 && decompressor.edgeCount == 3)
    assert(roundTrip.nodeCount == 8 && roundTrip.edgeCount == 7)
    assert(compressor.isFullyNative)
    assert(decompressor.isFullyNative)
    assert(roundTrip.isFullyNative)
    assert(roundTrip.nativeNodeCount == 8)
    assert(roundTrip.legacyNodeCount == 0)
  }

  it should "reject equal-width physical-envelope and ULEB-format substitutions" in {
    val codeBeat = PayloadType.Scalar(
      ScalarFormat.SInt(33),
      envelope = ScalarEnvelope.FramedCodeBeat
    )
    val sampleBeat = PayloadType.Scalar(
      ScalarFormat.SInt(33),
      envelope = ScalarEnvelope.FramedSampleBeat
    )
    val uleb33 = PayloadType.Bytes(
      1,
      Some(DeltaVarIntContracts.uleb128FormatIdentity(33))
    )
    val uleb17 = PayloadType.Bytes(
      1,
      Some(DeltaVarIntContracts.uleb128FormatIdentity(17))
    )

    assert(TypeCompatibility.payload(codeBeat, sampleBeat)
      .isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(TypeCompatibility.payload(uleb33, uleb17)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "retain the complete top-level RTL width limits" in {
    assertThrows[IllegalArgumentException] {
      DeltaVarIntInstanceGraphs.roundTrip(7, 4)
    }
    assertThrows[IllegalArgumentException] {
      DeltaVarIntInstanceGraphs.roundTrip(65, 4)
    }
    assertThrows[IllegalArgumentException] {
      DeltaVarIntInstanceGraphs.roundTrip(32, 0)
    }
  }
}
