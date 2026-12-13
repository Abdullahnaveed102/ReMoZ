/*
 * ReMoZ | manifest | Sz3Binary32StagedCodecNativeContractsSpec
 *
 * - Freeze the physical command, metadata, scalar, byte, and result shapes.
 * - Publish reciprocal schema-1.7 bounded forward and exact inverse contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{
  ByteBeat,
  FrameResult,
  SampleBeat,
  Sz3Binary32DecodedStagedFrameInfo,
  Sz3Binary32SampleToStagedConfig,
  Sz3StagedFrameInfo,
  Sz3StagedPayloadReadConfig
}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the public shape and semantic boundary of the binary32 staged pair. */
class Sz3Binary32StagedCodecNativeContractsSpec extends AnyFlatSpec {
  behavior of "native binary32 SZ3 staged codec contracts"

  private val MaxSamples = 64
  private val MaxCodeEntries = 16
  private val MaxCodeBits = 16
  private val MaxStagedBytes = 8192

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "freeze the physical command, metadata, scalar, byte, and result shapes" in {
    val cfg = new Sz3Binary32SampleToStagedConfig(MaxSamples)
    val encodedInfo = new Sz3StagedFrameInfo(MaxSamples, MaxStagedBytes)
    val readCfg = new Sz3StagedPayloadReadConfig(MaxStagedBytes)
    val decodedInfo = new Sz3Binary32DecodedStagedFrameInfo(MaxSamples)
    val sample = new SampleBeat(1, 32)
    val byte = new ByteBeat(1)
    val result = new FrameResult(1)

    assert(cfg.frameId.getWidth == 16)
    assert(cfg.sampleCount.getWidth == 7)
    assert(cfg.errorBoundBits.getWidth == 32)
    assert(encodedInfo.frameId.getWidth == 16)
    assert(encodedInfo.sampleCount.getWidth == 7)
    assert(encodedInfo.stagedByteCount.getWidth == 14)
    assert(readCfg.frameId.getWidth == 16)
    assert(readCfg.stagedByteCount.getWidth == 14)
    assert(decodedInfo.errorBoundBits.getWidth == 32)
    assert(sample.samples.head.getWidth == 32)
    assert(byte.data.getWidth == 8)
    assert(result.outputItems.length == 1)
  }

  it should "publish reciprocal schema-1.7 bounded forward and exact inverse contracts" in {
    val forward = Sz3Binary32StagedCodecContracts.compressor()
    val inverse = Sz3Binary32StagedCodecContracts.decompressor()
    Vector(forward, inverse).foreach { contract =>
      assert(contract.schema == ContractSchema.moduleContract17)
      assert(contract.category == ModuleCategory.FormatEncapsulation)
      assert(contract.interfaceProfile == InterfaceProfile.FormatBoundary)
      assert(contract.stateScope == StateScope.Frame)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.reuseScope == ReuseScope.FormatBoundary(
        "sz3-pre-zstd-staged-binary32"))
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString(", "))
    }
    assert(forward.correctness.isInstanceOf[
      CorrectnessClass.AbsoluteErrorBound])
    assert(inverse.correctness == CorrectnessClass.Exact)
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(forward), RegistryEntry(inverse))).isRight)
  }

  it should "bind the staged bytes to binary32 and connect exactly one data edge" in {
    val forward = Sz3Binary32StagedCodecContracts.compressor()
    val inverse = Sz3Binary32StagedCodecContracts.decompressor()
    val encoded = output(forward, "out")
    val consumed = input(inverse, "in")

    assert(input(forward, "in").payload == PayloadType.Scalar(
      ScalarFormat.binary32, 1, ScalarEnvelope.FramedSampleBeat))
    assert(encoded.payload == PayloadType.Bytes(
      1, Some(Sz3Binary32StagedCodecContracts.formatIdentity)))
    assert(encoded.payload == consumed.payload)
    assert(TypeCompatibility.ports(encoded, consumed) ==
      TypeCompatibility.Direct)

    val graph = Sz3Binary32StagedCodecInstanceGraphs.roundTrip().fold(
      issues => fail(issues.mkString("; ")), identity)
    assert(graph.identity == Sz3Binary32StagedCodecContracts.roundTripIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") ==
      Vector("compressor.out->decompressor.in"))
  }

  it should "lock the typed error-bound, raw-escape, validation, and release rules" in {
    val forward = Sz3Binary32StagedCodecContracts.compressor()
    val inverse = Sz3Binary32StagedCodecContracts.decompressor()
    val policy = forward.numericOperationPolicy.get

    assert(policy.rounding == RoundingMode.NearestTiesEven)
    assert(policy.errorGuarantee == ErrorGuarantee.Absolute)
    assert(policy.errorBoundSource.contains(
      ErrorBoundSource.ConfigurationField(
        Sz3Binary32StagedCodecContracts.configSchema,
        "error_bound_bits")))
    assert(policy.inputDomains == Vector(ScopedNumericInputDomain(
      NumericFieldReference("cfg", "error_bound_bits"),
      NumericInputDomain.PositiveFiniteNonzero)))
    assert(policy.rejectEnforcement.exists(_.fallback.contains(RejectFallback(
      "out", "modularhwcomp.fallback.sz3-exact-raw-staged-escape"))))

    val forwardText = forward.ports.map(_.description).mkString(" ").toLowerCase
    Vector("nonfinite", "raw 32-bit escapes", "sparse huffman",
      "not an external sz3 file", "count-before-byte").foreach(phrase =>
      assert(forwardText.contains(phrase), phrase))
    val inverseText = inverse.ports.map(_.description).mkString(" ").toLowerCase
    Vector("narrows exactly", "complete staged validation",
      "no metadata or sample").foreach(phrase =>
      assert(inverseText.contains(phrase), phrase))
  }

  it should "record the selected profile and enforce every elaboration bound" in {
    val parameters = Sz3Binary32StagedCodecContracts.compressor()
      .elaborationParameters.map(binding => binding.name -> binding.value).toMap
    assert(parameters("arithmetic-profile") == "numeric-ieee-binary32")
    assert(parameters("format") == ScalarFormat.binary32.canonicalName)
    assert(parameters("max-samples") == "64")
    assert(parameters("max-code-entries") == "16")
    assert(parameters("max-code-bits") == "16")
    assert(parameters("max-staged-bytes") == "8192")
    assert(parameters("module-id") == "482")
    assert(parameters("raw-escape-word-bits") == "32")

    Vector(0, 1, 4097).foreach { maxSamples =>
      assertThrows[IllegalArgumentException] {
        Sz3Binary32StagedCodecContracts.compressor(maxSamples = maxSamples)
      }
      assertThrows[IllegalArgumentException] {
        Sz3Binary32StagedCodecContracts.decompressor(maxSamples = maxSamples)
      }
    }
    assertThrows[IllegalArgumentException] {
      Sz3Binary32StagedCodecContracts.compressor(
        maxCodeEntries = 18, maxCodeBits = 16)
    }
    assertThrows[IllegalArgumentException] {
      Sz3Binary32StagedCodecContracts.compressor(maxStagedBytes = 694)
    }
    Vector(-1, 65536).foreach { moduleId =>
      assertThrows[IllegalArgumentException] {
        Sz3Binary32StagedCodecContracts.compressor(moduleId = moduleId)
      }
      assertThrows[IllegalArgumentException] {
        Sz3Binary32StagedCodecContracts.decompressor(moduleId = moduleId)
      }
    }
  }

  it should "admit the production-depth profile without changing its identity" in {
    val forward = Sz3Binary32StagedCodecContracts.compressor(
      maxSamples = 4096,
      maxCodeEntries = 16,
      maxCodeBits = 16,
      maxStagedBytes = 32768,
      moduleId = 484
    )
    val inverse = Sz3Binary32StagedCodecContracts.decompressor(
      maxSamples = 4096,
      maxCodeEntries = 16,
      maxCodeBits = 16,
      maxStagedBytes = 32768,
      moduleId = 485
    )

    assert(forward.identity ==
      Sz3Binary32StagedCodecContracts.compressorIdentity)
    assert(inverse.identity ==
      Sz3Binary32StagedCodecContracts.decompressorIdentity)
    assert(input(forward, "cfg").payload ==
      Sz3Binary32StagedCodecContracts.compressionConfig(4096))
    assert(output(forward, "info").payload ==
      Sz3Binary32StagedCodecContracts.encodedInfo(4096, 32768))
    assert(output(inverse, "info").payload ==
      Sz3Binary32StagedCodecContracts.decodedInfo(4096))

    val graph = Sz3Binary32StagedCodecInstanceGraphs.roundTrip(
      maxSamples = 4096,
      maxCodeEntries = 16,
      maxCodeBits = 16,
      maxStagedBytes = 32768,
      compressorModuleId = 484,
      decompressorModuleId = 485
    ).fold(issues => fail(issues.mkString("; ")), identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
  }
}
