/*
 * ReMoZ | manifest | Ccsds121IntegerCodecContractsSpec
 *
 * - Publish reciprocal native UInt8 UInt16 and UInt32 pairs.
 * - Derive legal Rice ranges and maximum bit capacity by width.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{ModuleRegistry, RegistryEntry}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contract-level checks for every width-only CCSDS profile. */
class Ccsds121IntegerCodecContractsSpec extends AnyFlatSpec {
  behavior of "Ccsds121IntegerCodecContracts"

  private def port(contract: ModuleContract, name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(fail(s"missing port $name"))

  it should "publish reciprocal native UInt8 UInt16 and UInt32 pairs" in {
    for (bits <- Seq(8, 16, 32)) {
      val forward = Ccsds121IntegerCodecContracts.compressor(bits)
      val inverse = Ccsds121IntegerCodecContracts.decompressor(bits)
      assert(forward.schema == ContractSchema.moduleContract17)
      assert(inverse.schema == ContractSchema.moduleContract17)
      assert(forward.correctness == CorrectnessClass.Exact)
      assert(inverse.correctness == CorrectnessClass.Exact)
      assert(forward.inverse.contains(inverse.identity))
      assert(inverse.inverse.contains(forward.identity))
      assert(port(forward, "in").payload ==
        PayloadType.Scalar(
          ScalarFormat.UInt(bits), 1, ScalarEnvelope.FramedSampleBeat))
      assert(port(forward, "out").payload == port(inverse, "in").payload)
      assert(port(forward, "in").payload == port(inverse, "out").payload)
      assert(CategoryContractPolicy.validate(forward).isEmpty)
      assert(CategoryContractPolicy.validate(inverse).isEmpty)
      assert(ModuleRegistry.build(Seq(
        RegistryEntry(forward), RegistryEntry(inverse))).isRight)
      val graph = Ccsds121IntegerCodecContracts.roundTrip(bits).fold(
        issues => fail(issues.mkString(", ")), identity)
      assert(graph.isFullyNative && graph.nodeCount == 2 &&
        graph.edgeCount == 1)
    }
  }

  it should "derive legal Rice ranges and maximum bit capacity by width" in {
    val expected = Map(
      8 -> ("split-k0-through-k7-and-raw", "33024"),
      16 -> ("split-k0-through-k13-and-raw", "65792"),
      32 -> ("split-k0-through-k13-and-raw", "131328"))
    for ((bits, (options, maxBits)) <- expected) {
      val bindings = Ccsds121IntegerCodecContracts.compressor(bits)
        .elaborationParameters.map(x => x.name -> x.value).toMap
      assert(bindings("format") == ScalarFormat.UInt(bits).canonicalName)
      assert(bindings("enabled-basic-options") == options)
      assert(bindings("max-logical-bits") == maxBits)
      assert(bindings("block-samples") == "64")
      assert(bindings("reference-interval-blocks") == "1")
    }
  }

  it should "reject widths that are not implemented by the complete graph" in {
    for (bits <- Seq(1, 7, 24, 64)) {
      assertThrows[IllegalArgumentException] {
        Ccsds121IntegerCodecContracts.compressor(bits)
      }
    }
  }
}
