/*
 * ReMoZ | manifest | ZstdCompressedBackendContractsSpec
 *
 * - Publish reciprocal schema-valid scalar-byte format boundaries.
 * - Bind both qualified sources without claiming libzstd byte identity.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.schema.{PayloadType, PortRole}
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the external compressed-Zstd backend behind one canonical boundary. */
class ZstdCompressedBackendContractsSpec extends AnyFlatSpec {
  behavior of "compressed Zstandard backend contracts"

  it should "publish reciprocal schema-valid scalar-byte format boundaries" in {
    val encoder = ZstdCompressedBackendContracts.encoder
    val decoder = ZstdCompressedBackendContracts.decoder

    assert(encoder.inverse.contains(decoder.identity))
    assert(decoder.inverse.contains(encoder.identity))
    assert(encoder.reuseScope == ReuseScope.FormatBoundary("zstd"))
    assert(decoder.reuseScope == ReuseScope.FormatBoundary("zstd"))
    assert(encoder.ports.find(_.name == "out").get.payload ==
      decoder.ports.find(_.name == "in").get.payload)
    assert(encoder.ports.find(_.name == "in").get.payload ==
      decoder.ports.find(_.name == "out").get.payload)

    encoder.ports.filter(_.semantics.role == PortRole.Data).foreach { port =>
      val bytes = port.payload.asInstanceOf[PayloadType.Bytes]
      assert(bytes.bytesPerBeat == 1)
    }
    decoder.ports.filter(_.semantics.role == PortRole.Data).foreach { port =>
      val bytes = port.payload.asInstanceOf[PayloadType.Bytes]
      assert(bytes.bytesPerBeat == 1)
    }

    assert(CategoryContractPolicy.validate(encoder).isEmpty,
      CategoryContractPolicy.validate(encoder).mkString("; "))
    assert(CategoryContractPolicy.validate(decoder).isEmpty,
      CategoryContractPolicy.validate(decoder).mkString("; "))
  }

  it should "bind both qualified sources without claiming libzstd byte identity" in {
    val encoderParameters =
      ZstdCompressedBackendContracts.encoder.elaborationParameters
        .map(binding => binding.name -> binding.value).toMap
    val decoderParameters =
      ZstdCompressedBackendContracts.decoder.elaborationParameters
        .map(binding => binding.name -> binding.value).toMap

    assert(encoderParameters("backend") ==
      "amd-vitis-zstd-compress-core")
    assert(decoderParameters("backend") ==
      "amd-vitis-zstd-decompress-stream")
    assert(encoderParameters("physical-input") ==
      "data8-plus-strobe1")
    assert(decoderParameters("physical-output") ==
      "data64-plus-mask8")
    assert(encoderParameters("qualified-fmax-mhz") == "304.97")
    assert(decoderParameters("qualified-fmax-mhz") == "303.40")
    assert(encoderParameters("qualified-route-repeats") == "2")
    assert(decoderParameters("qualified-route-repeats") == "2")
    assert(encoderParameters("source-tag") == "v2022-1-update3")
    assert(decoderParameters("source-commit") ==
      "1204c74cf86ff1e54e0933849328cb9ef7ae7fa6")
    assert(ZstdCompressedBackendContracts.encoder.displayName.contains(
      "RFC 8878"))
  }
  it should "publish one fully native reciprocal data edge" in {
    val graph = ZstdCompressedBackendInstanceGraphs.roundTrip().fold(
      issues => fail(issues.mkString("; ")),
      identity
    )

    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.isFullyNative)
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName
    ) == Vector("encoder.out->decoder.in"))
  }

}
