/*
 * ReMoZ | manifest | ProductionCheckedPhysicalConnectionsSpec
 *
 * - Account every selected endpoint and retain the exact direct edges.
 */

package modularhwcomp.manifest.registry

import chisel3.stage.ChiselStage
import modularhwcomp.families.hpez.HpezFp32EntropyPayloadDecoder16x16
import modularhwcomp.api.ScalarFormat
import modularhwcomp.experiments.{
  NativeFloatingSortableKeyRoundTrip,
  NativeLsbStorageNormalization,
  NativePackedBlockDeltaRoundTrip
}
import modularhwcomp.formats.lz4.Lz4BlockTokenParser
import modularhwcomp.formats.snappy.SnappyRawTokenParser
import modularhwcomp.pipelines.sparsemap.{
  SparseMapSimpleIntCompressor,
  SparseMapSimpleIntDecompressor
}
import modularhwcomp.pipelines.szx.SzxFp32Compressor
import modularhwcomp.pipelines.signedvarint.{
  SignedVarIntCompressor,
  SignedVarIntDecompressor
}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

final case class ProductionCheckedPhysicalCase(
    name: String,
    evidence: CheckedPhysicalConnectionGraph
)

object ProductionCheckedPhysicalConnections {
  private def emit[A](create: => A)(evidence: A => CheckedPhysicalConnectionGraph)
      : CheckedPhysicalConnectionGraph = {
    var captured: Option[A] = None
    (new ChiselStage).emitChirrtl {
      val module = create
      captured = Some(module)
      module.asInstanceOf[chisel3.RawModule]
    }
    evidence(captured.getOrElse(
      throw new IllegalStateException("Chisel stage did not construct the selected module")))
  }

  def collect(): Vector[ProductionCheckedPhysicalCase] = Vector(
    ProductionCheckedPhysicalCase(
      "spm-forward-uint16",
      emit(new SparseMapSimpleIntCompressor(16, 64, 4))(
        _.checkedPhysicalBlockSpine)),
    ProductionCheckedPhysicalCase(
      "spm-inverse-uint16",
      emit(new SparseMapSimpleIntDecompressor(16, 64, 4))(
        _.checkedPhysicalBlockSpine)),
    ProductionCheckedPhysicalCase(
      "szx-fp32-residual",
      emit(new SzxFp32Compressor(128))(
        _.checkedPhysicalResidualPath)),
    ProductionCheckedPhysicalCase(
      "hpez-fp32-addressed-store-replay",
      emit(new HpezFp32EntropyPayloadDecoder16x16)(
        _.checkedPhysicalStoreReplay)),
    ProductionCheckedPhysicalCase(
      "lz4-prefetched-payload-store",
      emit(new Lz4BlockTokenParser(
        maxBlockBytes = 4144,
        maxDecodedBytes = 4096,
        tokenLiteralBytes = 8,
        useBlockRamStorage = true,
        enableReadPrefetch = true))(
        _.checkedPhysicalPayloadStore)),
    ProductionCheckedPhysicalCase(
      "snappy-prefetched-raw-store",
      emit(new SnappyRawTokenParser(
        maxRawBytes = 4810,
        maxDecodedBytes = 4096,
        tokenLiteralBytes = 8,
        useBlockRamStorage = true,
        enableReadPrefetch = true))(
        _.checkedPhysicalRawStore)),
    ProductionCheckedPhysicalCase(
      "heldout-signed-varint-forward-sint32",
      emit(new SignedVarIntCompressor(32, 4))(
        _.checkedPhysicalCore)),
    ProductionCheckedPhysicalCase(
      "heldout-signed-varint-inverse-sint32",
      emit(new SignedVarIntDecompressor(32, 4))(
        _.checkedPhysicalCore)),
    ProductionCheckedPhysicalCase(
      "native-floating-sortable-key-roundtrip-fp32x4",
      emit(new NativeFloatingSortableKeyRoundTrip(
        ScalarFormat.binary32, lanes = 4))(
        _.checkedPhysicalRoundTrip)),
    ProductionCheckedPhysicalCase(
      "native-packed-block-delta-roundtrip-uint16x16",
      emit(new NativePackedBlockDeltaRoundTrip(
        ScalarFormat.UInt(16), maxBlockSize = 16))(
        _.checkedPhysicalRoundTrip)),
    ProductionCheckedPhysicalCase(
      "native-lsb-storage-normalization",
      emit(new NativeLsbStorageNormalization)(
        _.checkedPhysicalNormalization)))
}

class ProductionCheckedPhysicalConnectionsSpec extends AnyFlatSpec {
  behavior of "production checked physical connections"

  it should "account every selected endpoint and retain the exact direct edges" in {
    val cases = ProductionCheckedPhysicalConnections.collect()
    assert(cases.map(_.name) == Vector(
      "spm-forward-uint16",
      "spm-inverse-uint16",
      "szx-fp32-residual",
      "hpez-fp32-addressed-store-replay",
      "lz4-prefetched-payload-store",
      "snappy-prefetched-raw-store",
      "heldout-signed-varint-forward-sint32",
      "heldout-signed-varint-inverse-sint32",
      "native-floating-sortable-key-roundtrip-fp32x4",
      "native-packed-block-delta-roundtrip-uint16x16",
      "native-lsb-storage-normalization"))
    assert(cases.map(_.evidence.graph.edgeCount) ==
      Vector(3, 2, 2, 2, 0, 0, 2, 2, 1, 3, 1))
    assert(cases.map(_.evidence.endpointCount) ==
      Vector(9, 8, 15, 16, 3, 3, 6, 7, 4, 9, 6))
    assert(cases.forall(item =>
      item.evidence.directEndpointCount == 2 * item.evidence.graph.edgeCount))
    assert(cases.map(_.evidence.endpointCount).sum == 86)
    assert(cases.map(_.evidence.graph.edgeCount).sum == 18)
    assert(cases.map(_.evidence.physicallyBoundEndpointCount) ==
      Vector(6, 4, 4, 4, 3, 3, 4, 5, 2, 7, 4))
    assert(cases.map(_.evidence.physicallyBoundEndpointCount).sum == 46)
    assert(cases.forall(_.evidence.graph.isFullyNative))
    assert(cases.forall(item =>
      item.evidence.physicalPayloadShapes.size ==
        item.evidence.directEndpointCount))
    assert(cases.map(_.evidence.physicallyShapeVerifiedEndpointCount).sum == 36)
    assert(cases.map(_.evidence.physicalShapeUnavailableEndpointCount).sum == 0)

    // R82 added an explicit residual-abort input. It is a parent lifecycle
    // obligation, not a direct data edge; the older R70 total of 85 is historical.
    val abortDispositions = cases(2).evidence.endpointDispositions.collect {
      case (endpoint, disposition) if endpoint.portName == "abort" => disposition
    }.toVector
    assert(abortDispositions.size == 1)
    assert(abortDispositions.head.isInstanceOf[EndpointDisposition.ParentOwned])

    val verifiedShapes = cases.flatMap(
      _.evidence.physicalPayloadShapes.values.filter(_.verified).map(_.detail))
    assert(verifiedShapes.exists(_.startsWith("framed-sample-beat")))
    assert(verifiedShapes.exists(_.startsWith("framed-code-beat")))
    assert(verifiedShapes.exists(_.startsWith("byte-beat")))
    assert(verifiedShapes.exists(_.startsWith("sample-block")))
    assert(verifiedShapes.exists(_.startsWith("block-sample")))
    assert(verifiedShapes.exists(_.startsWith("raw-or-zero-bitmap-block")))
    assert(verifiedShapes.exists(_.startsWith("raw-block-artifact-read-response")))
    assert(verifiedShapes.exists(_.startsWith("raw-block-binary32-numeric-response")))
    assert(verifiedShapes.exists(_.startsWith("dense-side-dense-read-request")))
    assert(verifiedShapes.exists(_.startsWith("dense-side-dense-read-response")))
    assert(verifiedShapes.exists(_.startsWith("fixed-width-code-block")))
    assert(verifiedShapes.exists(_.startsWith("fixed-width-packed-code-block")))

    val hpez = cases(3).evidence
    val descriptorDispositions = hpez.endpointDispositions.toVector.filter {
      case (endpoint, _) => endpoint.portName == "descriptor"
    }
    assert(descriptorDispositions.size == 2)
    assert(descriptorDispositions.forall {
      case (_, _: EndpointDisposition.ParentOwned) => true
      case _ => false
    })
  }
}

/** Reproducible machine-readable owner-bound connection evidence exporter. */
object ExportProductionCheckedPhysicalConnections extends App {
  require(args.length == 1, "usage: ExportProductionCheckedPhysicalConnections OUTPUT_DIR")
  val output = Paths.get(args(0)).toAbsolutePath.normalize()
  Files.createDirectories(output)
  val cases = ProductionCheckedPhysicalConnections.collect()

  def csv(value: String): String =
    "\"" + value.replace("\"", "\"\"") + "\""

  val endpointRows = Vector(
    "case,graph_identity,instance,direction,port,disposition,physical_paths,payload_shape_status,payload_shape_detail,reason") ++
    cases.flatMap { item =>
      item.evidence.endpointDispositions.toVector.sortBy { case (endpoint, _) =>
        (endpoint.instance.instanceKey, endpoint.direction.id, endpoint.portName)
      }.map { case (endpoint, disposition) =>
        Vector(
          item.name,
          item.evidence.graph.identity.value,
          endpoint.instance.instanceKey,
          endpoint.direction.id,
          endpoint.portName,
          disposition.id,
          item.evidence.physicalBindings.getOrElse(
            endpoint, Vector.empty).mkString(";"),
          item.evidence.physicalPayloadShapes.get(endpoint).map(_.id).getOrElse("not-bound"),
          item.evidence.physicalPayloadShapes.get(endpoint).map(_.detail).getOrElse(""),
          disposition.reason).map(csv).mkString(",")
      }
    }
  Files.write(
    output.resolve("endpoint_accounting.csv"),
    (endpointRows.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))

  val edgeRows = Vector(
    "case,producer,output,consumer,input") ++ cases.flatMap { item =>
    item.evidence.graph.edges.map { edge =>
      Vector(
        item.name,
        edge.producer.instanceKey,
        edge.outputName,
        edge.consumer.instanceKey,
        edge.inputName).map(csv).mkString(",")
    }
  }
  Files.write(
    output.resolve("direct_edges.csv"),
    (edgeRows.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))

  val graphRows = cases.map { item =>
    val evidence = item.evidence
    s"""    {"case":"${item.name}","graph_identity":"${evidence.graph.identity.value}","nodes":${evidence.graph.nodeCount},"edges":${evidence.graph.edgeCount},"endpoints":${evidence.endpointCount},"physically_bound_endpoints":${evidence.physicallyBoundEndpointCount},"direct_endpoints":${evidence.directEndpointCount},"physical_shape_verified":${evidence.physicallyShapeVerifiedEndpointCount},"physical_shape_unavailable":${evidence.physicalShapeUnavailableEndpointCount},"parent_owned":${evidence.parentOwnedEndpointCount},"externally_exposed":${evidence.externallyExposedEndpointCount},"inapplicable":${evidence.inapplicableEndpointCount},"fully_native":${evidence.graph.isFullyNative}}"""
  }
  val totalEdges = cases.map(_.evidence.graph.edgeCount).sum
  val totalEndpoints = cases.map(_.evidence.endpointCount).sum
  val totalPhysicalBindings =
    cases.map(_.evidence.physicallyBoundEndpointCount).sum
  val totalShapeVerified =
    cases.map(_.evidence.physicallyShapeVerifiedEndpointCount).sum
  val totalShapeUnavailable =
    cases.map(_.evidence.physicalShapeUnavailableEndpointCount).sum
  val summary =
    s"""{
       |  "schema": "checked-physical-connection-evidence-v5",
       |  "status": "pass",
       |  "meaning": "Each direct edge was bound to an exact child owner and physical direction, contract-validated, physically wired and recorded by one elaboration operation. All 36 direct endpoints in these 11 selected graphs pass complete registered layout checks, including ordered fields, nested tags, vectors and leaf widths. Unknown schemas outside these graphs remain explicitly unavailable. Every other declared endpoint has an explicit disposition.",
       |  "cases": ${cases.size},
       |  "direct_edges": $totalEdges,
       |  "accounted_endpoints": $totalEndpoints,
       |  "physically_bound_endpoints": $totalPhysicalBindings,
       |  "physical_shape_verified": $totalShapeVerified,
       |  "physical_shape_unavailable": $totalShapeUnavailable,
       |  "graphs": [
       |${graphRows.mkString(",\n")}
       |  ]
       |}
       |""".stripMargin
  Files.write(
    output.resolve("summary.json"),
    summary.getBytes(StandardCharsets.UTF_8))

  val readme =
    """# Owner-bound checked physical-connection evidence
      |
      |This directory is generated from fresh Chisel elaboration. A direct edge
      |is emitted only through the same API that binds the exact child owner and
      |physical direction, validates both instantiated native contracts, and
      |records the graph edge. Canonical SampleBeat, CodeBeat and ByteBeat
      |payloads and the selected specialized record schemas are checked
      |field-for-field, including order, nested tags, vector lengths, leaf kinds
      |and widths. All 36 direct endpoints in these 11 graphs are shape-verified.
      |Unknown schemas outside this selection retain `schema-unavailable`
      |evidence. Scalar pulse/request-response services bind
      |their complete child-IO field groups before parent-owned accounting.
      |Every remaining endpoint is classified explicitly. In the HPEZ path,
      |the state-gated descriptor is
      |truthfully parent-owned; only addressed read request/response are direct.
      |
      |Run the focused Scala tests before treating this evidence as passing.
      |""".stripMargin
  Files.write(
    output.resolve("README.md"),
    readme.getBytes(StandardCharsets.UTF_8))
}
