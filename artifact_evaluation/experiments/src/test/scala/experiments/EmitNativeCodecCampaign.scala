/*
 * ReMoZ | experiments | EmitNativeCodecCampaign
 *
 * Generate the standalone cores and four wrapper variants.
 * - Keep the forward and inverse implementations fixed across wrappers.
 */

package modularhwcomp.experiments.nativecodec

import chisel3._
import modularhwcomp.pipelines.sparsemap.{SparseMapSimpleIntCompressor, SparseMapSimpleIntDecompressor}
import modularhwcomp.pipelines.szp.{SzpFp32Compressor, SzpFp32Decompressor}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Exact constructor inventory for the R72 bounded composition experiment.
  * Four wrapper variants plus unchanged standalone forward/inverse cores are
  * emitted independently. Physical synthesis/placement deltas are not a
  * declaration that OOC core costs add linearly inside a complete pipeline.
  */
object NativeCodecCampaign {
  case class Profile(id: String, top: String, parameters: String, role: String) {
    def json: String = s"""{"profile_id":"$id","module_type":"$top","parameters":$parameters,"top":"$top","rtl_directory":"emitted/$id","role":"$role"}"""
  }
  val root: Path = Paths.get(System.getProperty("user.dir")).getParent.resolve(
    sys.env.getOrElse("MODULAR_NATIVE_CODEC_OUTPUT",
      "evaluation/results/r72_native_composition_20261004"))
  val profiles = Vector(
    Profile("spm_u16_checked", "NativeSpmUInt16Composition",
      """{"checked":true,"sampleBits":16,"maxBlockSize":16,"codecBytes":1,"adapterBytes":4,"bufferEntries":2,"isolateReady":true}""", "checked-complete-wrapper"),
    Profile("spm_u16_plain", "NativeSpmUInt16Composition",
      """{"checked":false,"sampleBits":16,"maxBlockSize":16,"codecBytes":1,"adapterBytes":4,"bufferEntries":2,"isolateReady":true}""", "plain-identically-wired-wrapper"),
    Profile("szp_fp32_checked", "NativeSzpFp32Composition",
      """{"checked":true,"maxFrameSamples":128,"codecBytes":1,"adapterBytes":4,"bufferEntries":2,"isolateReady":true}""", "checked-complete-wrapper"),
    Profile("szp_fp32_plain", "NativeSzpFp32Composition",
      """{"checked":false,"maxFrameSamples":128,"codecBytes":1,"adapterBytes":4,"bufferEntries":2,"isolateReady":true}""", "plain-identically-wired-wrapper"),
    Profile("spm_u16_compressor", "SparseMapSimpleIntCompressor",
      """{"sampleBits":16,"maxBlockSize":16,"outBytes":1,"moduleId":600}""", "unchanged-standalone-forward-core"),
    Profile("spm_u16_decompressor", "SparseMapSimpleIntDecompressor",
      """{"sampleBits":16,"maxBlockSize":16,"inBytes":1,"moduleId":601}""", "unchanged-standalone-inverse-core"),
    Profile("szp_fp32_compressor", "SzpFp32Compressor",
      """{"maxFrameSamples":128,"outBytes":1,"moduleId":21328,"useSingleStageQuantizerConverter":false}""", "unchanged-standalone-forward-core"),
    Profile("szp_fp32_decompressor", "SzpFp32Decompressor",
      """{"maxFrameSamples":128,"inBytes":1,"moduleId":21329,"usePipelinedDequantizerMultiplier":false}""", "unchanged-standalone-inverse-core"))

  private def quoted(value: String): String = "\"" + value.replace("\\", "\\\\")
    .replace("\"", "\\\"").replace("\n", "\\n") + "\""
  private def graphJson(profile: String, evidence: NativeCodecGlue.Evidence): String = {
    val graph = evidence.connectedGraph
    val bindings = evidence.physicalBindings.toVector.sortBy(_._1.display).map { case (endpoint, paths) =>
      val shape = evidence.physicalPayloadShapes(endpoint)
      s"""{"endpoint":${quoted(endpoint.display)},"direction":${quoted(endpoint.direction.id)},"paths":[${paths.map(quoted).mkString(",")}],"verified":${shape.verified},"shape":${quoted(shape.detail)},"disposition":${quoted(graph.endpointDispositions(endpoint).id)},"origin":${quoted(evidence.origin(endpoint))}}"""
    }
    val edges = graph.graph.edges.map(e => s"""{"producer":${quoted(e.producer.instanceKey)},"output":${quoted(e.outputName)},"consumer":${quoted(e.consumer.instanceKey)},"input":${quoted(e.inputName)}}""")
    s"""{"profile_id":"$profile","identity":${quoted(graph.graph.identity.value)},"native_nodes":${graph.graph.nativeNodeCount},"edge_count":${graph.graph.edgeCount},"endpoint_count":${graph.endpointCount},"bound_endpoints":${evidence.boundEndpointCount},"shape_verified_endpoints":${evidence.shapeVerifiedEndpointCount},"schema_unavailable_endpoints":${evidence.shapeUnavailableEndpointCount},"connected_bound_endpoints":${graph.physicallyBoundEndpointCount},"connected_shape_verified_endpoints":${graph.physicallyShapeVerifiedEndpointCount},"strict_parent_external_bound_endpoints":${evidence.strictParentExternalEndpointCount},"parent_owned_endpoints":${graph.parentOwnedEndpointCount},"external_endpoints":${graph.externallyExposedEndpointCount},"edges":[${edges.mkString(",")}],"bindings":[${bindings.mkString(",")}]}"""
  }
  def publish(): Unit = {
    Files.createDirectories(root)
    Files.write(root.resolve("profiles.json"),
      (s"""{"schema_version":1,"experiment":"R72 strict complete production-codec compositions","new_public_modules":0,"scope":"two bounded complete reciprocal codecs and their generic external handoffs; no claim of universal private-wire migration","profiles":[${profiles.map(_.json).mkString(",")}]}\n""").getBytes(StandardCharsets.UTF_8))
  }
  def emit(): Unit = {
    publish()
    val graphs = scala.collection.mutable.ArrayBuffer.empty[String]
    profiles.foreach { p =>
      def construct(): Module = p.id match {
        case "spm_u16_checked" =>
          val module = new NativeSpmUInt16Composition(true)
          graphs += graphJson(p.id, module.checkedEvidence.get)
          module
        case "spm_u16_plain" => new NativeSpmUInt16Composition(false)
        case "szp_fp32_checked" =>
          val module = new NativeSzpFp32Composition(true)
          graphs += graphJson(p.id, module.checkedEvidence.get)
          module
        case "szp_fp32_plain" => new NativeSzpFp32Composition(false)
        case "spm_u16_compressor" => new SparseMapSimpleIntCompressor(16, 16, 1)
        case "spm_u16_decompressor" => new SparseMapSimpleIntDecompressor(16, 16, 1)
        case "szp_fp32_compressor" => new SzpFp32Compressor(128, 1)
        case "szp_fp32_decompressor" => new SzpFp32Decompressor(128, 1)
      }
      (new chisel3.stage.ChiselStage).emitVerilog(construct(),
        Array("--target-dir", root.resolve("emitted").resolve(p.id).toString))
    }
    val report = s"""{"schema_version":1,"strict_layout_mode":true,"graphs":[${graphs.mkString(",")}],"remaining_obligations":["caller commands both reciprocal children before presenting samples","caller provides compatible datatype/source count and legal block/error policy","caller checks and drains both retained terminal success results before the next frame","caller resets the complete wrapper on child error or abort; no cross-child recovery controller is claimed","production children validate their byte grammar and numeric policy","private production child wires are not universally migrated by these wrapper graphs","encoded/packed outputs are passive accepted-transfer taps, not stallable forks"]}\n"""
    Files.write(root.resolve("strict_graphs.json"), report.getBytes(StandardCharsets.UTF_8))
  }
}

object EmitNativeCodecCampaign extends App {
  NativeCodecCampaign.emit()
}
