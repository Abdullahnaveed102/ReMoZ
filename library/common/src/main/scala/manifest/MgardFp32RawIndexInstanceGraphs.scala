/*
 * ReMoZ | manifest | MgardFp32RawIndexInstanceGraphs
 *
 * Native MGARD graphs through the generic raw signed-index byte boundary.
 * - Methods: compressor, decompressor.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native MGARD graphs through the generic raw signed-index byte boundary. */
object MgardFp32RawIndexInstanceGraphs {
  val compressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-raw-index-compressor")
  val decompressorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.mgard.fp32-raw-index-decompressor")
  private val indexFormat = ScalarFormat.SInt(64)

  private def entry(key: String, contract: ModuleContract) =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def compressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val front = entry("front-end", MgardFp32FrontEndCodecContracts.compressor)
    val envelope = entry(
      "code-to-sample",
      FramedCodeSampleAdapterContracts.codeToSample(indexFormat))
    val serializer = entry(
      "serialize-indices",
      ScalarFormatTransportContracts.serializer(indexFormat))
    ModuleInstanceGraph.build(
      compressorIdentity,
      Vector(front, envelope, serializer),
      Vector(
        ModuleInstanceEdge(front.identity, "out", envelope.identity, "in"),
        ModuleInstanceEdge(envelope.identity, "out", serializer.identity, "in")))
  }

  def decompressor:
      Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val parser = entry(
      "parse-indices",
      ScalarFormatTransportContracts.parser(indexFormat))
    val envelope = entry(
      "sample-to-code",
      FramedCodeSampleAdapterContracts.sampleToCode(indexFormat))
    val front = entry("front-end", MgardFp32FrontEndCodecContracts.decompressor)
    ModuleInstanceGraph.build(
      decompressorIdentity,
      Vector(parser, envelope, front),
      Vector(
        ModuleInstanceEdge(parser.identity, "out", envelope.identity, "in"),
        ModuleInstanceEdge(envelope.identity, "out", front.identity, "in")))
  }
}
