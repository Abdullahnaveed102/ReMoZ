/*
 * ReMoZ | review | EmitR84GuidanceLzProfiles
 * Isolated emission of the existing selected 4096-byte guidance recipes.
 */

package modularhwcomp.review

import chisel3.stage.ChiselStage
import modularhwcomp.pipelines.lz4.{Lz4SimpleIntCompressor, Lz4SimpleIntDecompressor}
import modularhwcomp.pipelines.snappy.{SnappySimpleIntCompressor, SnappySimpleIntDecompressor}

/** Isolated emission of the existing selected 4096-byte guidance recipes.
  * No algorithm or production parameter is changed by this experiment.
  */
object EmitR84GuidanceLzProfiles extends App {
  require(args.length == 1, "supply an isolated output directory")
  val root = new java.io.File(args(0))
  require(!root.exists(), "refuse to overwrite an existing RTL snapshot")
  require(root.mkdirs(), "cannot create the RTL snapshot directory")
  (new ChiselStage).emitVerilog(new Lz4SimpleIntCompressor(
    maxFrameBytes = 4096, tokenLiteralBytes = 8, tableEntries = 4096, outBytes = 4,
    useBlockRamCandidateTable = true, useBlockRamCandidateMetadata = true,
    useRegisteredCompareBoundary = true, useBlockRamSourceStorage = true,
    useBlockRamContainerStorage = true, useDirectTokenBlockSerializer = true,
    useBlockRamFormatStorage = true
  ), Array("--target-dir", new java.io.File(root, "lz4_encode").getPath))
  (new ChiselStage).emitVerilog(new Lz4SimpleIntDecompressor(
    maxFrameBytes = 4096, tokenLiteralBytes = 8, inBytes = 4,
    useBlockRamHistory = true, registerParserInput = true,
    useDirectTokenParser = true, useBlockRamContainerStorage = true,
    useBlockRamFormatStorage = true
  ), Array("--target-dir", new java.io.File(root, "lz4_decode").getPath))
  (new ChiselStage).emitVerilog(new SnappySimpleIntCompressor(
    maxFrameBytes = 4096, tokenLiteralBytes = 8, tableEntries = 4096, outBytes = 4,
    useBlockRamCandidateTable = true, useBlockRamCandidateMetadata = true,
    useRegisteredCompareBoundary = true, useBlockRamSourceStorage = true,
    useBlockRamContainerStorage = true
  ), Array("--target-dir", new java.io.File(root, "snappy_encode").getPath))
  (new ChiselStage).emitVerilog(new SnappySimpleIntDecompressor(
    maxFrameBytes = 4096, tokenLiteralBytes = 8, inBytes = 4,
    useBlockRamHistory = true, registerParserInput = true,
    useDirectTokenParser = true, useBlockRamContainerStorage = true,
    useBlockRamFormatStorage = true
  ), Array("--target-dir", new java.io.File(root, "snappy_decode").getPath))
}
