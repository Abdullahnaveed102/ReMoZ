/*
 * ReMoZ | shared / qualification | R90DatatypeQualificationEmitters
 *
 * Usage: runMain ...EmitR90DatatypeProfile codec datatype direction directory.
 * - Methods: format, module.
 */

package modularhwcomp.pipelines.qualification

import chisel3.RawModule
import chisel3.stage.ChiselStage
import modularhwcomp.api.ScalarFormat
import modularhwcomp.pipelines.blockdeltapack._
import modularhwcomp.pipelines.blockoffsethuffman._
import modularhwcomp.pipelines.ccsds121._
import modularhwcomp.pipelines.lz4._
import modularhwcomp.pipelines.predictiveescapehuffman._
import modularhwcomp.pipelines.quantizedsparsemap._
import modularhwcomp.pipelines.snappy._
import modularhwcomp.pipelines.sparsemap._
import modularhwcomp.pipelines.streamvbyte._
import modularhwcomp.pipelines.sz3._
import modularhwcomp.pipelines.szx._

/** R90 exact current-source profiles. Existing emitter defaults are untouched.
  *
  * Byte-stored LZ tops bind sourceFormat at elaboration. Their public commands
  * count bytes (not scalar samples), and their unsigned ByteBeat transport
  * preserves signed/floating stored bits without numeric interpretation.
  * Block-spine codecs stream arbitrary frame counts through bounded 64-sample
  * blocks: they do not have a fictitious 4096-sample frame store.
  */
object R90DatatypeProfiles {
  def format(datatype: String): ScalarFormat = datatype match {
    case "uint8" => ScalarFormat.UInt(8)
    case "sint8" => ScalarFormat.SInt(8)
    case "uint16" => ScalarFormat.UInt(16)
    case "sint16" => ScalarFormat.SInt(16)
    case "uint32" => ScalarFormat.UInt(32)
    case "sint32" => ScalarFormat.SInt(32)
    case "ieee_binary16" => ScalarFormat.binary16
    case "bfloat16" => ScalarFormat.BFloat16
    case "ieee_binary32" => ScalarFormat.binary32
    case other => throw new IllegalArgumentException(other)
  }

  def module(codec: String, datatype: String, direction: String): RawModule = {
    val f = format(datatype)
    val bits = f.storageBits
    val signed = ScalarFormat.signedData(f)
    val encoder = direction == "encoder"
    require(encoder || direction == "decoder")
    codec match {
      case "bdp" => if (encoder)
        new BlockDeltaPackCompressor(bits, 64, 4, signed)
      else new BlockDeltaPackDecompressor(bits, 64, 4, signed)
      case "spm" => if (encoder)
        new SparseMapSimpleIntCompressor(bits, 64, 4)
      else new SparseMapSimpleIntDecompressor(bits, 64, 4)
      case "qsm" => if (encoder)
        new QuantizedSparseMapSimpleIntCompressor(bits, 64, 4, 8)
      else new QuantizedSparseMapSimpleIntDecompressor(bits, 64, 4, 4)
      case "zxi1" => if (encoder)
        new SzxSimpleIntCompressor(bits, 64, 4,
          dividerQuotientBitsPerCycle = 1, dividerEnableEarlyExit = true)
      else new SzxSimpleIntDecompressor(bits, 64, 4)
      case "ccsds121" => if (encoder)
        new Ccsds121IntegerCompressor(bits)
      else new Ccsds121IntegerDecompressor(bits)
      case "boh" => if (encoder)
        new BlockOffsetHuffmanCompressor(bits, 4096, 64,
          if (bits == 32) 32 else 128, 32, 4, signed,
          true, true, true, true)
      else new BlockOffsetHuffmanDecompressor(
        bits, 4096, 64, 128, 32, 4, signed, true)
      case "peh" => if (encoder)
        new PredictiveEscapeHuffmanCompressorAddressed(
          bits, signed, 4096, 128, 127, 1, 721, true, false,
          if (bits == 16) 3 else 2, true, true, false)
      else new PredictiveEscapeHuffmanDecompressorAddressed(
        bits, signed, 4096, 128, 127, 1, true)
      case "lz4" => if (encoder)
        new Lz4SimpleIntCompressor(4096, 8, 4096, 4,
          useBlockRamCandidateTable = true,
          useBlockRamCandidateMetadata = true,
          useRegisteredCompareBoundary = true,
          useBlockRamSourceStorage = true,
          useBlockRamContainerStorage = true,
          useDirectTokenBlockSerializer = true,
          useBlockRamFormatStorage = true,
          sourceFormat = Some(f))
      else new Lz4SimpleIntDecompressor(4096, 8, 4,
        useBlockRamHistory = true, registerParserInput = true,
        useDirectTokenParser = true, useBlockRamContainerStorage = true,
        useBlockRamFormatStorage = true, sourceFormat = Some(f))
      case "snappy" => if (encoder)
        new SnappySimpleIntCompressor(4096, 8, 4096, 4,
          useBlockRamCandidateTable = true,
          useBlockRamCandidateMetadata = true,
          useRegisteredCompareBoundary = true,
          useBlockRamSourceStorage = true,
          useBlockRamContainerStorage = true, sourceFormat = Some(f))
      else new SnappySimpleIntDecompressor(4096, 8, 4,
        useBlockRamHistory = true, registerParserInput = true,
        useDirectTokenParser = true, useBlockRamContainerStorage = true,
        useBlockRamFormatStorage = true, sourceFormat = Some(f))
      case "streamvbyte" => if (encoder)
        new StreamVByteSimpleIntCompressor(32, 4096, 4,
          useSynchronousGroupStorage = true,
          useExplicitBlockRamGroupStorage = true)
      else new StreamVByteSimpleIntDecompressor(32, 4096, 4,
        useSynchronousKeyStorage = true, useExplicitBlockRamKeyStorage = true)
      case "sz3" =>
        require(datatype == "ieee_binary32")
        if (encoder) new Sz3Binary32AmdCompressedZstdCompressor(
          4096, 49, 16, 32768)
        else new Sz3Binary32AmdCompressedZstdDecompressor(
          4096, 49, 16, 32768)
      case other => throw new IllegalArgumentException(other)
    }
  }
}

/** Usage: runMain ...EmitR90DatatypeProfile codec datatype direction directory */
object EmitR90DatatypeProfile extends App {
  require(args.length == 4, "codec datatype encoder|decoder target-directory")
  (new ChiselStage).emitVerilog(
    R90DatatypeProfiles.module(args(0), args(1), args(2)),
    Array("--target-dir", args(3)))
}
