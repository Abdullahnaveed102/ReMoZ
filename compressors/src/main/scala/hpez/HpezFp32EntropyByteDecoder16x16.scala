/*
 * ReMoZ | hpez | HpezFp32EntropyByteDecoder16x16
 *
 * - Inputs: cfg (HpezFp32EntropyByteDecodeConfig), treeBytes (ByteBeat), entropyBytes
 *   (ByteBeat).
 * - Outputs: out (EntropySymbolBeat), complete (UInt), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.coding.HuffmanTreeMsbByteDecoder
import modularhwcomp.formats.blockoffsethuffman.{
  BlockOffsetHuffmanTreeParser
}
import modularhwcomp.protocol._

/** Narrow header-derived command for one HPEZ compact entropy record. */
class HpezFp32EntropyByteDecodeConfig extends Bundle {
  val frameId = UInt(16.W)
  val leafCount = UInt(9.W)
  val treeByteCount = UInt(10.W)
  val entropyBitCount = UInt(13.W)
  val entropyByteCount = UInt(10.W)
}

/**
  * Exact reciprocal of HPEZ's compact Huffman tree and entropy-byte boundary.
  *
  * The enclosing HPEZ container supplies the five narrow counts. A reusable
  * validating compact-tree parser converts bytes into forward-child nodes,
  * which directly load the reusable streamed-tree MSB Huffman decoder. The
  * output is the original 256-entry UInt16 quantization-index stream; raw
  * unpredictable FP32 values are joined and reconstructed by the next layer.
  */
class HpezFp32EntropyByteDecoder16x16 extends Module {
  private val FrameSamples = 256
  private val MaxEntries = 256
  private val MaxNodes = 2 * MaxEntries - 1
  private val MaxCodeBits = 16
  private val MaxEntropyBits = FrameSamples * MaxCodeBits
  private val MaxEntropyBytes = (MaxEntropyBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HpezFp32EntropyByteDecodeConfig))
    val treeBytes = Flipped(Decoupled(new ByteBeat(1)))
    val entropyBytes = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new EntropySymbolBeat(16))
    val complete = Valid(UInt(16.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val treeParser = withReset(childReset) {
    Module(new BlockOffsetHuffmanTreeParser(
      sampleBits = 16,
      maxFrameSymbols = FrameSamples,
      maxCodeEntries = MaxEntries,
      maxCodeBits = MaxCodeBits,
      frameIdBits = 16,
      symbolBits = 16))
  }
  private val entropyDecoder = withReset(childReset) {
    Module(new HuffmanTreeMsbByteDecoder(
      symbolBits = 16,
      maxFrameSymbols = FrameSamples,
      maxNodes = MaxNodes,
      maxBytes = MaxEntropyBytes,
      frameIdBits = 16))
  }

  private val activeReg = RegInit(false.B)
  private val configReg = Reg(new HpezFp32EntropyByteDecodeConfig)
  private val errorPendingReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private val expectedTreeBytes =
    ((io.cfg.bits.leafCount << 2) - 1.U)
  private val expectedEntropyBytes =
    (io.cfg.bits.entropyBitCount + 7.U) >> 3
  private val configInvalid =
    io.cfg.bits.leafCount === 0.U ||
      io.cfg.bits.leafCount > MaxEntries.U ||
      io.cfg.bits.treeByteCount =/= expectedTreeBytes ||
      io.cfg.bits.entropyBitCount === 0.U ||
      io.cfg.bits.entropyBitCount > MaxEntropyBits.U ||
      io.cfg.bits.entropyByteCount =/= expectedEntropyBytes ||
      io.cfg.bits.entropyByteCount > MaxEntropyBytes.U

  treeParser.io.cfg.valid :=
    io.cfg.valid && !activeReg && !configInvalid
  treeParser.io.cfg.bits.frameId := io.cfg.bits.frameId
  treeParser.io.cfg.bits.symbolCount := FrameSamples.U
  treeParser.io.cfg.bits.leafCount := io.cfg.bits.leafCount
  treeParser.io.cfg.bits.treeBytes := io.cfg.bits.treeByteCount
  io.cfg.ready := !activeReg && Mux(
    io.cfg.valid && configInvalid,
    true.B,
    treeParser.io.cfg.ready)

  when(io.cfg.fire) {
    when(configInvalid) {
      errorPendingReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.cfg.bits
      activeReg := true.B
    }
  }

  treeParser.io.in <> io.treeBytes
  entropyDecoder.io.cfg.valid := treeParser.io.info.valid
  entropyDecoder.io.cfg.bits.frameId := treeParser.io.info.bits.frameId
  entropyDecoder.io.cfg.bits.symbolCount :=
    treeParser.io.info.bits.symbolCount
  entropyDecoder.io.cfg.bits.nodeCount := treeParser.io.info.bits.nodeCount
  entropyDecoder.io.cfg.bits.byteCount := configReg.entropyByteCount
  entropyDecoder.io.cfg.bits.bitCount := configReg.entropyBitCount
  treeParser.io.info.ready := entropyDecoder.io.cfg.ready
  entropyDecoder.io.node <> treeParser.io.node
  entropyDecoder.io.in <> io.entropyBytes
  io.out <> entropyDecoder.io.out

  private val outputComplete = io.out.fire && io.out.bits.frameEnd
  when(outputComplete) {
    activeReg := false.B
  }
  io.complete.valid := outputComplete
  io.complete.bits := configReg.frameId

  private val childErrors = Seq(
    treeParser.io.error,
    entropyDecoder.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))

  abortChildrenReg := false.B
  when(childError) {
    errorPendingReg := true.B
    errorStatusReg := childErrorStatus
  }
  when(errorPendingReg) {
    abortChildrenReg := true.B
    activeReg := false.B
    errorPendingReg := false.B
  }

  io.error.valid := errorPendingReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || errorPendingReg || abortChildrenReg
}

object EmitHpezFp32EntropyByteDecoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyByteDecoder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_byte_decoder16x16"))
}
