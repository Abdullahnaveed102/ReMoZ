/*
 * ReMoZ | coding | HuffmanMsbByteDecoder
 *
 * - Inputs: codebook (HuffmanCodebook), cfg (EntropyByteCountConfig), in (ByteBeat).
 * - Outputs: out (EntropySymbolBeat), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Decodes an MSB-first byte payload when only its byte and symbol counts exist.
  *
  * This is the natural inverse boundary for formats such as SZ3: the codebook
  * supplies the exact decoded symbol count, while a separate command supplies
  * the physical entropy-byte count. The decoder walks one bit per cycle, stops
  * only after the configured final symbol, and requires that symbol to end in
  * the final physical byte with every remaining low bit equal to zero.
  */
class HuffmanMsbByteDecoder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
  require(maxBytes >= 1)
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val codeLengthBits = log2Ceil(maxCodeBits + 1)
  private val byteCountBits = log2Ceil(maxBytes + 1)

  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )))
    val cfg = Flipped(Decoupled(
      new EntropyByteCountConfig(maxBytes, frameIdBits)
    ))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val codebookReg = Reg(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val byteCountReg = Reg(UInt(byteCountBits.W))
  val acceptedBytesReg = RegInit(0.U(byteCountBits.W))
  val byteReg = RegInit(0.U(8.W))
  val byteFinalReg = RegInit(false.B)
  val bitIndexReg = RegInit(0.U(3.W))
  val byteActiveReg = RegInit(false.B)
  val decodedCountReg = RegInit(0.U(symbolCountBits.W))
  val prefixReg = RegInit(0.U(maxCodeBits.W))
  val prefixLengthReg = RegInit(0.U(codeLengthBits.W))
  val outReg = Reg(new EntropySymbolBeat(symbolBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val incomingCodebookValid = HuffmanCodebookChecks.valid(
    io.codebook.bits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  )
  val incomingConfigValid =
    io.cfg.bits.byteCount =/= 0.U &&
      io.cfg.bits.byteCount <= maxBytes.U
  val identityValid =
    io.codebook.bits.frameId === io.cfg.bits.frameId
  val pairReady =
    !activeReg && !byteActiveReg && !outValidReg
  val pairFire =
    io.codebook.valid && io.cfg.valid && pairReady

  io.codebook.ready := io.cfg.valid && pairReady
  io.cfg.ready := io.codebook.valid && pairReady

  val expectedByteStart = acceptedBytesReg === 0.U
  val expectedByteEnd =
    acceptedBytesReg + 1.U === byteCountReg
  val byteMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedByteStart ||
      io.in.bits.frameEnd =/= expectedByteEnd

  io.in.ready := activeReg && !byteActiveReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  val currentBit = byteReg(7.U - bitIndexReg)
  val prefixNext =
    ((prefixReg << 1) | currentBit.asUInt)(maxCodeBits - 1, 0)
  val prefixLengthNext = prefixLengthReg + 1.U
  val exactMatches = VecInit((0 until maxCodeEntries).map { index =>
    val entry = codebookReg.entries(index)
    index.U < codebookReg.entryCount &&
      entry.bitLength === prefixLengthNext &&
      entry.code === prefixNext
  })
  val prefixMatches = VecInit((0 until maxCodeEntries).map { index =>
    val entry = codebookReg.entries(index)
    val active = index.U < codebookReg.entryCount
    val longEnough = entry.bitLength >= prefixLengthNext
    val entryPrefix =
      entry.code >> (entry.bitLength - prefixLengthNext)
    active && longEnough && entryPrefix === prefixNext
  })
  val exactMatchFound = exactMatches.asUInt.orR
  val prefixPossible = prefixMatches.asUInt.orR
  val matchedSymbol =
    Mux1H(exactMatches, codebookReg.entries.map(_.symbol))
  val decodedCountNext = decodedCountReg + 1.U
  val finalSymbol =
    decodedCountNext === codebookReg.symbolCount
  val bitsAfterCurrent = 7.U - bitIndexReg
  val paddingMaskWide =
    (1.U(9.W) << bitsAfterCurrent) - 1.U
  val paddingNonZero =
    (byteReg & paddingMaskWide(7, 0)).orR

  when(pairFire) {
    val codebookMalformed = !incomingCodebookValid
    val configMalformed = !incomingConfigValid || !identityValid
    when(codebookMalformed || configMalformed) {
      activeReg := false.B
      byteActiveReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(
        codebookMalformed,
        StreamStatus.UnsupportedConfig,
        StreamStatus.ProtocolViolation
      )
    }.otherwise {
      codebookReg := io.codebook.bits
      byteCountReg := io.cfg.bits.byteCount
      acceptedBytesReg := 0.U
      bitIndexReg := 0.U
      decodedCountReg := 0.U
      prefixReg := 0.U
      prefixLengthReg := 0.U
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    when(byteMalformed) {
      activeReg := false.B
      byteActiveReg := false.B
      prefixReg := 0.U
      prefixLengthReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      byteReg := io.in.bits.data(7, 0)
      byteFinalReg := io.in.bits.frameEnd
      bitIndexReg := 0.U
      byteActiveReg := true.B
      acceptedBytesReg := acceptedBytesReg + 1.U
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.frameEnd) {
      activeReg := false.B
    }
  }

  when(activeReg && byteActiveReg && !outValidReg) {
    val finalMalformed =
      exactMatchFound && finalSymbol &&
        (!byteFinalReg || paddingNonZero)
    val earlyPhysicalEnd =
      exactMatchFound && !finalSymbol &&
        byteFinalReg && bitIndexReg === 7.U
    val prefixMalformed =
      !exactMatchFound &&
        (!prefixPossible || (byteFinalReg && bitIndexReg === 7.U))
    val malformed =
      finalMalformed || earlyPhysicalEnd || prefixMalformed

    when(malformed) {
      activeReg := false.B
      byteActiveReg := false.B
      prefixReg := 0.U
      prefixLengthReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.elsewhen(exactMatchFound) {
      outReg.symbol := matchedSymbol
      outReg.frameStart := decodedCountReg === 0.U
      outReg.frameEnd := finalSymbol
      outValidReg := true.B
      decodedCountReg := decodedCountNext
      prefixReg := 0.U
      prefixLengthReg := 0.U
      when(finalSymbol || bitIndexReg === 7.U) {
        byteActiveReg := false.B
        bitIndexReg := 0.U
      }.otherwise {
        bitIndexReg := bitIndexReg + 1.U
      }
    }.otherwise {
      prefixReg := prefixNext
      prefixLengthReg := prefixLengthNext
      when(bitIndexReg === 7.U) {
        byteActiveReg := false.B
        bitIndexReg := 0.U
      }.otherwise {
        bitIndexReg := bitIndexReg + 1.U
      }
    }
  }
}

object EmitHuffmanMsbByteDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanMsbByteDecoder(16, 64, 16, 16, 128),
    Array("--target-dir", "build/huffman_msb_byte_decoder")
  )
}
