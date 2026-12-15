/*
 * ReMoZ | coding | HuffmanPrefixDecoder, HuffmanPrefixEncoder
 *
 * Encode framed symbols one bit at a time, most significant bit first.
 * The decoder rejects impossible prefixes and checks the final symbol boundary.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared synthesizable validity checks for explicit bounded prefix codebooks. */
private[coding] object HuffmanCodebookChecks {
  def valid(
      codebook: HuffmanCodebook,
      maxFrameSymbols: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Bool = {
    val headerValid =
      codebook.symbolCount =/= 0.U &&
        codebook.symbolCount <= maxFrameSymbols.U &&
        codebook.entryCount =/= 0.U &&
        codebook.entryCount <= maxCodeEntries.U

    val laneValid = (0 until maxCodeEntries).map { i =>
      val entry = codebook.entries(i)
      val active = i.U < codebook.entryCount
      val activeValid =
        entry.bitLength =/= 0.U &&
          entry.bitLength <= maxCodeBits.U &&
          (entry.code >> entry.bitLength) === 0.U
      val inactiveCanonical =
        entry.symbol === 0.U &&
          entry.code === 0.U &&
          entry.bitLength === 0.U
      Mux(active, activeValid, inactiveCanonical)
    }.reduce(_ && _)

    val pairValid = (for {
      i <- 0 until maxCodeEntries
      j <- i + 1 until maxCodeEntries
    } yield {
      val a = codebook.entries(i)
      val b = codebook.entries(j)
      val bothActive =
        i.U < codebook.entryCount && j.U < codebook.entryCount
      val aIsShorter = a.bitLength <= b.bitLength
      val shorterCode = Mux(aIsShorter, a.code, b.code)
      val longerCode  = Mux(aIsShorter, b.code, a.code)
      val shorterLength = Mux(aIsShorter, a.bitLength, b.bitLength)
      val longerLength  = Mux(aIsShorter, b.bitLength, a.bitLength)
      val prefixConflict =
        (longerCode >> (longerLength - shorterLength)) === shorterCode
      !(bothActive && (a.symbol === b.symbol || prefixConflict))
    }).foldLeft(true.B)(_ && _)

    headerValid && laneValid && pairValid
  }
}

/**
  * Encodes framed unsigned symbols with an explicit bounded prefix codebook.
  *
  * Each code is emitted one bit per cycle, most-significant code bit first.
  * The deliberately narrow bit boundary avoids committing the entropy core to
  * a byte-reservoir architecture; a later generic packer can widen it without
  * changing symbol or codebook semantics.
  */
class HuffmanPrefixEncoder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val validateCodebook: Boolean = true
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val codeLengthBits = log2Ceil(maxCodeBits + 1)

  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val codeActiveReg     = RegInit(false.B)
  val codebookReg       = Reg(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val symbolPositionReg = RegInit(0.U(symbolCountBits.W))
  val codeReg           = Reg(UInt(maxCodeBits.W))
  val codeLengthReg     = Reg(UInt(codeLengthBits.W))
  val bitPositionReg    = RegInit(0.U(codeLengthBits.W))
  val codeStartsFrameReg = RegInit(false.B)
  val codeEndsFrameReg   = RegInit(false.B)

  // Standalone and externally connected encoders validate by default. A
  // composition whose sole producer already proves this exact contract may
  // disable the duplicate all-entry/pair scan at elaboration time.
  val incomingCodebookValid = if (validateCodebook) {
    HuffmanCodebookChecks.valid(
      io.codebook.bits, maxFrameSymbols, maxCodeEntries, maxCodeBits)
  } else {
    true.B
  }
  io.codebook.ready := !activeReg && !codeActiveReg
  val codebookError = io.codebook.fire && !incomingCodebookValid

  val symbolMatches = VecInit((0 until maxCodeEntries).map { i =>
    i.U < codebookReg.entryCount &&
      codebookReg.entries(i).symbol === io.in.bits.symbol
  })
  val symbolMatchFound = symbolMatches.asUInt.orR
  val matchedCode = Mux1H(
    symbolMatches,
    codebookReg.entries.map(_.code)
  )
  val matchedLength = Mux1H(
    symbolMatches,
    codebookReg.entries.map(_.bitLength)
  )

  val symbolNext = symbolPositionReg + 1.U
  val expectedStart = symbolPositionReg === 0.U
  val expectedEnd = symbolNext === codebookReg.symbolCount
  val symbolMarkerError =
    io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd
  val symbolError =
    io.in.fire && (!symbolMatchFound || symbolMarkerError)

  io.in.ready :=
    activeReg && !codeActiveReg &&
      symbolPositionReg < codebookReg.symbolCount

  val bitShift =
    codeLengthReg - 1.U - bitPositionReg
  io.out.valid := codeActiveReg
  io.out.bits.bit := (codeReg >> bitShift)(0)
  io.out.bits.frameStart :=
    codeStartsFrameReg && bitPositionReg === 0.U
  io.out.bits.frameEnd :=
    codeEndsFrameReg && bitPositionReg + 1.U === codeLengthReg

  io.error.valid := codebookError || symbolError
  io.error.bits := Mux(
    codebookError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )

  when(io.codebook.fire) {
    symbolPositionReg := 0.U
    bitPositionReg    := 0.U
    when(incomingCodebookValid) {
      codebookReg := io.codebook.bits
      activeReg   := true.B
    }.otherwise {
      activeReg := false.B
    }
  }

  when(io.in.fire) {
    when(symbolError) {
      activeReg     := false.B
      codeActiveReg := false.B
    }.otherwise {
      codeReg            := matchedCode
      codeLengthReg      := matchedLength
      bitPositionReg     := 0.U
      codeStartsFrameReg := expectedStart
      codeEndsFrameReg   := expectedEnd
      symbolPositionReg  := symbolNext
      codeActiveReg      := true.B
    }
  }

  when(io.out.fire) {
    when(bitPositionReg + 1.U === codeLengthReg) {
      bitPositionReg := 0.U
      codeActiveReg  := false.B
      when(codeEndsFrameReg) {
        activeReg := false.B
      }
    }.otherwise {
      bitPositionReg := bitPositionReg + 1.U
    }
  }
}

/**
  * Decodes an MSB-first bit stream using the same explicit prefix codebook.
  *
  * The decoder validates the codebook before accepting bits, rejects impossible
  * prefixes, and requires the physical frame end to coincide exactly with the
  * configured final symbol. A decoded symbol is reserved until accepted, so
  * downstream stalls cannot consume additional compressed bits.
  */
class HuffmanPrefixDecoder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeBits >= 1)
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val codeLengthBits = log2Ceil(maxCodeBits + 1)

  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val codebookReg       = Reg(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val decodedCountReg   = RegInit(0.U(symbolCountBits.W))
  val prefixReg         = RegInit(0.U(maxCodeBits.W))
  val prefixLengthReg   = RegInit(0.U(codeLengthBits.W))
  val outValidReg       = RegInit(false.B)
  val outReg            = Reg(new EntropySymbolBeat(symbolBits))

  val incomingCodebookValid = HuffmanCodebookChecks.valid(
    io.codebook.bits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  )
  io.codebook.ready := !activeReg && !outValidReg
  val codebookError = io.codebook.fire && !incomingCodebookValid

  val prefixNext =
    ((prefixReg << 1) | io.in.bits.bit.asUInt)(maxCodeBits - 1, 0)
  val prefixLengthNext = prefixLengthReg + 1.U

  val exactMatches = VecInit((0 until maxCodeEntries).map { i =>
    val entry = codebookReg.entries(i)
    i.U < codebookReg.entryCount &&
      entry.bitLength === prefixLengthNext &&
      entry.code === prefixNext
  })
  val prefixMatches = VecInit((0 until maxCodeEntries).map { i =>
    val entry = codebookReg.entries(i)
    val active = i.U < codebookReg.entryCount
    val longEnough = entry.bitLength >= prefixLengthNext
    val entryPrefix =
      entry.code >> (entry.bitLength - prefixLengthNext)
    active && longEnough && entryPrefix === prefixNext
  })
  val exactMatchFound = exactMatches.asUInt.orR
  val prefixPossible  = prefixMatches.asUInt.orR
  val matchedSymbol = Mux1H(
    exactMatches,
    codebookReg.entries.map(_.symbol)
  )

  val decodedCountNext = decodedCountReg + 1.U
  val finalSymbol = decodedCountNext === codebookReg.symbolCount
  val expectedBitStart =
    decodedCountReg === 0.U && prefixLengthReg === 0.U
  val startMarkerError =
    io.in.bits.frameStart =/= expectedBitStart
  val endMarkerError = Mux(
    exactMatchFound,
    io.in.bits.frameEnd =/= finalSymbol,
    io.in.bits.frameEnd
  )
  val bitError =
    io.in.fire &&
      (startMarkerError || !prefixPossible || endMarkerError)

  io.in.ready := activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits  := outReg

  io.error.valid := codebookError || bitError
  io.error.bits := Mux(
    codebookError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.MalformedStream
  )

  when(io.codebook.fire) {
    decodedCountReg := 0.U
    prefixReg       := 0.U
    prefixLengthReg := 0.U
    when(incomingCodebookValid) {
      codebookReg := io.codebook.bits
      activeReg   := true.B
    }.otherwise {
      activeReg := false.B
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.frameEnd) {
      activeReg := false.B
    }
  }

  when(io.in.fire) {
    when(bitError) {
      activeReg       := false.B
      prefixReg       := 0.U
      prefixLengthReg := 0.U
    }.elsewhen(exactMatchFound) {
      outReg.symbol     := matchedSymbol
      outReg.frameStart := decodedCountReg === 0.U
      outReg.frameEnd   := finalSymbol
      outValidReg       := true.B
      decodedCountReg   := decodedCountNext
      prefixReg         := 0.U
      prefixLengthReg   := 0.U
    }.otherwise {
      prefixReg       := prefixNext
      prefixLengthReg := prefixLengthNext
    }
  }
}

/** Emits the one-bit-per-cycle generic Huffman encoder baseline. */
object EmitHuffmanPrefixEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixEncoder(16, 64, 16, 16),
    Array("--target-dir", "build/huffman_prefix_encoder")
  )
}

/** Emits the encoder variant for an already-validated internal codebook. */
object EmitHuffmanPrefixEncoderTrustedCodebook extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixEncoder(
      16, 64, 16, 16, validateCodebook = false),
    Array("--target-dir", "build/huffman_prefix_encoder_trusted_codebook")
  )
}

/** Emits the paired generic Huffman decoder baseline. */
object EmitHuffmanPrefixDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixDecoder(16, 64, 16, 16),
    Array("--target-dir", "build/huffman_prefix_decoder")
  )
}
