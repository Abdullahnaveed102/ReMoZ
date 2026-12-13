/*
 * ReMoZ | coding | HuffmanPrefixDecoderSparseLookup
 *
 * - Inputs: cfg (HuffmanCodebookLoadConfig), entry (HuffmanCodebookEntryBeat), in
 *   (EntropyBitBeat).
 * - Outputs: out (EntropySymbolBeat), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Memory-oriented reciprocal of [[HuffmanPrefixEncoderSparseLookup]].
  *
  * Only active codebook entries occupy memory, so wide sparse alphabets do not
  * allocate a 2^symbolBits table. The decoder scans those entries after every
  * accepted MSB-first bit, reserving a decoded symbol until its consumer is
  * ready. This bounded-area architecture deliberately exchanges cycles for a
  * symbol-width-independent number of BRAM rows.
  *
  * Entry order, framing, code bounds, duplicate symbols, and (optionally)
  * prefix-freeness are checked while the codebook is loaded. Malformed bit
  * frames abort without rolling back symbols already transferred.
  */
class HuffmanPrefixDecoderSparseLookup(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val validateCodebook: Boolean = true
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require((BigInt(maxCodeEntries) - 1).bitLength <= symbolBits)
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(frameIdBits >= 1)
  require(
    BigInt(symbolBits) + BigInt(log2Ceil(maxCodeBits + 1)) +
      BigInt(maxCodeBits) <= Int.MaxValue,
    "packed sparse codebook row exceeds the supported Int width")

  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val CodeLengthBits = log2Ceil(maxCodeBits + 1)
  private val RowBits = symbolBits + CodeLengthBits + maxCodeBits

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HuffmanCodebookLoadConfig(
      maxFrameSymbols, maxCodeEntries, frameIdBits)))
    val entry = Flipped(Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits)))
    val in = Flipped(Decoupled(new EntropyBitBeat))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val error = Valid(StreamStatus())
  })

  private object State extends ChiselEnum {
    val Idle, Load, ValidateIssue, ValidateWait, Ready,
        ScanIssue, ScanWait, Output = Value
  }
  import State._

  private val stateReg = RegInit(Idle)
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val loadPositionReg = RegInit(0.U(EntryCountBits.W))
  private val scanIndexReg = RegInit(0.U(EntryAddressBits.W))
  private val decodedCountReg = RegInit(0.U(SymbolCountBits.W))
  private val candidateReg = Reg(new HuffmanCodeEntry(symbolBits, maxCodeBits))
  private val prefixReg = RegInit(0.U(maxCodeBits.W))
  private val prefixLengthReg = RegInit(0.U(CodeLengthBits.W))
  private val prefixPossibleReg = RegInit(false.B)
  private val inputEndsFrameReg = RegInit(false.B)
  private val outReg = Reg(new EntropySymbolBeat(symbolBits))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private val memory = Module(new ExplicitBlockRam1R1W(
    math.max(2, maxCodeEntries), RowBits))
  memory.io.clock := clock
  memory.io.readEnable := false.B
  memory.io.readAddress := scanIndexReg
  memory.io.writeEnable := false.B
  memory.io.writeAddress := loadPositionReg(EntryAddressBits - 1, 0)
  memory.io.writeData := Cat(
    candidateReg.symbol, candidateReg.bitLength, candidateReg.code)

  private val readCode = memory.io.readData(maxCodeBits - 1, 0)
  private val readLength = memory.io.readData(
    maxCodeBits + CodeLengthBits - 1, maxCodeBits)
  private val readSymbol = memory.io.readData(
    RowBits - 1, maxCodeBits + CodeLengthBits)

  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U ||
      io.cfg.bits.entryCount === 0.U ||
      io.cfg.bits.entryCount > maxCodeEntries.U ||
      io.cfg.bits.entryCount > io.cfg.bits.symbolCount
  io.cfg.ready := stateReg === Idle
  io.entry.ready := stateReg === Load
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === Output
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  private val expectedEntryStart = loadPositionReg === 0.U
  private val expectedEntryEnd = loadPositionReg + 1.U === entryCountReg
  private val entryCodeValid =
    io.entry.bits.entry.bitLength =/= 0.U &&
      io.entry.bits.entry.bitLength <= maxCodeBits.U &&
      (io.entry.bits.entry.code >> io.entry.bits.entry.bitLength) === 0.U
  private val entryOrderValid =
    io.entry.bits.index === loadPositionReg(EntryAddressBits - 1, 0) &&
      io.entry.bits.frameStart === expectedEntryStart &&
      io.entry.bits.frameEnd === expectedEntryEnd
  private val entryInvalid = io.entry.fire &&
    (!entryCodeValid || !entryOrderValid)

  private val candidateShorter = candidateReg.bitLength <= readLength
  private val shorterCode = Mux(candidateShorter, candidateReg.code, readCode)
  private val longerCode = Mux(candidateShorter, readCode, candidateReg.code)
  private val shorterLength = Mux(
    candidateShorter, candidateReg.bitLength, readLength)
  private val longerLength = Mux(
    candidateShorter, readLength, candidateReg.bitLength)
  private val prefixConflict =
    (longerCode >> (longerLength - shorterLength)) === shorterCode
  private val validationFailure = stateReg === ValidateWait &&
    (readSymbol === candidateReg.symbol ||
      (validateCodebook.B && prefixConflict))

  private val scanIsFinalLoaded =
    scanIndexReg.pad(EntryCountBits) + 1.U === loadPositionReg
  private val scanIsFinalEntry =
    scanIndexReg.pad(EntryCountBits) + 1.U === entryCountReg
  private val readExact = stateReg === ScanWait &&
    readLength === prefixLengthReg && readCode === prefixReg
  private val readPrefixPossible = stateReg === ScanWait &&
    readLength >= prefixLengthReg &&
    (readCode >> (readLength - prefixLengthReg)) === prefixReg
  private val anyPrefixPossible = prefixPossibleReg || readPrefixPossible
  private val decodedCountNext = decodedCountReg + 1.U
  private val finalSymbol = decodedCountNext === symbolCountReg
  private val expectedBitStart =
    decodedCountReg === 0.U && prefixLengthReg === 0.U
  private val prefixNext =
    ((prefixReg << 1) | io.in.bits.bit.asUInt)(maxCodeBits - 1, 0)
  private val prefixLengthNext = prefixLengthReg + 1.U
  private val immediateBitError = io.in.fire &&
    (io.in.bits.frameStart =/= expectedBitStart ||
      prefixLengthReg === maxCodeBits.U)

  when(stateReg === ValidateIssue || stateReg === ScanIssue) {
    memory.io.readEnable := true.B
  }

  when(io.cfg.fire) {
    loadPositionReg := 0.U
    scanIndexReg := 0.U
    decodedCountReg := 0.U
    prefixReg := 0.U
    prefixLengthReg := 0.U
    prefixPossibleReg := false.B
    when(cfgInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
      stateReg := Idle
    }.otherwise {
      entryCountReg := io.cfg.bits.entryCount
      symbolCountReg := io.cfg.bits.symbolCount
      stateReg := Load
    }
  }

  when(io.entry.fire) {
    when(entryInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
      stateReg := Idle
    }.otherwise {
      candidateReg := io.entry.bits.entry
      when(loadPositionReg === 0.U) {
        memory.io.writeEnable := true.B
        memory.io.writeData := Cat(
          io.entry.bits.entry.symbol,
          io.entry.bits.entry.bitLength,
          io.entry.bits.entry.code)
        loadPositionReg := 1.U
        stateReg := Mux(entryCountReg === 1.U, Ready, Load)
      }.otherwise {
        scanIndexReg := 0.U
        stateReg := ValidateIssue
      }
    }
  }

  when(stateReg === ValidateIssue) {
    stateReg := ValidateWait
  }
  when(stateReg === ValidateWait) {
    when(validationFailure) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
      stateReg := Idle
    }.elsewhen(scanIsFinalLoaded) {
      memory.io.writeEnable := true.B
      loadPositionReg := loadPositionReg + 1.U
      stateReg := Mux(
        loadPositionReg + 1.U === entryCountReg, Ready, Load)
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := ValidateIssue
    }
  }

  when(io.in.fire) {
    when(immediateBitError) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
      stateReg := Idle
      prefixReg := 0.U
      prefixLengthReg := 0.U
    }.otherwise {
      prefixReg := prefixNext
      prefixLengthReg := prefixLengthNext
      prefixPossibleReg := false.B
      inputEndsFrameReg := io.in.bits.frameEnd
      scanIndexReg := 0.U
      stateReg := ScanIssue
    }
  }

  when(stateReg === ScanIssue) {
    stateReg := ScanWait
  }
  when(stateReg === ScanWait) {
    when(readExact) {
      when(inputEndsFrameReg =/= finalSymbol) {
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
        stateReg := Idle
        prefixReg := 0.U
        prefixLengthReg := 0.U
      }.otherwise {
        outReg.symbol := readSymbol
        outReg.frameStart := decodedCountReg === 0.U
        outReg.frameEnd := finalSymbol
        decodedCountReg := decodedCountNext
        prefixReg := 0.U
        prefixLengthReg := 0.U
        prefixPossibleReg := false.B
        stateReg := Output
      }
    }.elsewhen(scanIsFinalEntry) {
      when(!anyPrefixPossible || inputEndsFrameReg) {
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
        stateReg := Idle
        prefixReg := 0.U
        prefixLengthReg := 0.U
      }.otherwise {
        prefixPossibleReg := false.B
        stateReg := Ready
      }
    }.otherwise {
      prefixPossibleReg := anyPrefixPossible
      scanIndexReg := scanIndexReg + 1.U
      stateReg := ScanIssue
    }
  }

  when(io.out.fire) {
    stateReg := Mux(outReg.frameEnd, Idle, Ready)
  }
}

/** HPEZ-sized reciprocal sparse-lookup characterization target. */
object EmitHuffmanPrefixDecoderSparseLookupUInt16x256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixDecoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      validateCodebook = false),
    Array("--target-dir",
      "build/huffman_prefix_decoder_sparse_lookup_u16x256"))
}
