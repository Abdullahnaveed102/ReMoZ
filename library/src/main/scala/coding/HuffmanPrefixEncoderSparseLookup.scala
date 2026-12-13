/*
 * ReMoZ | coding | HuffmanPrefixEncoderSparseLookup
 *
 * - Inputs: cfg (HuffmanCodebookLoadConfig), entry (HuffmanCodebookEntryBeat), in
 *   (EntropySymbolBeat).
 * - Outputs: out (EntropyBitBeat), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Memory-oriented Huffman encoder for sparse wide-symbol alphabets.
  *
  * Unlike [[HuffmanPrefixEncoderAddressed]], this module stores only active
  * codebook entries and scans them by entry index. It therefore supports a
  * 16-bit (or wider) symbol without allocating 2^symbolBits rows. Loading and
  * lookup intentionally trade cycles for bounded BRAM usage and short paths.
  * Each code is still emitted one bit per cycle in MSB-first order.
  *
  * All entries are checked for order, framing, code bounds, and duplicate
  * symbols. With validateCodebook enabled, each new entry is also compared
  * against every preceding entry for prefix conflicts before it is committed.
  */
class HuffmanPrefixEncoderSparseLookup(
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
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
  })

  private object State extends ChiselEnum {
    val Idle, Load, ValidateIssue, ValidateWait, Ready,
        LookupIssue, LookupWait, Emit = Value
  }
  import State._

  private val stateReg = RegInit(Idle)
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val loadPositionReg = RegInit(0.U(EntryCountBits.W))
  private val scanIndexReg = RegInit(0.U(EntryAddressBits.W))
  private val symbolPositionReg = RegInit(0.U(SymbolCountBits.W))
  private val candidateReg = Reg(new HuffmanCodeEntry(symbolBits, maxCodeBits))
  private val lookupSymbolReg = Reg(UInt(symbolBits.W))
  private val lookupStartsFrameReg = RegInit(false.B)
  private val lookupEndsFrameReg = RegInit(false.B)
  private val codeReg = Reg(UInt(maxCodeBits.W))
  private val codeLengthReg = Reg(UInt(CodeLengthBits.W))
  private val bitPositionReg = RegInit(0.U(CodeLengthBits.W))
  private val codeStartsFrameReg = RegInit(false.B)
  private val codeEndsFrameReg = RegInit(false.B)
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

  private val symbolNext = symbolPositionReg + 1.U
  private val expectedSymbolStart = symbolPositionReg === 0.U
  private val expectedSymbolEnd = symbolNext === symbolCountReg
  private val symbolInvalid = io.in.fire &&
    (io.in.bits.frameStart =/= expectedSymbolStart ||
      io.in.bits.frameEnd =/= expectedSymbolEnd)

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
  private val lookupMatch =
    stateReg === LookupWait && readSymbol === lookupSymbolReg
  private val scanIsFinalLoaded =
    scanIndexReg.pad(EntryCountBits) + 1.U === loadPositionReg
  private val scanIsFinalEntry =
    scanIndexReg.pad(EntryCountBits) + 1.U === entryCountReg
  private val missingSymbol =
    stateReg === LookupWait && !lookupMatch && scanIsFinalEntry

  private val bitShift = codeLengthReg - 1.U - bitPositionReg
  io.out.valid := stateReg === Emit
  io.out.bits.bit := (codeReg >> bitShift)(0)
  io.out.bits.frameStart :=
    codeStartsFrameReg && bitPositionReg === 0.U
  io.out.bits.frameEnd :=
    codeEndsFrameReg && bitPositionReg + 1.U === codeLengthReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(stateReg === ValidateIssue || stateReg === LookupIssue) {
    memory.io.readEnable := true.B
  }

  when(io.cfg.fire) {
    loadPositionReg := 0.U
    scanIndexReg := 0.U
    symbolPositionReg := 0.U
    bitPositionReg := 0.U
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
    when(symbolInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Idle
    }.otherwise {
      lookupSymbolReg := io.in.bits.symbol
      lookupStartsFrameReg := expectedSymbolStart
      lookupEndsFrameReg := expectedSymbolEnd
      symbolPositionReg := symbolNext
      scanIndexReg := 0.U
      stateReg := LookupIssue
    }
  }

  when(stateReg === LookupIssue) {
    stateReg := LookupWait
  }
  when(stateReg === LookupWait) {
    when(lookupMatch) {
      codeReg := readCode
      codeLengthReg := readLength
      bitPositionReg := 0.U
      codeStartsFrameReg := lookupStartsFrameReg
      codeEndsFrameReg := lookupEndsFrameReg
      stateReg := Emit
    }.elsewhen(missingSymbol) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := Idle
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := LookupIssue
    }
  }

  when(io.out.fire) {
    when(bitPositionReg + 1.U === codeLengthReg) {
      bitPositionReg := 0.U
      stateReg := Mux(codeEndsFrameReg, Idle, Ready)
    }.otherwise {
      bitPositionReg := bitPositionReg + 1.U
    }
  }
}

/** HPEZ-sized wide-symbol sparse lookup characterization target. */
object EmitHuffmanPrefixEncoderSparseLookupUInt16x256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixEncoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      validateCodebook = false),
    Array("--target-dir",
      "build/huffman_prefix_encoder_sparse_lookup_u16x256"))
}
