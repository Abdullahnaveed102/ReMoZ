/*
 * ReMoZ | coding | HuffmanPrefixEncoderAddressed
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
  * Memory-oriented MSB-first Huffman encoder for bounded symbol alphabets.
  *
  * Active entries arrive through a narrow ordered stream and populate one
  * packed, symbol-addressed synchronous memory. Each input symbol performs one
  * registered table lookup before the selected code is replayed one bit per
  * cycle. This deliberately trades a setup clear plus one lookup cycle per
  * symbol for removal of the baseline's all-entry compare/Mux1H network.
  *
  * `validateCodebook` adds a serial prefix-free scan for untrusted users. A
  * composition fed solely by a validated deterministic tree builder may skip
  * that redundant prefix scan; code bounds, entry order, duplicate symbols,
  * symbol markers, missing symbols, and recovery remain checked in both modes.
  */
class HuffmanPrefixEncoderAddressed(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val validateCodebook: Boolean = true
) extends Module {
  require(symbolBits >= 1 && symbolBits <= 8,
    "addressed encoder bounds the direct symbol table to at most 256 rows")
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1)
  require(maxCodeEntries <= (1 << symbolBits))
  require(maxCodeBits >= 1)
  require(frameIdBits >= 1)
  require(maxFrameSymbols <= Int.MaxValue - 1,
    "maxFrameSymbols exceeds the safe +1 counter range")
  require(maxCodeBits <= Int.MaxValue - 1,
    "maxCodeBits exceeds the safe +1 counter range")
  require(BigInt(maxFrameSymbols) * BigInt(maxCodeBits) <= Int.MaxValue,
    "maximum encoded bit capacity exceeds the supported Int range")

  private val AddressCount = 1 << symbolBits
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val EntryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val SymbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val CodeLengthBits = log2Ceil(maxCodeBits + 1)
  private val PayloadBitsBig = BigInt(1) + CodeLengthBits + maxCodeBits
  require(PayloadBitsBig <= Int.MaxValue,
    "packed addressed-codebook row exceeds the supported Int width")
  private val PayloadBits = PayloadBitsBig.toInt

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HuffmanCodebookLoadConfig(
      maxFrameSymbols, maxCodeEntries, frameIdBits)))
    val entry = Flipped(Decoupled(new HuffmanCodebookEntryBeat(
      symbolBits, maxCodeEntries, maxCodeBits)))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
  })

  private val sIdle :: sClear :: sLoad :: sEntryCheck :: sValidate :: sActive :: Nil =
    Enum(6)
  private val stateReg = RegInit(sIdle)

  // The project's explicit 1R1W wrapper gives Vivado a canonical registered
  // block-memory template and avoids device-dependent LUTRAM heuristics.
  private val tableMem = Module(new ExplicitBlockRam1R1W(
    AddressCount, PayloadBits))
  private val writeEnable = WireDefault(false.B)
  private val writeAddress = WireDefault(0.U(symbolBits.W))
  private val writeData = WireDefault(0.U(PayloadBits.W))
  tableMem.io.clock := clock
  tableMem.io.writeEnable := writeEnable
  tableMem.io.writeAddress := writeAddress
  tableMem.io.writeData := writeData

  private val readNone = 0.U(3.W)
  private val readEntry = 1.U(3.W)
  private val readValidation = 2.U(3.W)
  private val readLookup = 3.U(3.W)
  private val readPurposeReg = RegInit(readNone)
  private val readAddressReg = RegInit(0.U(symbolBits.W))
  private val readEnable = WireDefault(false.B)
  private val readAddress = WireDefault(0.U(symbolBits.W))
  private val readPurpose = WireDefault(readNone)
  tableMem.io.readEnable := readEnable
  tableMem.io.readAddress := readAddress
  private val tableRead = tableMem.io.readData
  private val tableReadCode = tableRead(maxCodeBits - 1, 0)
  private val tableReadLength =
    tableRead(maxCodeBits + CodeLengthBits - 1, maxCodeBits)
  private val tableReadValid = tableRead(PayloadBits - 1)

  // These registers describe the synchronous-memory response visible in the
  // current cycle. No issue means no response is consumed next cycle.
  readPurposeReg := readNone
  when(readEnable) {
    readPurposeReg := readPurpose
    readAddressReg := readAddress
  }

  private val symbolCountReg = Reg(UInt(SymbolCountBits.W))
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val clearAddressReg = RegInit(0.U(symbolBits.W))
  private val loadPositionReg = RegInit(0.U(EntryCountBits.W))
  private val candidateReg = Reg(new HuffmanCodeEntry(symbolBits, maxCodeBits))
  private val scanAddressReg = RegInit(0.U(symbolBits.W))
  private val scanIssueDoneReg = RegInit(false.B)

  private val symbolPositionReg = RegInit(0.U(SymbolCountBits.W))
  private val lookupPendingReg = RegInit(false.B)
  private val lookupStartsFrameReg = RegInit(false.B)
  private val lookupEndsFrameReg = RegInit(false.B)
  private val codeActiveReg = RegInit(false.B)
  private val codeReg = Reg(UInt(maxCodeBits.W))
  private val codeLengthReg = Reg(UInt(CodeLengthBits.W))
  private val bitPositionReg = RegInit(0.U(CodeLengthBits.W))
  private val codeStartsFrameReg = RegInit(false.B)
  private val codeEndsFrameReg = RegInit(false.B)

  private val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U ||
      io.cfg.bits.entryCount === 0.U ||
      io.cfg.bits.entryCount > maxCodeEntries.U
  io.cfg.ready := stateReg === sIdle && !codeActiveReg && !lookupPendingReg
  private val cfgError = io.cfg.fire && cfgInvalid

  // Clearing one row per cycle avoids a wide validity bitmap and guarantees
  // exact behavior for arbitrarily repeated frame identifiers.
  when(stateReg === sClear) {
    writeEnable := true.B
    writeAddress := clearAddressReg
    writeData := 0.U
  }

  private val expectedEntryStart = loadPositionReg === 0.U
  private val expectedEntryEnd = loadPositionReg + 1.U === entryCountReg
  private val entryCodeValid =
    io.entry.bits.entry.bitLength =/= 0.U &&
      io.entry.bits.entry.bitLength <= maxCodeBits.U &&
      (io.entry.bits.entry.code >> io.entry.bits.entry.bitLength) === 0.U
  private val entryOrderValid =
    io.entry.bits.index === loadPositionReg(EntryIndexBits - 1, 0) &&
      io.entry.bits.frameStart === expectedEntryStart &&
      io.entry.bits.frameEnd === expectedEntryEnd
  io.entry.ready := stateReg === sLoad
  private val entryError =
    io.entry.fire && (!entryCodeValid || !entryOrderValid)
  private val entryReadIssue = io.entry.fire && !entryError
  when(entryReadIssue) {
    readEnable := true.B
    readAddress := io.entry.bits.entry.symbol
    readPurpose := readEntry
  }
  private val entryReadResponse = readPurposeReg === readEntry
  private val duplicateSymbolError = entryReadResponse && tableReadValid

  // In checked mode, compare the held candidate with one populated address per
  // cycle. Empty rows are ignored by the packed validity bit.
  private val validationIssue = if (validateCodebook) {
    stateReg === sValidate && !scanIssueDoneReg
  } else {
    false.B
  }
  when(validationIssue) {
    readEnable := true.B
    readAddress := scanAddressReg
    readPurpose := readValidation
  }
  private val validationResponse = if (validateCodebook) {
    readPurposeReg === readValidation
  } else {
    false.B
  }
  private val candidateIsShorter =
    candidateReg.bitLength <= tableReadLength
  private val shorterCode =
    Mux(candidateIsShorter, candidateReg.code, tableReadCode)
  private val longerCode =
    Mux(candidateIsShorter, tableReadCode, candidateReg.code)
  private val shorterLength =
    Mux(candidateIsShorter, candidateReg.bitLength, tableReadLength)
  private val longerLength =
    Mux(candidateIsShorter, tableReadLength, candidateReg.bitLength)
  private val prefixConflict =
    (longerCode >> (longerLength - shorterLength)) === shorterCode
  private val validationConflict = if (validateCodebook) {
    validationResponse && tableReadValid && prefixConflict
  } else {
    false.B
  }
  private val finalValidationResponse = if (validateCodebook) {
    validationResponse && readAddressReg === (AddressCount - 1).U
  } else {
    false.B
  }

  private val symbolNext = symbolPositionReg + 1.U
  private val expectedSymbolStart = symbolPositionReg === 0.U
  private val expectedSymbolEnd = symbolNext === symbolCountReg
  private val symbolMarkerError =
    io.in.bits.frameStart =/= expectedSymbolStart ||
      io.in.bits.frameEnd =/= expectedSymbolEnd
  io.in.ready :=
    stateReg === sActive && !lookupPendingReg && !codeActiveReg
  private val symbolMarkerFailure = io.in.fire && symbolMarkerError
  private val lookupIssue = io.in.fire && !symbolMarkerError
  when(lookupIssue) {
    readEnable := true.B
    readAddress := io.in.bits.symbol
    readPurpose := readLookup
  }
  private val lookupResponse = readPurposeReg === readLookup
  private val missingSymbolError = lookupResponse && !tableReadValid

  private val bitShift = codeLengthReg - 1.U - bitPositionReg
  io.out.valid := codeActiveReg
  io.out.bits.bit := (codeReg >> bitShift)(0)
  io.out.bits.frameStart :=
    codeStartsFrameReg && bitPositionReg === 0.U
  io.out.bits.frameEnd :=
    codeEndsFrameReg && bitPositionReg + 1.U === codeLengthReg

  io.error.valid := cfgError || entryError || duplicateSymbolError ||
    validationConflict || symbolMarkerFailure || missingSymbolError
  io.error.bits := Mux(
    symbolMarkerFailure || missingSymbolError,
    StreamStatus.ProtocolViolation,
    StreamStatus.UnsupportedConfig
  )

  when(io.cfg.fire) {
    clearAddressReg := 0.U
    loadPositionReg := 0.U
    symbolPositionReg := 0.U
    lookupPendingReg := false.B
    codeActiveReg := false.B
    bitPositionReg := 0.U
    when(cfgInvalid) {
      stateReg := sIdle
    }.otherwise {
      symbolCountReg := io.cfg.bits.symbolCount
      entryCountReg := io.cfg.bits.entryCount
      stateReg := sClear
    }
  }

  when(stateReg === sClear) {
    when(clearAddressReg === (AddressCount - 1).U) {
      clearAddressReg := 0.U
      stateReg := sLoad
    }.otherwise {
      clearAddressReg := clearAddressReg + 1.U
    }
  }

  when(io.entry.fire) {
    when(entryError) {
      stateReg := sIdle
    }.otherwise {
      candidateReg := io.entry.bits.entry
      stateReg := sEntryCheck
    }
  }

  when(duplicateSymbolError) {
    stateReg := sIdle
  }.elsewhen(entryReadResponse) {
    when(validateCodebook.B && loadPositionReg =/= 0.U) {
      scanAddressReg := 0.U
      scanIssueDoneReg := false.B
      stateReg := sValidate
    }.otherwise {
      writeEnable := true.B
      writeAddress := candidateReg.symbol
      writeData := Cat(true.B, candidateReg.bitLength, candidateReg.code)
      loadPositionReg := loadPositionReg + 1.U
      when(loadPositionReg + 1.U === entryCountReg) {
        symbolPositionReg := 0.U
        stateReg := sActive
      }.otherwise {
        stateReg := sLoad
      }
    }
  }

  when(validationIssue) {
    when(scanAddressReg === (AddressCount - 1).U) {
      scanIssueDoneReg := true.B
    }.otherwise {
      scanAddressReg := scanAddressReg + 1.U
    }
  }

  when(validationConflict) {
    scanIssueDoneReg := false.B
    stateReg := sIdle
  }.elsewhen(finalValidationResponse) {
    writeEnable := true.B
    writeAddress := candidateReg.symbol
    writeData := Cat(true.B, candidateReg.bitLength, candidateReg.code)
    loadPositionReg := loadPositionReg + 1.U
    scanIssueDoneReg := false.B
    when(loadPositionReg + 1.U === entryCountReg) {
      symbolPositionReg := 0.U
      stateReg := sActive
    }.otherwise {
      stateReg := sLoad
    }
  }

  when(lookupIssue) {
    lookupPendingReg := true.B
    lookupStartsFrameReg := expectedSymbolStart
    lookupEndsFrameReg := expectedSymbolEnd
    symbolPositionReg := symbolNext
  }

  when(symbolMarkerFailure || missingSymbolError) {
    lookupPendingReg := false.B
    codeActiveReg := false.B
    stateReg := sIdle
  }

  when(lookupResponse && tableReadValid) {
    codeReg := tableReadCode
    codeLengthReg := tableReadLength
    bitPositionReg := 0.U
    codeStartsFrameReg := lookupStartsFrameReg
    codeEndsFrameReg := lookupEndsFrameReg
    lookupPendingReg := false.B
    codeActiveReg := true.B
  }

  when(io.out.fire) {
    when(bitPositionReg + 1.U === codeLengthReg) {
      bitPositionReg := 0.U
      codeActiveReg := false.B
      when(codeEndsFrameReg) {
        stateReg := sIdle
      }
    }.otherwise {
      bitPositionReg := bitPositionReg + 1.U
    }
  }
}

/** Emits the trusted UInt7/64-entry production candidate used by PEH1. */
object EmitHuffmanPrefixEncoderAddressedUInt7 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanPrefixEncoderAddressed(
      symbolBits = 7,
      maxFrameSymbols = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      validateCodebook = false
    ),
    Array("--target-dir", "build/huffman_prefix_encoder_addressed_u7")
  )
}
