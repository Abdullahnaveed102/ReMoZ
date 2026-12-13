/*
 * ReMoZ | snappy | SnappyRawTokenParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: header (SnappyRawHeader), out (LzToken), done (SnappyRawSummary), error
 *   (StreamStatus).
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.PrefetchedAddressedByteStore
import modularhwcomp.manifest.registry.{
  CheckedPhysicalConnectionGraph,
  ContractCheckedConnectionLedger,
  ModuleInstanceEntry,
  ModuleInstanceIdentity
}
import modularhwcomp.manifest.schema.{ModuleIdentity, PortDirection}
import modularhwcomp.protocol._

/**
  * Parses one retained standard raw Snappy stream into narrow shared-LZ tokens.
  *
  * Each literal or COPY record is completely validated before any token from
  * that record becomes visible. Literal bytes are gathered directly from the
  * retained raw payload into at most `tokenLiteralBytes` lanes, avoiding the
  * max-frame-wide `SnappyRecord` and its dynamic shifts. The retained payload
  * can use either the bounded register baseline or addressed block RAM without
  * changing the parser's validated token contract.
  */
class SnappyRawTokenParser(
    val maxRawBytes: Int = 107,
    val maxDecodedBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val useBlockRamStorage: Boolean = false,
    val enableReadPrefetch: Boolean = true,
    val forwardRamResponse: Boolean = false
) extends Module {
  require(maxRawBytes >= 1)
  require(maxDecodedBytes >= 1)
  require(tokenLiteralBytes >= 1)
  require(tokenLiteralBytes <= maxDecodedBytes)

  private val rawCountBits = log2Ceil(maxRawBytes + 1)
  private val rawIndexBits = math.max(1, log2Ceil(maxRawBytes))
  private val decodedCountBits = math.max(1, log2Ceil(maxDecodedBytes + 1))
  private val chunkCountBits = math.max(1, log2Ceil(tokenLiteralBytes + 1))

  val io = IO(new Bundle {
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val header = Decoupled(new SnappyRawHeader)
    val out    = Decoupled(new LzToken(tokenLiteralBytes))
    val done   = Decoupled(new SnappyRawSummary)
    val error  = Valid(StreamStatus())
  })

  val sCollect :: sVarint :: sHeader :: sTag :: sLiteralLength :: sValidateLiteral :: sLoadLiteral :: sEmitLiteral :: sCopyOffset :: sEmitMatch :: sDone :: Nil = Enum(11)
  val stateReg = RegInit(sCollect)

  val rawStore = Module(new PrefetchedAddressedByteStore(
    math.max(2, maxRawBytes), useBlockRamStorage, enableReadPrefetch, forwardRamResponse))

  // The raw payload owner is scalar/pulse based. Bind each physical field to
  // the store contract so checked composition covers non-ready/valid services.
  private val rawStoreEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "snappy-raw-store", rawStore.nativeModuleContract),
    rawStore.nativeModuleContract)
  private val rawStoreConnections = new ContractCheckedConnectionLedger(
    ModuleIdentity.requireValid(
      "modularhwcomp.production.snappy-prefetched-raw-store-boundary"),
    Vector(rawStoreEntry))
  rawStoreConnections.bindParentOwnedFields(
    rawStore,
    rawStoreEntry,
    PortDirection.Input,
    "write",
    Vector(
      rawStore.io.writeEnable -> "writeEnable",
      rawStore.io.writeAddress -> "writeAddress",
      rawStore.io.writeData -> "writeData"),
    "Snappy parser parent owns the bounded raw retain phase")
  rawStoreConnections.bindParentOwnedFields(
    rawStore,
    rawStoreEntry,
    PortDirection.Input,
    "lookup",
    Vector(
      rawStore.io.lookupValid -> "lookupValid",
      rawStore.io.lookupAddress -> "lookupAddress",
      rawStore.io.consume -> "consume"),
    "Snappy parser parent owns exact-address lookup and retirement")
  rawStoreConnections.bindParentOwnedFields(
    rawStore,
    rawStoreEntry,
    PortDirection.Output,
    "data",
    Vector(
      rawStore.io.dataValid -> "dataValid",
      rawStore.io.data -> "data"),
    "Snappy parser parent consumes the exact held byte response")
  private[modularhwcomp] val checkedPhysicalRawStore:
      CheckedPhysicalConnectionGraph = rawStoreConnections.seal()
  val collectCountReg = RegInit(0.U(rawCountBits.W))
  val rawLengthReg    = RegInit(0.U(rawCountBits.W))
  val parseIndexReg   = RegInit(0.U(rawCountBits.W))

  val varintValueReg = RegInit(0.U(32.W))
  val varintCountReg = RegInit(0.U(3.W))
  val sourceBytesReg = RegInit(0.U(decodedCountBits.W))
  val producedReg    = RegInit(0.U(decodedCountBits.W))
  val recordCountReg = RegInit(0.U(rawCountBits.W))
  val tokenCountReg  = RegInit(0.U(rawCountBits.W))

  val literalLengthReg = RegInit(0.U(decodedCountBits.W))
  val lengthBytesReg   = RegInit(0.U(3.W))
  val lengthIndexReg   = RegInit(0.U(3.W))
  val lengthValueReg   = RegInit(0.U(32.W))
  val literalReadIndexReg = RegInit(0.U(rawCountBits.W))
  val literalEmittedReg   = RegInit(0.U(decodedCountBits.W))
  val recordFrameEndReg   = RegInit(false.B)

  val copyLengthReg  = RegInit(0.U(decodedCountBits.W))
  val offsetReg      = RegInit(0.U(32.W))
  val offsetBytesReg = RegInit(0.U(3.W))
  val offsetIndexReg = RegInit(0.U(3.W))

  val chunkFillReg   = RegInit(0.U(chunkCountBits.W))
  val chunkLengthReg = RegInit(0.U(chunkCountBits.W))
  val chunkBytesReg  = Reg(Vec(tokenLiteralBytes, UInt(8.W)))

  val errorValidReg = RegInit(false.B)
  val errorBitsReg  = RegInit(StreamStatus.Success)

  // The shared store provides exact-address responses and prefetches the next
  // sequential byte for RAM-backed parsing.
  val readConsumed = WireDefault(false.B)
  val parseReadState = stateReg === sVarint ||
    stateReg === sTag ||
    stateReg === sLiteralLength ||
    stateReg === sCopyOffset
  val literalReadState = stateReg === sLoadLiteral
  val requestedIndex = Mux(
    literalReadState, literalReadIndexReg, parseIndexReg)
  val readNeeded = (parseReadState &&
    parseIndexReg < rawLengthReg) ||
    (literalReadState && literalReadIndexReg < rawLengthReg)

  rawStore.io.writeEnable  := false.B
  rawStore.io.writeAddress := collectCountReg(rawIndexBits - 1, 0)
  rawStore.io.writeData    := io.in.bits.data(7, 0)
  rawStore.io.lookupValid   := readNeeded
  rawStore.io.lookupAddress := requestedIndex(rawIndexBits - 1, 0)
  rawStore.io.consume       := readConsumed

  val byteAvailable = rawStore.io.dataValid
  val parseByte = rawStore.io.data
  val nextParseIndex = parseIndexReg + 1.U
  val literalReadByte = rawStore.io.data
  val packedLiteral = Cat(chunkBytesReg.reverse)
  val finalLiteralChunk =
    literalEmittedReg + chunkLengthReg === literalLengthReg

  io.in.ready := stateReg === sCollect
  io.header.valid := stateReg === sHeader
  io.header.bits.sourceBytes := sourceBytesReg
  io.out.valid := stateReg === sEmitLiteral || stateReg === sEmitMatch
  io.out.bits.kind := Mux(
    stateReg === sEmitLiteral, LzTokenKind.Literal, LzTokenKind.Match)
  io.out.bits.literalData :=
    Mux(stateReg === sEmitLiteral, packedLiteral, 0.U)
  io.out.bits.literalLength :=
    Mux(stateReg === sEmitLiteral, chunkLengthReg, 0.U)
  io.out.bits.offset := Mux(stateReg === sEmitMatch, offsetReg, 0.U)
  io.out.bits.matchLength :=
    Mux(stateReg === sEmitMatch, copyLengthReg, 0.U)
  io.out.bits.frameStart := tokenCountReg === 0.U
  io.out.bits.frameEnd := recordFrameEndReg &&
    Mux(stateReg === sEmitMatch, true.B, finalLiteralChunk)
  io.done.valid := stateReg === sDone
  io.done.bits.sourceBytes := sourceBytesReg
  io.done.bits.recordCount := recordCountReg
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg

  errorValidReg := false.B

  private def clearChunk(): Unit = {
    chunkFillReg := 0.U
    chunkLengthReg := 0.U
    for (lane <- 0 until tokenLiteralBytes) {
      chunkBytesReg(lane) := 0.U
    }
  }

  private def resetParser(): Unit = {
    // Parsed-record state is overwritten before reuse. Keeping it off this
    // recovery fanout avoids turning every validation predicate into a reset
    // path for the retained payload indices and token counters.
    stateReg := sCollect
    collectCountReg := 0.U
    rawLengthReg := 0.U
  }

  private def fail(status: StreamStatus.Type): Unit = {
    resetParser()
    errorValidReg := true.B
    errorBitsReg := status
  }

  private def shiftedVarintPayload(payload: UInt, index: UInt): UInt = {
    val shifted = WireDefault(0.U(32.W))
    switch(index) {
      is(0.U) { shifted := payload }
      is(1.U) { shifted := payload << 7 }
      is(2.U) { shifted := payload << 14 }
      is(3.U) { shifted := payload << 21 }
      is(4.U) { shifted := payload << 28 }
    }
    shifted
  }

  private def shiftedByte(byte: UInt, index: UInt): UInt = {
    val shifted = WireDefault(0.U(32.W))
    switch(index) {
      is(0.U) { shifted := byte }
      is(1.U) { shifted := byte << 8 }
      is(2.U) { shifted := byte << 16 }
      is(3.U) { shifted := byte << 24 }
    }
    shifted
  }

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (collectCountReg === 0.U)
    val capacityInvalid = collectCountReg >= maxRawBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid

    when(invalid) {
      fail(Mux(capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation))
    }.otherwise {
      rawStore.io.writeEnable := true.B
      collectCountReg := collectCountReg + 1.U
      when(io.in.bits.frameEnd) {
        rawLengthReg := collectCountReg + 1.U
        parseIndexReg := 0.U
        varintValueReg := 0.U
        varintCountReg := 0.U
        producedReg := 0.U
        recordCountReg := 0.U
        tokenCountReg := 0.U
        stateReg := sVarint
      }
    }
  }

  when(stateReg === sVarint) {
    when(parseIndexReg >= rawLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val payload = parseByte(6, 0)
      val completed = varintValueReg |
        shiftedVarintPayload(payload, varintCountReg)
      val fifthOverflow = varintCountReg === 4.U && parseByte(6, 4).orR
      val unterminated = parseByte(7) &&
        (varintCountReg === 4.U || nextParseIndex === rawLengthReg)
      parseIndexReg := nextParseIndex

      when(fifthOverflow || unterminated) {
        fail(StreamStatus.MalformedStream)
      }.elsewhen(!parseByte(7)) {
        when(completed > maxDecodedBytes.U) {
          fail(StreamStatus.CapacityExceeded)
        }.elsewhen(completed === 0.U &&
            nextParseIndex =/= rawLengthReg) {
          fail(StreamStatus.LengthMismatch)
        }.otherwise {
          sourceBytesReg := completed(decodedCountBits - 1, 0)
          stateReg := sHeader
        }
      }.otherwise {
        varintValueReg := completed
        varintCountReg := varintCountReg + 1.U
      }
    }
  }

  when(io.header.fire) {
    when(sourceBytesReg === 0.U) {
      stateReg := sDone
    }.otherwise {
      stateReg := sTag
    }
  }

  when(stateReg === sTag) {
    when(parseIndexReg >= rawLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val tagType = parseByte(1, 0)
      val tagCode = parseByte(7, 2)
      parseIndexReg := nextParseIndex
      lengthIndexReg := 0.U
      lengthValueReg := 0.U
      offsetIndexReg := 0.U

      when(tagType === 0.U) {
        when(tagCode < 60.U) {
          literalLengthReg := tagCode +& 1.U
          stateReg := sValidateLiteral
        }.otherwise {
          lengthBytesReg := tagCode - 59.U
          stateReg := sLiteralLength
        }
      }.otherwise {
        copyLengthReg := Mux(
          tagType === 1.U,
          parseByte(4, 2) +& 4.U,
          tagCode +& 1.U)
        offsetReg := Mux(
          tagType === 1.U,
          (parseByte(7, 5) << 8).asUInt,
          0.U)
        offsetBytesReg := Mux(tagType === 1.U, 1.U,
          Mux(tagType === 2.U, 2.U, 4.U))
        stateReg := sCopyOffset
      }
    }
  }

  when(stateReg === sLiteralLength) {
    when(parseIndexReg >= rawLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val completed = lengthValueReg |
        shiftedByte(parseByte, lengthIndexReg)
      parseIndexReg := nextParseIndex
      lengthValueReg := completed

      when(lengthIndexReg === lengthBytesReg - 1.U) {
        val decodedLength = completed +& 1.U
        when(decodedLength(32) ||
            decodedLength(31, 0) > maxDecodedBytes.U) {
          fail(StreamStatus.CapacityExceeded)
        }.otherwise {
          literalLengthReg := decodedLength(decodedCountBits - 1, 0)
          stateReg := sValidateLiteral
        }
      }.otherwise {
        lengthIndexReg := lengthIndexReg + 1.U
      }
    }
  }

  when(stateReg === sValidateLiteral) {
    val literalEnd = parseIndexReg +& literalLengthReg
    val projected = producedReg +& literalLengthReg
    val rawOverflow = literalEnd > rawLengthReg
    val decodedOverflow = projected > sourceBytesReg
    val terminal = projected === sourceBytesReg
    val bytePositionMismatch = terminal =/=
      (literalEnd === rawLengthReg)

    when(rawOverflow) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(decodedOverflow || bytePositionMismatch) {
      fail(StreamStatus.LengthMismatch)
    }.otherwise {
      literalReadIndexReg := parseIndexReg
      literalEmittedReg := 0.U
      parseIndexReg := literalEnd(rawCountBits - 1, 0)
      producedReg := projected(decodedCountBits - 1, 0)
      recordCountReg := recordCountReg + 1.U
      recordFrameEndReg := terminal
      clearChunk()
      stateReg := sLoadLiteral
    }
  }

  when(stateReg === sLoadLiteral && byteAvailable) {
    readConsumed := true.B
    val remaining = literalLengthReg - literalEmittedReg
    val targetLength = Mux(
      remaining > tokenLiteralBytes.U,
      tokenLiteralBytes.U,
      remaining)
    val nextFill = chunkFillReg + 1.U

    chunkBytesReg(chunkFillReg) := literalReadByte
    literalReadIndexReg := literalReadIndexReg + 1.U
    when(nextFill === targetLength) {
      chunkLengthReg := targetLength
      stateReg := sEmitLiteral
    }.otherwise {
      chunkFillReg := nextFill
    }
  }

  when(io.out.fire && stateReg === sEmitLiteral) {
    val nextEmitted = literalEmittedReg + chunkLengthReg
    tokenCountReg := tokenCountReg + 1.U
    literalEmittedReg := nextEmitted

    when(nextEmitted === literalLengthReg) {
      when(recordFrameEndReg) {
        stateReg := sDone
      }.otherwise {
        stateReg := sTag
      }
    }.otherwise {
      clearChunk()
      stateReg := sLoadLiteral
    }
  }

  when(stateReg === sCopyOffset) {
    when(parseIndexReg >= rawLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val completedOffset = offsetReg |
        shiftedByte(parseByte, offsetIndexReg)
      parseIndexReg := nextParseIndex
      offsetReg := completedOffset

      when(offsetIndexReg === offsetBytesReg - 1.U) {
        val projected = producedReg +& copyLengthReg
        val offsetInvalid = completedOffset === 0.U ||
          completedOffset > producedReg
        val decodedOverflow = projected > sourceBytesReg
        val terminal = projected === sourceBytesReg
        val bytePositionMismatch = terminal =/=
          (nextParseIndex === rawLengthReg)

        when(offsetInvalid) {
          fail(StreamStatus.InvalidOffset)
        }.elsewhen(decodedOverflow || bytePositionMismatch) {
          fail(StreamStatus.LengthMismatch)
        }.otherwise {
          producedReg := projected(decodedCountBits - 1, 0)
          recordCountReg := recordCountReg + 1.U
          recordFrameEndReg := terminal
          stateReg := sEmitMatch
        }
      }.otherwise {
        offsetIndexReg := offsetIndexReg + 1.U
      }
    }
  }

  when(io.out.fire && stateReg === sEmitMatch) {
    tokenCountReg := tokenCountReg + 1.U
    when(recordFrameEndReg) {
      stateReg := sDone
    }.otherwise {
      stateReg := sTag
    }
  }

  when(io.done.fire) {
    resetParser()
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, decoded: Int, lanes: Int, ram: Boolean, prefetch: Boolean) =
    this(cap, decoded, lanes, ram, prefetch, false)
}

object EmitSnappyRawTokenParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRawTokenParser(107, 64, 8),
    Array("--target-dir", "build/snappy_raw_token_parser")
  )
}

object EmitSnappyRawTokenParserRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRawTokenParser(
      4810, 4096, 8,
      useBlockRamStorage = true,
      enableReadPrefetch = true),
    Array("--target-dir", "build/snappy_raw_token_parser_ram_storage_4096")
  )
}

object EmitSnappyRawTokenParserRamStorage4096NoPrefetch extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyRawTokenParser(
      4810, 4096, 8,
      useBlockRamStorage = true,
      enableReadPrefetch = false),
    Array("--target-dir",
      "build/snappy_raw_token_parser_ram_storage_4096_no_prefetch")
  )
}
