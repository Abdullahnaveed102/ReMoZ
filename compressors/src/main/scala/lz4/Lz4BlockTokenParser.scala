/*
 * ReMoZ | lz4 | Lz4BlockTokenParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (LzToken), done (Bool), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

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
  * Parses one retained standard LZ4 block directly into narrow shared-LZ tokens.
  *
  * Sequence metadata, offsets, extensions, and decoded capacity are validated
  * before any literal from that sequence becomes visible. Literal bytes are
  * then gathered into at most `tokenLiteralBytes` lanes, avoiding the former
  * max-block-wide `Lz4Sequence` record and its dynamic shifts. The retained
  * payload can use either the bounded register baseline or addressed block RAM
  * without changing the validated output-token contract.
  */
class Lz4BlockTokenParser(
    val maxBlockBytes: Int = 96,
    val maxDecodedBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val useBlockRamStorage: Boolean = false,
    val enableReadPrefetch: Boolean = true,
    val forwardRamResponse: Boolean = false
) extends Module {
  require(maxBlockBytes >= 1)
  require(maxDecodedBytes >= 1)
  require(tokenLiteralBytes >= 1)
  require(tokenLiteralBytes <= maxDecodedBytes)

  private val blockCountBits = log2Ceil(maxBlockBytes + 1)
  private val blockIndexBits = math.max(1, log2Ceil(maxBlockBytes))
  private val chunkCountBits = math.max(1, log2Ceil(tokenLiteralBytes + 1))
  private val decodedCountBits = math.max(1, log2Ceil(maxDecodedBytes + 1))

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new LzToken(tokenLiteralBytes))
    val done  = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val sCollect :: sToken :: sLiteralExtension :: sClassifyLiterals :: sOffsetLow :: sOffsetHigh :: sMatchExtension :: sLoadLiteral :: sEmitLiteral :: sEmitMatch :: Nil = Enum(10)
  val stateReg = RegInit(sCollect)

  val payloadStore = Module(new PrefetchedAddressedByteStore(
    math.max(2, maxBlockBytes), useBlockRamStorage, enableReadPrefetch, forwardRamResponse))

  // This store uses pulse-qualified scalar fields rather than DecoupledIO.
  // Bind every physical field to its native contract endpoint so parent-owned
  // control cannot be represented by metadata alone in composition evidence.
  private val payloadStoreEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "lz4-payload-store", payloadStore.nativeModuleContract),
    payloadStore.nativeModuleContract)
  private val payloadStoreConnections = new ContractCheckedConnectionLedger(
    ModuleIdentity.requireValid(
      "modularhwcomp.production.lz4-prefetched-payload-store-boundary"),
    Vector(payloadStoreEntry))
  payloadStoreConnections.bindParentOwnedFields(
    payloadStore,
    payloadStoreEntry,
    PortDirection.Input,
    "write",
    Vector(
      payloadStore.io.writeEnable -> "writeEnable",
      payloadStore.io.writeAddress -> "writeAddress",
      payloadStore.io.writeData -> "writeData"),
    "LZ4 parser parent owns the bounded payload retain phase")
  payloadStoreConnections.bindParentOwnedFields(
    payloadStore,
    payloadStoreEntry,
    PortDirection.Input,
    "lookup",
    Vector(
      payloadStore.io.lookupValid -> "lookupValid",
      payloadStore.io.lookupAddress -> "lookupAddress",
      payloadStore.io.consume -> "consume"),
    "LZ4 parser parent owns exact-address lookup and retirement")
  payloadStoreConnections.bindParentOwnedFields(
    payloadStore,
    payloadStoreEntry,
    PortDirection.Output,
    "data",
    Vector(
      payloadStore.io.dataValid -> "dataValid",
      payloadStore.io.data -> "data"),
    "LZ4 parser parent consumes the exact held byte response")
  private[modularhwcomp] val checkedPhysicalPayloadStore:
      CheckedPhysicalConnectionGraph = payloadStoreConnections.seal()
  val collectCountReg  = RegInit(0.U(blockCountBits.W))
  val payloadLengthReg = RegInit(0.U(blockCountBits.W))
  val parseIndexReg    = RegInit(0.U(blockCountBits.W))
  val tokenReg         = RegInit(0.U(8.W))
  val literalLengthReg = RegInit(0.U(decodedCountBits.W))
  val literalStartReg  = RegInit(0.U(blockCountBits.W))
  val offsetLowReg     = RegInit(0.U(8.W))
  val offsetReg        = RegInit(0.U(16.W))
  val matchLengthReg   = RegInit(0.U(decodedCountBits.W))
  val sequenceHasMatchReg = RegInit(false.B)
  val sequenceFrameEndReg = RegInit(false.B)
  val producedReg      = RegInit(0.U(decodedCountBits.W))
  val tokenCountReg    = RegInit(0.U(blockCountBits.W))

  val literalReadIndexReg = RegInit(0.U(blockCountBits.W))
  val literalEmittedReg   = RegInit(0.U(decodedCountBits.W))
  val chunkFillReg        = RegInit(0.U(chunkCountBits.W))
  val chunkLengthReg      = RegInit(0.U(chunkCountBits.W))
  val chunkBytesReg       = Reg(Vec(tokenLiteralBytes, UInt(8.W)))

  val doneReg       = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorBitsReg  = RegInit(StreamStatus.Success)

  // The shared store presents the requested byte by exact address and
  // prefetches its sequential successor for RAM-backed parsing.
  val readConsumed = WireDefault(false.B)
  val parseReadState = stateReg === sToken ||
    stateReg === sLiteralExtension ||
    stateReg === sOffsetLow ||
    stateReg === sOffsetHigh ||
    stateReg === sMatchExtension
  val literalReadState = stateReg === sLoadLiteral
  val requestedIndex = Mux(
    literalReadState, literalReadIndexReg, parseIndexReg)
  val readNeeded = (parseReadState &&
    parseIndexReg < payloadLengthReg) ||
    (literalReadState && literalReadIndexReg < payloadLengthReg)

  payloadStore.io.writeEnable  := false.B
  payloadStore.io.writeAddress := collectCountReg(blockIndexBits - 1, 0)
  payloadStore.io.writeData    := io.in.bits.data(7, 0)
  payloadStore.io.lookupValid   := readNeeded
  payloadStore.io.lookupAddress := requestedIndex(blockIndexBits - 1, 0)
  payloadStore.io.consume       := readConsumed

  val byteAvailable = payloadStore.io.dataValid
  val parseByte = payloadStore.io.data
  val nextParseIndex = parseIndexReg + 1.U
  val literalReadByte = payloadStore.io.data
  val packedLiteral = Cat(chunkBytesReg.reverse)
  val finalLiteralChunk =
    literalEmittedReg + chunkLengthReg === literalLengthReg

  io.in.ready := stateReg === sCollect
  io.out.valid := stateReg === sEmitLiteral || stateReg === sEmitMatch
  io.out.bits.kind := Mux(
    stateReg === sEmitLiteral, LzTokenKind.Literal, LzTokenKind.Match)
  io.out.bits.literalData :=
    Mux(stateReg === sEmitLiteral, packedLiteral, 0.U)
  io.out.bits.literalLength :=
    Mux(stateReg === sEmitLiteral, chunkLengthReg, 0.U)
  io.out.bits.offset :=
    Mux(stateReg === sEmitMatch, offsetReg, 0.U)
  io.out.bits.matchLength :=
    Mux(stateReg === sEmitMatch, matchLengthReg, 0.U)
  io.out.bits.frameStart := tokenCountReg === 0.U
  io.out.bits.frameEnd := sequenceFrameEndReg &&
    Mux(sequenceHasMatchReg, stateReg === sEmitMatch, finalLiteralChunk)

  io.done := doneReg
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg

  doneReg := false.B
  errorValidReg := false.B

  private def clearChunk(): Unit = {
    chunkFillReg := 0.U
    chunkLengthReg := 0.U
    for (lane <- 0 until tokenLiteralBytes) {
      chunkBytesReg(lane) := 0.U
    }
  }

  private def resetParser(): Unit = {
    stateReg := sCollect
    collectCountReg := 0.U
    payloadLengthReg := 0.U
    parseIndexReg := 0.U
    producedReg := 0.U
    tokenCountReg := 0.U
    literalEmittedReg := 0.U
    clearChunk()
  }

  private def fail(status: StreamStatus.Type): Unit = {
    resetParser()
    errorValidReg := true.B
    errorBitsReg := status
  }

  private def beginEmission(
      literalStart: UInt,
      hasMatch: Bool,
      offset: UInt,
      matchLength: UInt,
      frameEnd: Bool,
      projected: UInt
  ): Unit = {
    literalStartReg := literalStart
    literalReadIndexReg := literalStart
    literalEmittedReg := 0.U
    sequenceHasMatchReg := hasMatch
    sequenceFrameEndReg := frameEnd
    offsetReg := offset
    matchLengthReg := matchLength
    producedReg := projected
    clearChunk()

    when(literalLengthReg =/= 0.U) {
      stateReg := sLoadLiteral
    }.elsewhen(hasMatch) {
      stateReg := sEmitMatch
    }.otherwise {
      doneReg := true.B
      resetParser()
    }
  }

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (collectCountReg === 0.U)
    val capacityInvalid = collectCountReg >= maxBlockBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid

    when(invalid) {
      fail(Mux(capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation))
    }.otherwise {
      payloadStore.io.writeEnable := true.B
      collectCountReg := collectCountReg + 1.U
      when(io.in.bits.frameEnd) {
        payloadLengthReg := collectCountReg + 1.U
        parseIndexReg := 0.U
        producedReg := 0.U
        tokenCountReg := 0.U
        stateReg := sToken
      }
    }
  }

  when(stateReg === sToken) {
    when(parseIndexReg >= payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val literalNibble = parseByte(7, 4)
      tokenReg := parseByte
      literalLengthReg := literalNibble
      matchLengthReg := parseByte(3, 0) +& 4.U
      parseIndexReg := nextParseIndex
      when(literalNibble === 15.U) {
        stateReg := sLiteralExtension
      }.otherwise {
        stateReg := sClassifyLiterals
      }
    }
  }

  when(stateReg === sLiteralExtension) {
    when(parseIndexReg >= payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val extended = literalLengthReg +& parseByte
      val overflow = extended > maxDecodedBytes.U
      val unterminated = parseByte === 255.U &&
        nextParseIndex === payloadLengthReg
      parseIndexReg := nextParseIndex

      when(overflow || unterminated) {
        fail(Mux(overflow,
          StreamStatus.CapacityExceeded,
          StreamStatus.MalformedStream))
      }.otherwise {
        literalLengthReg := extended(decodedCountBits - 1, 0)
        when(parseByte =/= 255.U) {
          stateReg := sClassifyLiterals
        }
      }
    }
  }

  when(stateReg === sClassifyLiterals) {
    val literalEnd = parseIndexReg +& literalLengthReg
    val literalOverflow = literalEnd > payloadLengthReg ||
      literalLengthReg > maxDecodedBytes.U
    val projected = producedReg +& literalLengthReg
    val decodedOverflow = projected > maxDecodedBytes.U
    literalStartReg := parseIndexReg

    when(literalOverflow || decodedOverflow) {
      fail(StreamStatus.CapacityExceeded)
    }.elsewhen(literalEnd === payloadLengthReg) {
      beginEmission(
        parseIndexReg, false.B, 0.U, 0.U, true.B, projected)
    }.elsewhen(literalEnd + 2.U > payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.otherwise {
      parseIndexReg := literalEnd(blockCountBits - 1, 0)
      stateReg := sOffsetLow
    }
  }

  when(stateReg === sOffsetLow) {
    when(parseIndexReg >= payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      offsetLowReg := parseByte
      parseIndexReg := nextParseIndex
      stateReg := sOffsetHigh
    }
  }

  when(stateReg === sOffsetHigh) {
    when(parseIndexReg >= payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val completedOffset = Cat(parseByte, offsetLowReg)
      val available = producedReg +& literalLengthReg
      val offsetInvalid = completedOffset === 0.U ||
        completedOffset > available
      parseIndexReg := nextParseIndex
      offsetReg := completedOffset

      when(offsetInvalid) {
        fail(StreamStatus.InvalidOffset)
      }.elsewhen(tokenReg(3, 0) === 15.U) {
        stateReg := sMatchExtension
      }.otherwise {
        val projected = available +& matchLengthReg
        when(projected > maxDecodedBytes.U) {
          fail(StreamStatus.CapacityExceeded)
        }.otherwise {
          beginEmission(
            literalStartReg,
            true.B,
            completedOffset,
            matchLengthReg,
            nextParseIndex === payloadLengthReg,
            projected)
        }
      }
    }
  }

  when(stateReg === sMatchExtension) {
    when(parseIndexReg >= payloadLengthReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(byteAvailable) {
      readConsumed := true.B
      val extended = matchLengthReg +& parseByte
      val overflow = extended > maxDecodedBytes.U
      val unterminated = parseByte === 255.U &&
        nextParseIndex === payloadLengthReg
      parseIndexReg := nextParseIndex

      when(overflow || unterminated) {
        fail(Mux(overflow,
          StreamStatus.CapacityExceeded,
          StreamStatus.MalformedStream))
      }.otherwise {
        matchLengthReg := extended(decodedCountBits - 1, 0)
        when(parseByte =/= 255.U) {
          val available = producedReg +& literalLengthReg
          val projected =
            available +& extended(decodedCountBits - 1, 0)
          when(projected > maxDecodedBytes.U) {
            fail(StreamStatus.CapacityExceeded)
          }.otherwise {
            beginEmission(
              literalStartReg,
              true.B,
              offsetReg,
              extended(decodedCountBits - 1, 0),
              nextParseIndex === payloadLengthReg,
              projected)
          }
        }
      }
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
      when(sequenceHasMatchReg) {
        stateReg := sEmitMatch
      }.otherwise {
        doneReg := true.B
        resetParser()
      }
    }.otherwise {
      clearChunk()
      stateReg := sLoadLiteral
    }
  }

  when(io.out.fire && stateReg === sEmitMatch) {
    tokenCountReg := tokenCountReg + 1.U
    when(sequenceFrameEndReg) {
      doneReg := true.B
      resetParser()
    }.otherwise {
      stateReg := sToken
    }
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, decoded: Int, lanes: Int, ram: Boolean, prefetch: Boolean) =
    this(cap, decoded, lanes, ram, prefetch, false)
}

object EmitLz4BlockTokenParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4BlockTokenParser(96, 64, 8),
    Array("--target-dir", "build/lz4_block_token_parser")
  )
}

object EmitLz4BlockTokenParserRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4BlockTokenParser(
      4144, 4096, 8, useBlockRamStorage = true),
    Array("--target-dir", "build/lz4_block_token_parser_ram_storage_4096")
  )
}

object EmitLz4BlockTokenParserRamStorage4096NoPrefetch extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4BlockTokenParser(
      4144, 4096, 8,
      useBlockRamStorage = true,
      enableReadPrefetch = false),
    Array("--target-dir",
      "build/lz4_block_token_parser_ram_storage_4096_no_prefetch")
  )
}
