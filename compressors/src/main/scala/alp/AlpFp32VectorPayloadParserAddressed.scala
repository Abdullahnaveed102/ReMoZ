/*
 * ReMoZ | alp | AlpFp32VectorPayloadParserAddressed
 *
 * - Inputs: cfg (AlpFp32VectorPayloadParseConfig), in (ByteBeat).
 * - Outputs: descriptor, out, result, error, busy.
 */

package modularhwcomp.formats.alp

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum, Valid}
import modularhwcomp.coding.LsbBitReservoirReader
import modularhwcomp.families.alp.{
  AlpFp32SelectedValue,
  AlpFp32VectorArtifactDescriptor,
  AlpFp32VectorPayloadAtom,
  AlpFp32VectorPayloadUnmapper
}
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Frame-scoped metadata required to parse one project ALP1 vector record. */
final class AlpFp32VectorPayloadParseConfig extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val schemeRd = Bool()
  val rightBitWidth = UInt(6.W)
  val leftBitWidth = UInt(2.W)
  val dictionarySize = UInt(4.W)
  val dictionary = Vec(8, UInt(16.W))
  val isValid = Bool()
  // Expected markers on the external vector-record envelope. Standalone
  // users set both; a full-frame parent clears record-start and sets
  // record-end only for the final vector. Internal child framing remains
  // local to this vector in either mode.
  val inputFrameStart = Bool()
  val inputFrameEnd = Bool()
}

/** Terminal result for one exact ALP1 vector-record parse. */
final class AlpFp32VectorParseOutcome extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val byteCount = UInt(16.W)
  val committed = Bool()
  val status = StreamStatus()
}

/**
  * Parses one complete ALP1 vector record into serialization-independent atoms.
  *
  * The scheme-specific vector header is decoded first. Packed decimal deltas,
  * ALP-RD right parts, and ALP-RD dictionary indices are then recovered by the
  * reusable [[LsbBitReservoirReader]]. Three addressed memories retain those
  * fields while positional exception records are validated and applied. Only
  * after the complete byte record is proven canonical does the parser publish
  * its descriptor and replay exactly 1,024 payload atoms in source order.
  *
  * This delayed-publication boundary prevents malformed padding, duplicate side
  * positions, truncated fields, or incorrect miss sentinels from leaking a
  * partial vector to the inverse arithmetic. Input and output remain fully
  * stallable, and all externally visible records are held until accepted.
  */
class AlpFp32VectorPayloadParserAddressed extends Module {
  private val states = Enum(13)
  private val idle = states(0)
  private val headerConfig = states(1)
  private val headerBytes = states(2)
  private val headerWait = states(3)
  private val packedFields = states(4)
  private val packedFinishRequest = states(5)
  private val packedFinishWait = states(6)
  private val sideBytes = states(7)
  private val sideValidate = states(8)
  private val publishDescriptor = states(9)
  private val outputIssue = states(10)
  private val outputWait = states(11)
  private val outputPublish = states(12)

  private val primaryPhase = false.B
  private val secondaryPhase = true.B

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorPayloadParseConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new AlpFp32VectorArtifactDescriptor)
    val out = Decoupled(new AlpFp32VectorPayloadAtom)
    val result = Decoupled(new AlpFp32VectorParseOutcome)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val primaryMemory = SyncReadMem(1024, UInt(32.W))
  private val secondaryMemory = SyncReadMem(1024, UInt(3.W))
  private val sideMemory = SyncReadMem(1024, UInt(32.W))
  private val sideSeenReg = RegInit(VecInit(Seq.fill(1024)(false.B)))

  private val stateReg = RegInit(idle)
  private val configReg = Reg(new AlpFp32VectorPayloadParseConfig)
  private val headerReg = Reg(new AlpFp32VectorHeader)
  private val descriptorReg = Reg(new AlpFp32VectorArtifactDescriptor)
  private val headerByteIndexReg = RegInit(0.U(4.W))
  private val headerInputEndedReg = RegInit(false.B)
  private val phaseReg = RegInit(primaryPhase)
  private val packedByteIndexReg = RegInit(0.U(13.W))
  private val fieldPositionReg = RegInit(0.U(10.W))
  private val sideRecordIndexReg = RegInit(0.U(11.W))
  private val sideByteIndexReg = RegInit(0.U(3.W))
  private val sidePositionReg = RegInit(0.U(10.W))
  private val sideBitsReg = RegInit(0.U(32.W))
  private val candidateSidePositionReg = Reg(UInt(10.W))
  private val candidateSideBitsReg = Reg(UInt(32.W))
  private val outputPositionReg = RegInit(0.U(10.W))
  private val outputPrimaryReg = Reg(UInt(32.W))
  private val outputSecondaryReg = Reg(UInt(3.W))
  private val outputSideReg = Reg(UInt(32.W))
  private val outputNeedsSideReg = RegInit(false.B)
  private val consumedByteCountReg = RegInit(0.U(16.W))
  private val resultReg = Reg(new AlpFp32VectorParseOutcome)
  private val resultValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val abortChildrenReg = RegInit(false.B)

  private val childReset = reset.asBool || abortChildrenReg
  private val headerParser = withReset(childReset) {
    Module(new AlpFp32VectorHeaderParser)
  }
  private val reader = withReset(childReset) {
    Module(new LsbBitReservoirReader(maxReadBits = 32, wordBits = 8))
  }

  abortChildrenReg := false.B
  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.cfg.ready := stateReg === idle && !resultValidReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  io.busy := stateReg =/= idle || resultValidReg

  private val configDictionaryActive = VecInit((0 until 8).map(
    index => index.U < io.cfg.bits.dictionarySize))
  private val configDictionaryUnusedZero = VecInit((0 until 8).map { index =>
    configDictionaryActive(index) || io.cfg.bits.dictionary(index) === 0.U
  }).asUInt.andR
  private val configDictionaryUnique = VecInit((0 until 8).flatMap { left =>
    ((left + 1) until 8).map { right =>
      !configDictionaryActive(left) || !configDictionaryActive(right) ||
        io.cfg.bits.dictionary(left) =/= io.cfg.bits.dictionary(right)
    }
  }).asUInt.andR
  private val configDictionaryFits = VecInit((0 until 8).map { index =>
    !configDictionaryActive(index) ||
      (io.cfg.bits.dictionary(index) >>
        (32.U - io.cfg.bits.rightBitWidth)) === 0.U
  }).asUInt.andR
  private val configExpectedLeftWidth = Mux(
    io.cfg.bits.dictionarySize <= 2.U,
    1.U(2.W),
    Mux(io.cfg.bits.dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
  private val configValid = io.cfg.bits.isValid && Mux(
    io.cfg.bits.schemeRd,
    io.cfg.bits.rightBitWidth >= 16.U &&
      io.cfg.bits.rightBitWidth <= 31.U &&
      io.cfg.bits.leftBitWidth === configExpectedLeftWidth &&
      io.cfg.bits.dictionarySize >= 1.U &&
      io.cfg.bits.dictionarySize <= 8.U &&
      configDictionaryUnusedZero && configDictionaryUnique &&
      configDictionaryFits,
    io.cfg.bits.rightBitWidth === 0.U &&
      io.cfg.bits.leftBitWidth === 0.U &&
      io.cfg.bits.dictionarySize === 0.U &&
      io.cfg.bits.dictionary.asUInt === 0.U)

  private def fail(status: StreamStatus.Type): Unit = {
    resultReg.frameId := configReg.frameId
    resultReg.vectorIndex := configReg.vectorIndex
    resultReg.byteCount := consumedByteCountReg
    resultReg.committed := false.B
    resultReg.status := status
    resultValidReg := true.B
    errorValidReg := true.B
    errorStatusReg := status
    abortChildrenReg := true.B
    stateReg := idle
  }

  private def succeed(): Unit = {
    resultReg.frameId := configReg.frameId
    resultReg.vectorIndex := configReg.vectorIndex
    resultReg.byteCount := consumedByteCountReg
    resultReg.committed := true.B
    resultReg.status := StreamStatus.Success
    resultValidReg := true.B
    stateReg := idle
  }

  headerParser.io.cfg.valid := stateReg === headerConfig
  headerParser.io.cfg.bits.schemeRd := configReg.schemeRd
  headerParser.io.cfg.bits.isValid := configReg.isValid
  headerParser.io.in.valid := stateReg === headerBytes && io.in.valid
  headerParser.io.in.bits.data := io.in.bits.data
  headerParser.io.in.bits.nBytes := io.in.bits.nBytes
  headerParser.io.in.bits.frameStart := headerByteIndexReg === 0.U
  private val headerFinalIndex = Mux(configReg.schemeRd, 1.U, 9.U)
  headerParser.io.in.bits.frameEnd := headerByteIndexReg === headerFinalIndex
  headerParser.io.out.ready := stateReg === headerWait

  private val phaseWidth = Mux(
    phaseReg === primaryPhase,
    Mux(configReg.schemeRd, configReg.rightBitWidth, headerReg.bitWidth),
    configReg.leftBitWidth)
  private val packedBitCount = phaseWidth * 1024.U
  private val packedByteCount = ((packedBitCount + 7.U) >> 3)(12, 0)
  private val phaseIsFinal = !configReg.schemeRd || phaseReg === secondaryPhase
  private val packedByteIsFinal = packedByteIndexReg + 1.U === packedByteCount
  private val packedEndsRecord =
    phaseIsFinal && headerReg.exceptionCount === 0.U && packedByteIsFinal

  reader.io.in.valid := stateReg === packedFields &&
    packedByteIndexReg < packedByteCount && io.in.valid
  reader.io.in.bits.data := io.in.bits.data(7, 0)
  reader.io.in.bits.validBits := 8.U
  reader.io.in.bits.frameStart := packedByteIndexReg === 0.U
  reader.io.in.bits.frameEnd := packedByteIsFinal
  reader.io.request.valid := stateReg === packedFields ||
    stateReg === packedFinishRequest
  reader.io.request.bits.bitCount := Mux(
    stateReg === packedFinishRequest, 0.U, phaseWidth)
  reader.io.request.bits.finishFrame := stateReg === packedFinishRequest
  reader.io.out.ready := stateReg === packedFields ||
    stateReg === packedFinishWait

  private val sideRecordBytes = Mux(configReg.schemeRd, 4.U, 6.U)
  private val sideByteIsFinal = sideByteIndexReg + 1.U === sideRecordBytes
  private val sideRecordIsFinal =
    sideRecordIndexReg + 1.U === headerReg.exceptionCount
  private val sideEndsRecord = sideRecordIsFinal && sideByteIsFinal

  private val nextSidePosition = WireDefault(sidePositionReg)
  private val nextSideBits = WireDefault(sideBitsReg)
  when(sideByteIndexReg === 0.U) {
    nextSidePosition := Cat(sidePositionReg(9, 8), io.in.bits.data(7, 0))
  }.elsewhen(sideByteIndexReg === 1.U) {
    nextSidePosition := Cat(io.in.bits.data(1, 0), sidePositionReg(7, 0))
  }.elsewhen(sideByteIndexReg === 2.U) {
    nextSideBits := Cat(sideBitsReg(31, 8), io.in.bits.data(7, 0))
  }.elsewhen(sideByteIndexReg === 3.U) {
    nextSideBits := Cat(sideBitsReg(31, 16), io.in.bits.data(7, 0),
      sideBitsReg(7, 0))
  }.elsewhen(sideByteIndexReg === 4.U) {
    nextSideBits := Cat(sideBitsReg(31, 24), io.in.bits.data(7, 0),
      sideBitsReg(15, 0))
  }.otherwise {
    nextSideBits := Cat(io.in.bits.data(7, 0), sideBitsReg(23, 0))
  }

  private val sideFinalAccepted = stateReg === sideBytes && io.in.fire &&
    sideByteIsFinal
  private val sideSecondaryRead = secondaryMemory.read(
    nextSidePosition, sideFinalAccepted && configReg.schemeRd)

  private val outputReadEnable = stateReg === outputIssue
  private val outputPrimaryRead =
    primaryMemory.read(outputPositionReg, outputReadEnable)
  private val outputSecondaryRead =
    secondaryMemory.read(outputPositionReg, outputReadEnable)
  private val outputSideRead =
    sideMemory.read(outputPositionReg,
      outputReadEnable && sideSeenReg(outputPositionReg))

  io.in.ready := Mux(
    stateReg === headerBytes,
    headerParser.io.in.ready,
    Mux(
      stateReg === packedFields && packedByteIndexReg < packedByteCount,
      reader.io.in.ready,
      stateReg === sideBytes))

  io.descriptor.valid := stateReg === publishDescriptor
  io.descriptor.bits := descriptorReg

  io.out.valid := stateReg === outputPublish
  io.out.bits.schemeRd := configReg.schemeRd
  io.out.bits.primaryBits := outputPrimaryReg
  io.out.bits.primaryWidth := Mux(
    configReg.schemeRd, configReg.rightBitWidth, headerReg.bitWidth)
  io.out.bits.secondaryBits := Mux(
    configReg.schemeRd, outputSecondaryReg, 0.U)
  io.out.bits.secondaryWidth := Mux(
    configReg.schemeRd, configReg.leftBitWidth, 0.U)
  io.out.bits.needsSide := outputNeedsSideReg
  io.out.bits.sidePosition := outputPositionReg
  io.out.bits.sideBits := Mux(outputNeedsSideReg, outputSideReg, 0.U)
  io.out.bits.sideWidth := Mux(
    outputNeedsSideReg,
    Mux(configReg.schemeRd, 32.U - configReg.rightBitWidth, 32.U),
    0.U)
  io.out.bits.frameStart := outputPositionReg === 0.U
  io.out.bits.frameEnd := outputPositionReg === 1023.U
  io.out.bits.isValid := true.B

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    consumedByteCountReg := 0.U
    headerByteIndexReg := 0.U
    headerInputEndedReg := false.B
    phaseReg := primaryPhase
    packedByteIndexReg := 0.U
    fieldPositionReg := 0.U
    sideRecordIndexReg := 0.U
    sideByteIndexReg := 0.U
    sidePositionReg := 0.U
    sideBitsReg := 0.U
    outputPositionReg := 0.U
    for (position <- 0 until 1024) {
      sideSeenReg(position) := false.B
    }
    when(configValid) {
      stateReg := headerConfig
    }.otherwise {
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.vectorIndex := io.cfg.bits.vectorIndex
      resultReg.byteCount := 0.U
      resultReg.committed := false.B
      resultReg.status := StreamStatus.ProtocolViolation
      resultValidReg := true.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      abortChildrenReg := true.B
    }
  }

  when(stateReg === headerConfig && headerParser.io.cfg.fire) {
    stateReg := headerBytes
  }

  when(stateReg === headerBytes && io.in.fire) {
    val finalHeaderByte = headerByteIndexReg === headerFinalIndex
    val markerValid =
      io.in.bits.nBytes === 1.U &&
        io.in.bits.frameStart ===
          (configReg.inputFrameStart && headerByteIndexReg === 0.U) &&
        (!io.in.bits.frameEnd ||
          (configReg.inputFrameEnd && finalHeaderByte))
    when(markerValid) {
      consumedByteCountReg := consumedByteCountReg + 1.U
      when(finalHeaderByte) {
        headerInputEndedReg := io.in.bits.frameEnd
        stateReg := headerWait
      }.otherwise {
        headerByteIndexReg := headerByteIndexReg + 1.U
      }
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === headerWait && headerParser.io.out.fire) {
    val parsed = headerParser.io.out.bits
    val hasPayload = parsed.schemeRd || parsed.bitWidth =/= 0.U ||
      parsed.exceptionCount =/= 0.U
    when(!parsed.isValid || parsed.schemeRd =/= configReg.schemeRd ||
        headerInputEndedReg =/=
          (!hasPayload && configReg.inputFrameEnd)) {
      fail(StreamStatus.MalformedStream)
    }.otherwise {
      headerReg := parsed
      descriptorReg.frameId := configReg.frameId
      descriptorReg.vectorIndex := configReg.vectorIndex
      descriptorReg.metadata.schemeRd := configReg.schemeRd
      descriptorReg.metadata.factor := parsed.factor
      descriptorReg.metadata.exponent := parsed.exponent
      descriptorReg.metadata.rightBitWidth := configReg.rightBitWidth
      descriptorReg.metadata.leftBitWidth := configReg.leftBitWidth
      descriptorReg.metadata.dictionarySize := configReg.dictionarySize
      descriptorReg.metadata.dictionary := configReg.dictionary
      descriptorReg.metadata.replacementBits := 0.U
      descriptorReg.metadata.baseBits := parsed.baseBits
      descriptorReg.metadata.bitWidth := parsed.bitWidth
      descriptorReg.metadata.exceptionCount := parsed.exceptionCount
      descriptorReg.metadata.sampleCount := 1024.U
      descriptorReg.metadata.isValid := true.B
      descriptorReg.artifactAvailable := true.B
      phaseReg := primaryPhase
      packedByteIndexReg := 0.U
      fieldPositionReg := 0.U
      when(!configReg.schemeRd && parsed.bitWidth === 0.U) {
        when(parsed.exceptionCount === 0.U) {
          stateReg := publishDescriptor
        }.otherwise {
          stateReg := sideBytes
        }
      }.otherwise {
        stateReg := packedFields
      }
    }
  }

  when(stateReg === packedFields && reader.io.in.fire) {
    val externalMarkerValid =
      io.in.bits.nBytes === 1.U && !io.in.bits.frameStart &&
        io.in.bits.frameEnd ===
          (packedEndsRecord && configReg.inputFrameEnd)
    when(externalMarkerValid) {
      consumedByteCountReg := consumedByteCountReg + 1.U
      packedByteIndexReg := packedByteIndexReg + 1.U
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === packedFields && reader.io.out.fire) {
    val responseValid = !reader.io.out.bits.frameEnd &&
      reader.io.out.bits.bitCount === phaseWidth
    when(responseValid) {
      when(phaseReg === primaryPhase) {
        primaryMemory.write(fieldPositionReg, reader.io.out.bits.data(31, 0))
      }.otherwise {
        secondaryMemory.write(fieldPositionReg, reader.io.out.bits.data(2, 0))
      }
      when(fieldPositionReg === 1023.U) {
        stateReg := packedFinishRequest
      }.otherwise {
        fieldPositionReg := fieldPositionReg + 1.U
      }
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === packedFinishRequest && reader.io.request.fire) {
    stateReg := packedFinishWait
  }

  when(stateReg === packedFinishWait && reader.io.out.fire) {
    val finishValid = reader.io.out.bits.frameEnd &&
      reader.io.out.bits.bitCount === 0.U && !reader.io.out.bits.data.orR
    when(!finishValid) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(configReg.schemeRd && phaseReg === primaryPhase) {
      phaseReg := secondaryPhase
      packedByteIndexReg := 0.U
      fieldPositionReg := 0.U
      stateReg := packedFields
    }.elsewhen(headerReg.exceptionCount =/= 0.U) {
      sideRecordIndexReg := 0.U
      sideByteIndexReg := 0.U
      sidePositionReg := 0.U
      sideBitsReg := 0.U
      stateReg := sideBytes
    }.otherwise {
      stateReg := publishDescriptor
    }
  }

  when(stateReg === sideBytes && io.in.fire) {
    val positionHighValid =
      sideByteIndexReg =/= 1.U || io.in.bits.data(7, 2) === 0.U
    val markerValid = io.in.bits.nBytes === 1.U &&
      !io.in.bits.frameStart && io.in.bits.frameEnd ===
        (sideEndsRecord && configReg.inputFrameEnd)
    when(positionHighValid && markerValid) {
      consumedByteCountReg := consumedByteCountReg + 1.U
      sidePositionReg := nextSidePosition
      sideBitsReg := nextSideBits
      when(sideByteIsFinal) {
        candidateSidePositionReg := nextSidePosition
        candidateSideBitsReg := nextSideBits
        stateReg := sideValidate
      }.otherwise {
        sideByteIndexReg := sideByteIndexReg + 1.U
      }
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  private val packedMissMask =
    ((1.U(4.W) << configReg.leftBitWidth) - 1.U)(2, 0)
  private val packedMissIndex =
    configReg.dictionarySize(2, 0) & packedMissMask
  private val candidateSideFits = !configReg.schemeRd ||
    (candidateSideBitsReg >> (32.U - configReg.rightBitWidth)) === 0.U
  private val candidateSideValid = candidateSidePositionReg < 1024.U &&
    !sideSeenReg(candidateSidePositionReg) && candidateSideFits &&
    (!configReg.schemeRd || sideSecondaryRead === packedMissIndex)

  when(stateReg === sideValidate) {
    when(candidateSideValid) {
      sideMemory.write(candidateSidePositionReg, candidateSideBitsReg)
      sideSeenReg(candidateSidePositionReg) := true.B
      when(sideRecordIndexReg + 1.U === headerReg.exceptionCount) {
        stateReg := publishDescriptor
      }.otherwise {
        sideRecordIndexReg := sideRecordIndexReg + 1.U
        sideByteIndexReg := 0.U
        sidePositionReg := 0.U
        sideBitsReg := 0.U
        stateReg := sideBytes
      }
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === publishDescriptor && io.descriptor.fire) {
    outputPositionReg := 0.U
    stateReg := outputIssue
  }

  when(stateReg === outputIssue) {
    outputNeedsSideReg := sideSeenReg(outputPositionReg)
    stateReg := outputWait
  }

  when(stateReg === outputWait) {
    outputPrimaryReg := Mux(
      !configReg.schemeRd && headerReg.bitWidth === 0.U,
      0.U,
      outputPrimaryRead)
    outputSecondaryReg := Mux(
      configReg.schemeRd, outputSecondaryRead, 0.U)
    outputSideReg := Mux(outputNeedsSideReg, outputSideRead, 0.U)
    stateReg := outputPublish
  }

  when(stateReg === outputPublish && io.out.fire) {
    when(outputPositionReg === 1023.U) {
      succeed()
    }.otherwise {
      outputPositionReg := outputPositionReg + 1.U
      stateReg := outputIssue
    }
  }

  when(headerParser.io.error.valid && stateReg =/= idle) {
    fail(headerParser.io.error.bits)
  }
  when(reader.io.error.valid && stateReg =/= idle) {
    fail(reader.io.error.bits)
  }

  when(io.result.fire) {
    resultValidReg := false.B
    consumedByteCountReg := 0.U
  }
}

/** Exact vector-byte inverse path through the logical unmapper. */
class AlpFp32VectorPayloadDecodePath extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorPayloadParseConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new AlpFp32SelectedValue)
    val result = Decoupled(new AlpFp32VectorParseOutcome)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val parser = Module(new AlpFp32VectorPayloadParserAddressed)
  private val unmapper = Module(new AlpFp32VectorPayloadUnmapper)

  parser.io.cfg <> io.cfg
  parser.io.in <> io.in
  unmapper.io.cfg.valid := parser.io.descriptor.valid
  unmapper.io.cfg.bits := parser.io.descriptor.bits.metadata
  parser.io.descriptor.ready := unmapper.io.cfg.ready
  unmapper.io.in <> parser.io.out
  io.out <> unmapper.io.out
  io.result <> parser.io.result
  io.error := parser.io.error
  io.busy := parser.io.busy
}

object EmitAlpFp32VectorPayloadParserAddressed extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadParserAddressed,
    Array(
      "--target-dir",
      "build/alp_fp32_vector_payload_parser_addressed"))
}

object EmitAlpFp32VectorPayloadDecodePath extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadDecodePath,
    Array("--target-dir", "build/alp_fp32_vector_payload_decode_path"))
}
