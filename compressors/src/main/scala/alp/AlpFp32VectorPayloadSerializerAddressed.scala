/*
 * ReMoZ | alp | AlpFp32VectorPayloadSerializerAddressed
 *
 * - Inputs: command (AlpFp32VectorArtifactDescriptor), readOut
 *   (AlpFp32VectorArtifactReadResponse).
 * - Outputs: read, out, result, error, busy.
 */

package modularhwcomp.formats.alp

import chisel3._
import chisel3.util.{Cat, Decoupled, Enum, MuxLookup, Valid}
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.families.alp.{
  AlpFp32VectorArtifactDescriptor,
  AlpFp32VectorArtifactReadRequest,
  AlpFp32VectorArtifactReadResponse,
  AlpFp32VectorPayloadMapper
}
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Terminal result for one addressed ALP1 vector-record serialization. */
final class AlpFp32VectorSerializeOutcome extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val byteCount = UInt(16.W)
  val committed = Bool()
  val status = StreamStatus()
}

/**
  * Serializes one retained ALP vector to the exact project ALP1 byte grammar.
  *
  * The serializer first emits the reciprocal scheme-specific vector header.
  * It then replays the addressed artifact through
  * [[AlpFp32VectorPayloadMapper]]: one pass packs decimal FOR deltas, while
  * ALP-RD uses separate right-part and dictionary-index passes. A final pass
  * emits ordered positional exceptions. Every packed field uses the reusable
  * [[LsbBitReservoirWriter]], so LSB order and terminal zero padding have one
  * shared implementation.
  *
  * The source artifact remains owned by the caller. A successful outcome is
  * published only after the final byte transfers and the observed exception
  * count matches the descriptor. Failed commands or replies publish a
  * non-committed outcome; a parent may then release the artifact safely.
  */
class AlpFp32VectorPayloadSerializerAddressed extends Module {
  private val states = Enum(10)
  private val idle = states(0)
  private val headerSend = states(1)
  private val headerEmit = states(2)
  private val mapperConfig = states(3)
  private val readIssue = states(4)
  private val readWait = states(5)
  private val mapperWait = states(6)
  private val packerFinish = states(7)
  private val sideBytes = states(8)
  private val outcome = states(9)

  private val primaryPhase = 0.U(2.W)
  private val secondaryPhase = 1.U(2.W)
  private val sideAuditPhase = 2.U(2.W)
  private val sideEmitPhase = 3.U(2.W)

  val io = IO(new Bundle {
    val command =
      Flipped(Decoupled(new AlpFp32VectorArtifactDescriptor))
    val read = Decoupled(new AlpFp32VectorArtifactReadRequest)
    val readOut =
      Flipped(Decoupled(new AlpFp32VectorArtifactReadResponse))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new AlpFp32VectorSerializeOutcome)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val stateReg = RegInit(idle)
  private val commandReg = Reg(new AlpFp32VectorArtifactDescriptor)
  private val phaseReg = RegInit(primaryPhase)
  private val positionReg = RegInit(0.U(10.W))
  private val sideSeenReg = RegInit(0.U(11.W))
  private val sidePositionReg = Reg(UInt(10.W))
  private val sideBitsReg = Reg(UInt(32.W))
  private val sideByteIndexReg = RegInit(0.U(3.W))
  private val sideRecordFinalReg = RegInit(false.B)
  private val emittedByteCountReg = RegInit(0.U(16.W))
  private val resultReg = Reg(new AlpFp32VectorSerializeOutcome)
  private val resultValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val abortChildrenReg = RegInit(false.B)

  private val childReset = reset.asBool || abortChildrenReg
  private val header = withReset(childReset) {
    Module(new AlpFp32VectorHeaderSerializer)
  }
  private val mapper = withReset(childReset) {
    Module(new AlpFp32VectorPayloadMapper)
  }
  private val packer = withReset(childReset) {
    Module(new LsbBitReservoirWriter(maxFieldBits = 32, wordBits = 8))
  }

  abortChildrenReg := false.B
  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  io.command.ready :=
    stateReg === idle && !resultValidReg && !abortChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  io.busy := stateReg =/= idle || resultValidReg

  private val metadata = commandReg.metadata
  private val commandMetadata = io.command.bits.metadata
  private val commandDictionaryActive = VecInit((0 until 8).map(
    index => index.U < commandMetadata.dictionarySize))
  private val commandDictionaryUnusedZero =
    VecInit((0 until 8).map { index =>
      commandDictionaryActive(index) ||
        commandMetadata.dictionary(index) === 0.U
    }).asUInt.andR
  private val commandDictionaryUnique =
    VecInit((0 until 8).flatMap { left =>
      ((left + 1) until 8).map { right =>
        !commandDictionaryActive(left) ||
          !commandDictionaryActive(right) ||
          commandMetadata.dictionary(left) =/=
            commandMetadata.dictionary(right)
      }
    }).asUInt.andR
  private val commandDictionaryFits =
    VecInit((0 until 8).map { index =>
      !commandDictionaryActive(index) ||
        (commandMetadata.dictionary(index) >>
          (32.U - commandMetadata.rightBitWidth)) === 0.U
    }).asUInt.andR
  private val commandExpectedLeftWidth = Mux(
    commandMetadata.dictionarySize <= 2.U,
    1.U(2.W),
    Mux(commandMetadata.dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
  private val commandValid =
    io.command.bits.artifactAvailable &&
      io.command.bits.metadata.isValid &&
      io.command.bits.metadata.sampleCount === 1024.U &&
      io.command.bits.metadata.exceptionCount <= 1024.U &&
      Mux(
        io.command.bits.metadata.schemeRd,
        io.command.bits.metadata.factor === 0.U &&
          io.command.bits.metadata.exponent === 0.U &&
          io.command.bits.metadata.rightBitWidth >= 16.U &&
          io.command.bits.metadata.rightBitWidth <= 31.U &&
          io.command.bits.metadata.leftBitWidth ===
            commandExpectedLeftWidth &&
          io.command.bits.metadata.dictionarySize >= 1.U &&
          io.command.bits.metadata.dictionarySize <= 8.U &&
          io.command.bits.metadata.replacementBits === 0.U &&
          io.command.bits.metadata.baseBits === 0.U &&
          io.command.bits.metadata.bitWidth === 0.U &&
          commandDictionaryUnusedZero &&
          commandDictionaryUnique &&
          commandDictionaryFits,
        io.command.bits.metadata.factor <= 9.U &&
          io.command.bits.metadata.exponent <= 10.U &&
          io.command.bits.metadata.factor <=
            io.command.bits.metadata.exponent &&
          io.command.bits.metadata.rightBitWidth === 0.U &&
          io.command.bits.metadata.leftBitWidth === 0.U &&
          io.command.bits.metadata.dictionarySize === 0.U &&
          io.command.bits.metadata.dictionary.asUInt === 0.U &&
          io.command.bits.metadata.bitWidth <= 32.U)

  private def fail(status: StreamStatus.Type): Unit = {
    resultReg.frameId := commandReg.frameId
    resultReg.vectorIndex := commandReg.vectorIndex
    resultReg.byteCount := emittedByteCountReg
    resultReg.committed := false.B
    resultReg.status := status
    resultValidReg := true.B
    errorValidReg := true.B
    errorStatusReg := status
    abortChildrenReg := true.B
    stateReg := outcome
  }

  private def succeed(nextByteCount: UInt): Unit = {
    resultReg.frameId := commandReg.frameId
    resultReg.vectorIndex := commandReg.vectorIndex
    resultReg.byteCount := nextByteCount
    resultReg.committed := true.B
    resultReg.status := StreamStatus.Success
    resultValidReg := true.B
    abortChildrenReg := true.B
    stateReg := outcome
  }

  header.io.in.valid := stateReg === headerSend
  header.io.in.bits.schemeRd := metadata.schemeRd
  header.io.in.bits.factor := metadata.factor
  header.io.in.bits.exponent := metadata.exponent
  header.io.in.bits.bitWidth := metadata.bitWidth
  header.io.in.bits.baseBits := metadata.baseBits
  header.io.in.bits.exceptionCount := metadata.exceptionCount
  header.io.in.bits.isValid := metadata.isValid

  mapper.io.cfg.valid := stateReg === mapperConfig
  mapper.io.cfg.bits := metadata

  io.read.valid := stateReg === readIssue
  io.read.bits.frameId := commandReg.frameId
  io.read.bits.vectorIndex := commandReg.vectorIndex
  io.read.bits.position := positionReg

  mapper.io.in.valid := stateReg === readWait && io.readOut.valid
  mapper.io.in.bits := io.readOut.bits.value
  io.readOut.ready := stateReg === readWait && mapper.io.in.ready

  private val responsePositionValid =
    io.readOut.bits.position === positionReg
  when(io.readOut.fire && !responsePositionValid) {
    fail(StreamStatus.ProtocolViolation)
  }

  private val packingPhase = phaseReg < sideAuditPhase
  private val selectedFieldData = Mux(
    phaseReg === primaryPhase,
    mapper.io.out.bits.primaryBits,
    mapper.io.out.bits.secondaryBits)
  private val selectedFieldWidth = Mux(
    phaseReg === primaryPhase,
    mapper.io.out.bits.primaryWidth,
    mapper.io.out.bits.secondaryWidth)

  packer.io.in.valid :=
    stateReg === mapperWait && mapper.io.out.valid && packingPhase
  packer.io.in.bits.data := selectedFieldData
  packer.io.in.bits.bitCount := selectedFieldWidth
  packer.io.in.bits.frameStart := mapper.io.out.bits.frameStart
  packer.io.in.bits.frameEnd := mapper.io.out.bits.frameEnd

  private val sideMapperReady =
    stateReg === mapperWait && phaseReg >= sideAuditPhase
  mapper.io.out.ready := Mux(
    sideMapperReady,
    true.B,
    stateReg === mapperWait && packingPhase && packer.io.in.ready)

  private val sideRecordBytes = Mux(metadata.schemeRd, 4.U, 6.U)
  private val sideFinalByte =
    sideByteIndexReg + 1.U === sideRecordBytes
  private val sideByte = MuxLookup(
    sideByteIndexReg,
    0.U(8.W),
    Seq(
      0.U -> sidePositionReg(7, 0),
      1.U -> Cat(0.U(6.W), sidePositionReg(9, 8)),
      2.U -> sideBitsReg(7, 0),
      3.U -> sideBitsReg(15, 8),
      4.U -> sideBitsReg(23, 16),
      5.U -> sideBitsReg(31, 24)))

  private val decimalHeaderOnly =
    !metadata.schemeRd &&
      metadata.bitWidth === 0.U &&
      metadata.exceptionCount === 0.U
  private val finalPackingPhase =
    Mux(metadata.schemeRd,
      phaseReg === secondaryPhase,
      phaseReg === primaryPhase)
  private val packerEndsVector =
    finalPackingPhase &&
      metadata.exceptionCount === 0.U &&
      packer.io.out.bits.frameEnd

  io.out.valid := Mux(
    stateReg === headerEmit,
    header.io.out.valid,
    Mux(
      stateReg === sideBytes,
      true.B,
      packer.io.out.valid))
  io.out.bits.data := Mux(
    stateReg === headerEmit,
    header.io.out.bits.data,
    Mux(stateReg === sideBytes, sideByte, packer.io.out.bits.data))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    stateReg === headerEmit && header.io.out.bits.frameStart
  io.out.bits.frameEnd := Mux(
    stateReg === headerEmit,
    header.io.out.bits.frameEnd && decimalHeaderOnly,
    Mux(
      stateReg === sideBytes,
      sideRecordFinalReg && sideFinalByte,
      packerEndsVector))

  header.io.out.ready := stateReg === headerEmit && io.out.ready
  packer.io.out.ready :=
    stateReg =/= headerEmit &&
      stateReg =/= sideBytes &&
      io.out.ready

  when(io.command.fire) {
    commandReg := io.command.bits
    emittedByteCountReg := 0.U
    phaseReg := primaryPhase
    positionReg := 0.U
    sideSeenReg := 0.U
    when(commandValid) {
      stateReg := headerSend
    }.otherwise {
      resultReg.frameId := io.command.bits.frameId
      resultReg.vectorIndex := io.command.bits.vectorIndex
      resultReg.byteCount := 0.U
      resultReg.committed := false.B
      resultReg.status := StreamStatus.ProtocolViolation
      resultValidReg := true.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := outcome
    }
  }

  when(stateReg === headerSend && header.io.in.fire) {
    stateReg := headerEmit
  }

  when(io.out.fire) {
    val nextByteCount = emittedByteCountReg + 1.U
    emittedByteCountReg := nextByteCount

    when(stateReg === headerEmit && header.io.out.bits.frameEnd) {
      when(decimalHeaderOnly) {
        succeed(nextByteCount)
      }.elsewhen(!metadata.schemeRd && metadata.bitWidth === 0.U) {
        phaseReg := sideAuditPhase
        positionReg := 0.U
        sideSeenReg := 0.U
        stateReg := mapperConfig
      }.otherwise {
        phaseReg := primaryPhase
        positionReg := 0.U
        stateReg := mapperConfig
      }
    }

    when(stateReg === packerFinish && packer.io.out.bits.frameEnd) {
      when(metadata.schemeRd && phaseReg === primaryPhase) {
        phaseReg := secondaryPhase
        positionReg := 0.U
        stateReg := mapperConfig
      }.elsewhen(metadata.exceptionCount =/= 0.U) {
        phaseReg := sideAuditPhase
        positionReg := 0.U
        sideSeenReg := 0.U
        stateReg := mapperConfig
      }.otherwise {
        succeed(nextByteCount)
      }
    }

    when(stateReg === sideBytes && sideFinalByte) {
      when(sideRecordFinalReg) {
        when(sideSeenReg === metadata.exceptionCount) {
          succeed(nextByteCount)
        }.otherwise {
          fail(StreamStatus.LengthMismatch)
        }
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := readIssue
      }
    }
  }

  when(stateReg === mapperConfig && mapper.io.cfg.fire) {
    stateReg := readIssue
  }

  when(stateReg === readIssue && io.read.fire) {
    stateReg := readWait
  }

  when(stateReg === readWait && io.readOut.fire &&
      responsePositionValid) {
    stateReg := mapperWait
  }

  when(stateReg === mapperWait && mapper.io.out.fire) {
    when(!mapper.io.out.bits.isValid) {
      fail(StreamStatus.ProtocolViolation)
    }.elsewhen(phaseReg === sideAuditPhase) {
      val nextSideCount =
        sideSeenReg + mapper.io.out.bits.needsSide.asUInt
      sideSeenReg := nextSideCount
      when(mapper.io.out.bits.frameEnd) {
        when(nextSideCount === metadata.exceptionCount) {
          phaseReg := sideEmitPhase
          positionReg := 0.U
          sideSeenReg := 0.U
          stateReg := mapperConfig
        }.otherwise {
          fail(StreamStatus.LengthMismatch)
        }
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := readIssue
      }
    }.elsewhen(phaseReg === sideEmitPhase) {
      when(mapper.io.out.bits.needsSide) {
        val nextSideCount = sideSeenReg + 1.U
        sidePositionReg := mapper.io.out.bits.sidePosition
        sideBitsReg := mapper.io.out.bits.sideBits
        sideByteIndexReg := 0.U
        sideRecordFinalReg :=
          nextSideCount === metadata.exceptionCount
        sideSeenReg := nextSideCount
        stateReg := sideBytes
      }.elsewhen(mapper.io.out.bits.frameEnd) {
        fail(StreamStatus.LengthMismatch)
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := readIssue
      }
    }.otherwise {
      when(mapper.io.out.bits.frameEnd) {
        stateReg := packerFinish
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := readIssue
      }
    }
  }

  when(stateReg === sideBytes && io.out.fire && !sideFinalByte) {
    sideByteIndexReg := sideByteIndexReg + 1.U
  }

  when(header.io.error.valid && stateReg =/= outcome) {
    fail(header.io.error.bits)
  }

  when(io.result.fire) {
    resultValidReg := false.B
    stateReg := idle
    emittedByteCountReg := 0.U
  }
}

object EmitAlpFp32VectorPayloadSerializerAddressed extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorPayloadSerializerAddressed,
    Array(
      "--target-dir",
      "build/alp_fp32_vector_payload_serializer_addressed"))
}

