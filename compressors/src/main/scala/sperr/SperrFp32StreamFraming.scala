/*
 * ReMoZ | sperr | SperrFp32StreamFraming
 *
 * Exact bounded layout metadata for one selected SPERR FP32 16x16 stream.
 * - Definitions: SperrFp32StreamDescriptor, SperrFp32StreamAssembler,
 *   SperrFp32StreamParser.
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Exact bounded layout metadata for one selected SPERR FP32 16x16 stream. */
final class SperrFp32StreamDescriptor extends Bundle {
  val isConstant = Bool()
  val meanOrConstantBits = UInt(64.W)
  val qBits = UInt(64.W)
  val mainBytes = UInt(13.W)
  val outlierBytes = UInt(11.W)
}

/**
  * Exact official-file assembler for SPERR-FP32-2D-16x16-PWE.
  *
  * The service emits the pinned ten-byte C-API header, the seventeen-byte
  * conditioner record, then one complete SPECK2D stream and an optional
  * SPECK1D outlier stream. Child streams remain byte-serial and LSB-first;
  * their frame markers are consumed and replaced by the outer frame markers.
  */
class SperrFp32StreamAssembler extends Module {
  private object State extends ChiselEnum {
    val AwaitDescriptor, Header, Main, Outlier = Value
  }
  import State._

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new SperrFp32StreamDescriptor))
    val mainIn = Flipped(Decoupled(new ByteBeat(1)))
    val outlierIn = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitDescriptor)
  private val descriptorReg = Reg(new SperrFp32StreamDescriptor)
  private val headerIndexReg = RegInit(0.U(5.W))
  private val childIndexReg = RegInit(0.U(13.W))

  private def finite64(bits: UInt): Bool = bits(62, 52) =/= 2047.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && finite64(bits) && bits(62, 0).orR

  private val descriptorValid =
    finite64(io.descriptor.bits.meanOrConstantBits) &&
      Mux(io.descriptor.bits.isConstant,
        io.descriptor.bits.mainBytes === 0.U &&
          io.descriptor.bits.outlierBytes === 0.U &&
          io.descriptor.bits.qBits === 0.U,
        positiveFinite64(io.descriptor.bits.qBits) &&
          io.descriptor.bits.mainBytes >= 9.U &&
          io.descriptor.bits.mainBytes <= 4105.U &&
          (io.descriptor.bits.outlierBytes === 0.U ||
            (io.descriptor.bits.outlierBytes >= 9.U &&
              io.descriptor.bits.outlierBytes <= 1033.U)))

  private val conditionerIndex = headerIndexReg - 10.U
  private val valueByteIndex = conditionerIndex - 1.U
  private val secondByteIndex = conditionerIndex - 9.U
  private val valueShift = Cat(valueByteIndex(2, 0), 0.U(3.W))
  private val secondShift = Cat(secondByteIndex(2, 0), 0.U(3.W))
  private val nonconstantHeader = MuxLookup(headerIndexReg, 0.U, Seq(
    0.U -> 0.U, 1.U -> "h20".U,
    2.U -> 16.U, 6.U -> 16.U,
    10.U -> "h80".U))
  private val constantHeader = MuxLookup(headerIndexReg, 0.U, Seq(
    0.U -> 0.U, 1.U -> "h20".U,
    2.U -> 16.U, 6.U -> 16.U,
    10.U -> "h81".U, 12.U -> 1.U))
  private val conditionerValue = Mux(
    conditionerIndex >= 1.U && conditionerIndex <= 8.U,
    (descriptorReg.meanOrConstantBits >> valueShift)(7, 0),
    Mux(conditionerIndex >= 9.U && conditionerIndex <= 16.U,
      (descriptorReg.qBits >> secondShift)(7, 0), 0.U))
  private val constantValue = Mux(
    conditionerIndex >= 9.U && conditionerIndex <= 16.U,
    (descriptorReg.meanOrConstantBits >> secondShift)(7, 0),
    constantHeader)
  private val headerByte = Mux(
    descriptorReg.isConstant,
    Mux(headerIndexReg >= 10.U, constantValue, constantHeader),
    Mux(headerIndexReg >= 11.U, conditionerValue, nonconstantHeader))

  private val mainExpectedStart = childIndexReg === 0.U
  private val mainExpectedEnd =
    childIndexReg + 1.U === descriptorReg.mainBytes
  private val mainValid = io.mainIn.bits.nBytes === 1.U &&
    io.mainIn.bits.frameStart === mainExpectedStart &&
    io.mainIn.bits.frameEnd === mainExpectedEnd
  private val outlierExpectedStart = childIndexReg === 0.U
  private val outlierExpectedEnd =
    childIndexReg + 1.U === descriptorReg.outlierBytes
  private val outlierValid = io.outlierIn.bits.nBytes === 1.U &&
    io.outlierIn.bits.frameStart === outlierExpectedStart &&
    io.outlierIn.bits.frameEnd === outlierExpectedEnd

  io.descriptor.ready := stateReg === AwaitDescriptor
  io.mainIn.ready := stateReg === Main && io.out.ready
  io.outlierIn.ready := stateReg === Outlier && io.out.ready
  io.out.valid := stateReg === Header ||
    (stateReg === Main && io.mainIn.valid && mainValid) ||
    (stateReg === Outlier && io.outlierIn.valid && outlierValid)
  io.out.bits.data := Mux(stateReg === Header, headerByte,
    Mux(stateReg === Main, io.mainIn.bits.data, io.outlierIn.bits.data))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === Header && headerIndexReg === 0.U
  io.out.bits.frameEnd :=
    (stateReg === Header && headerIndexReg === 26.U && descriptorReg.isConstant) ||
      (stateReg === Main && mainExpectedEnd &&
        descriptorReg.outlierBytes === 0.U) ||
      (stateReg === Outlier && outlierExpectedEnd)
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  when(io.descriptor.fire) {
    when(!descriptorValid) {
      io.error.valid := true.B
      io.error.bits := StreamStatus.UnsupportedConfig
    }.otherwise {
      descriptorReg := io.descriptor.bits
      headerIndexReg := 0.U
      childIndexReg := 0.U
      stateReg := Header
    }
  }

  when(stateReg === Header && io.out.fire) {
    when(headerIndexReg === 26.U) {
      when(descriptorReg.isConstant) {
        stateReg := AwaitDescriptor
      }.otherwise {
        childIndexReg := 0.U
        stateReg := Main
      }
    }.otherwise {
      headerIndexReg := headerIndexReg + 1.U
    }
  }

  when(stateReg === Main && io.mainIn.fire) {
    when(!mainValid) {
      io.error.valid := true.B
      io.error.bits := StreamStatus.ProtocolViolation
      stateReg := AwaitDescriptor
    }.elsewhen(mainExpectedEnd) {
      childIndexReg := 0.U
      stateReg := Mux(descriptorReg.outlierBytes === 0.U,
        AwaitDescriptor, Outlier)
    }.otherwise {
      childIndexReg := childIndexReg + 1.U
    }
  }
  when(stateReg === Outlier && io.outlierIn.fire) {
    when(!outlierValid) {
      io.error.valid := true.B
      io.error.bits := StreamStatus.ProtocolViolation
      stateReg := AwaitDescriptor
    }.elsewhen(outlierExpectedEnd) {
      childIndexReg := 0.U
      stateReg := AwaitDescriptor
    }.otherwise {
      childIndexReg := childIndexReg + 1.U
    }
  }
}

/**
  * Strict reciprocal parser for the selected official SPERR file layout.
  *
  * One complete outer frame is buffered and validated before metadata or
  * child streams are published. Progressive/truncated input, alternate
  * dimensions, non-FP32 flags, high SPECK length bytes, and malformed optional
  * outlier suffixes are rejected explicitly rather than silently reinterpreted.
  */
class SperrFp32StreamParser extends Module {
  private val MaxPayloadBytes = 4105 + 1033
  private object State extends ChiselEnum {
    val Load, DeriveLayout, ValidateLayout, Descriptor, Main, Outlier = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new SperrFp32StreamDescriptor)
    val mainOut = Decoupled(new ByteBeat(1))
    val outlierOut = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val payload = Mem(MaxPayloadBytes, UInt(8.W))
  private val stateReg = RegInit(Load)
  private val inputIndexReg = RegInit(0.U(13.W))
  private val payloadCountReg = RegInit(0.U(13.W))
  private val replayIndexReg = RegInit(0.U(13.W))
  private val descriptorReg = Reg(new SperrFp32StreamDescriptor)
  private val metaReg = Reg(UInt(8.W))
  private val firstValueReg = RegInit(0.U(64.W))
  private val secondValueReg = RegInit(0.U(64.W))
  private val mainPlanesReg = RegInit(0.U(8.W))
  private val mainBitsReg = RegInit(0.U(16.W))
  private val mainHighZeroReg = RegInit(true.B)
  private val outlierPlanesReg = RegInit(0.U(8.W))
  private val outlierBitsReg = RegInit(0.U(13.W))
  private val outlierHighZeroReg = RegInit(true.B)
  private val totalBytesReg = RegInit(0.U(13.W))
  private val derivedMainBytesReg = RegInit(0.U(13.W))
  private val derivedSuffixBytesReg = RegInit(0.U(13.W))
  private val isConstantReg = RegInit(false.B)

  private def finite64(bits: UInt): Bool = bits(62, 52) =/= 2047.U
  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && finite64(bits) && bits(62, 0).orR
  private def fixedOuter(index: UInt): UInt = MuxLookup(index, 0.U, Seq(
    0.U -> 0.U, 1.U -> "h20".U,
    2.U -> 16.U, 6.U -> 16.U))

  private val payloadIndex = inputIndexReg - 27.U
  private val mainBytesNow = 9.U + ((mainBitsReg + 7.U) >> 3)
  private val inOutlier = payloadIndex >= mainBytesNow
  private val outlierIndex = payloadIndex - mainBytesNow
  private val storedPayload = payload(replayIndexReg)

  // The ninth header byte can also be the frame's final byte for an empty
  // SPECK payload. Include the byte being consumed in terminal validation;
  // register-only checks would otherwise omit that final high length byte.
  private val currentMainHighZero =
    inputIndexReg < 27.U || payloadIndex < 3.U || payloadIndex > 8.U ||
      io.in.bits.data === 0.U
  private val currentOutlierHighZero =
    inputIndexReg < 27.U || !inOutlier || outlierIndex < 3.U ||
      outlierIndex > 8.U || io.in.bits.data === 0.U

  io.in.ready := stateReg === Load
  io.descriptor.valid := stateReg === Descriptor
  io.descriptor.bits := descriptorReg
  io.mainOut.valid := stateReg === Main
  io.mainOut.bits.data := storedPayload
  io.mainOut.bits.nBytes := 1.U
  io.mainOut.bits.frameStart := replayIndexReg === 0.U
  io.mainOut.bits.frameEnd := replayIndexReg + 1.U === descriptorReg.mainBytes
  io.outlierOut.valid := stateReg === Outlier
  io.outlierOut.bits.data := storedPayload
  io.outlierOut.bits.nBytes := 1.U
  io.outlierOut.bits.frameStart :=
    replayIndexReg === descriptorReg.mainBytes
  io.outlierOut.bits.frameEnd :=
    replayIndexReg + 1.U === payloadCountReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  private def resetLoad(): Unit = {
    inputIndexReg := 0.U
    payloadCountReg := 0.U
    replayIndexReg := 0.U
    firstValueReg := 0.U
    secondValueReg := 0.U
    mainBitsReg := 0.U
    mainHighZeroReg := true.B
    outlierBitsReg := 0.U
    outlierHighZeroReg := true.B
    totalBytesReg := 0.U
    derivedMainBytesReg := 0.U
    derivedSuffixBytesReg := 0.U
    isConstantReg := false.B
    stateReg := Load
  }
  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    resetLoad()
  }

  when(io.in.fire) {
    val markerValid = io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart === (inputIndexReg === 0.U)
    val capacityValid = inputIndexReg < (27 + MaxPayloadBytes).U
    val outerValid = inputIndexReg >= 10.U ||
      io.in.bits.data === fixedOuter(inputIndexReg)
    when(!markerValid || !capacityValid || !outerValid) {
      abort(Mux(!capacityValid,
        StreamStatus.CapacityExceeded, StreamStatus.MalformedStream))
    }.otherwise {
      when(inputIndexReg === 10.U) { metaReg := io.in.bits.data }
      when(inputIndexReg >= 11.U && inputIndexReg <= 18.U) {
        val shift = Cat((inputIndexReg - 11.U)(2, 0), 0.U(3.W))
        firstValueReg := firstValueReg | (io.in.bits.data.asUInt << shift)
      }
      when(inputIndexReg >= 19.U && inputIndexReg <= 26.U) {
        val shift = Cat((inputIndexReg - 19.U)(2, 0), 0.U(3.W))
        secondValueReg := secondValueReg | (io.in.bits.data.asUInt << shift)
      }
      when(inputIndexReg >= 27.U) {
        payload(payloadIndex) := io.in.bits.data
        payloadCountReg := payloadIndex + 1.U
        when(payloadIndex === 0.U) { mainPlanesReg := io.in.bits.data }
        when(payloadIndex === 1.U) { mainBitsReg := io.in.bits.data }
        when(payloadIndex === 2.U) {
          mainBitsReg := mainBitsReg | (io.in.bits.data.asUInt << 8)
        }
        when(payloadIndex >= 3.U && payloadIndex <= 8.U) {
          mainHighZeroReg := mainHighZeroReg && io.in.bits.data === 0.U
        }
        when(inOutlier) {
          when(outlierIndex === 0.U) { outlierPlanesReg := io.in.bits.data }
          when(outlierIndex === 1.U) { outlierBitsReg := io.in.bits.data }
          when(outlierIndex === 2.U) {
            outlierBitsReg := outlierBitsReg | (io.in.bits.data.asUInt << 8)
          }
          when(outlierIndex >= 3.U && outlierIndex <= 8.U) {
            outlierHighZeroReg := outlierHighZeroReg && io.in.bits.data === 0.U
          }
        }
      }

      when(io.in.bits.frameEnd) {
        // Stage terminal arithmetic and validation away from byte ingestion.
        // All header fields, including the terminal byte, are now registered.
        totalBytesReg := inputIndexReg + 1.U
        stateReg := DeriveLayout

      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }

  when(stateReg === DeriveLayout) {
    val mainBytes = 9.U + ((mainBitsReg + 7.U) >> 3)
    isConstantReg := metaReg === "h81".U
    derivedMainBytesReg := mainBytes
    derivedSuffixBytesReg := totalBytesReg - 27.U - mainBytes
    stateReg := ValidateLayout
  }

  when(stateReg === ValidateLayout) {
    val constantLengthValid = totalBytesReg === 27.U
    val hasMain = totalBytesReg >= 36.U && payloadCountReg >= 9.U
    val suffixValid = derivedSuffixBytesReg === 0.U ||
      (derivedSuffixBytesReg >= 9.U &&
        derivedSuffixBytesReg === 9.U + ((outlierBitsReg + 7.U) >> 3))
    val mainPlaneValid = mainPlanesReg <= 16.U &&
      ((mainPlanesReg === 0.U) === (mainBitsReg === 0.U))
    val outlierPlaneValid = derivedSuffixBytesReg === 0.U ||
      (outlierPlanesReg <= 8.U &&
        ((outlierPlanesReg === 0.U) === (outlierBitsReg === 0.U)))
    val conditionerValid = Mux(isConstantReg,
      firstValueReg === 256.U && finite64(secondValueReg),
      metaReg === "h80".U && finite64(firstValueReg) &&
        positiveFinite64(secondValueReg))
    val layoutValid = Mux(isConstantReg, constantLengthValid,
      hasMain && mainHighZeroReg && derivedMainBytesReg <= 4105.U &&
        derivedSuffixBytesReg <= 1033.U && suffixValid && mainPlaneValid &&
        outlierHighZeroReg && outlierPlaneValid)
    when(!conditionerValid || !layoutValid) {
      abort(StreamStatus.MalformedStream)
    }.otherwise {
      descriptorReg.isConstant := isConstantReg
      descriptorReg.meanOrConstantBits := Mux(
        isConstantReg, secondValueReg, firstValueReg)
      descriptorReg.qBits := Mux(isConstantReg, 0.U, secondValueReg)
      descriptorReg.mainBytes := Mux(
        isConstantReg, 0.U, derivedMainBytesReg)
      descriptorReg.outlierBytes := Mux(
        isConstantReg, 0.U, derivedSuffixBytesReg(10, 0))
      replayIndexReg := 0.U
      stateReg := Descriptor
    }
  }

  when(stateReg === Descriptor && io.descriptor.fire) {
    when(descriptorReg.isConstant) {
      resetLoad()
    }.otherwise {
      replayIndexReg := 0.U
      stateReg := Main
    }
  }
  when(stateReg === Main && io.mainOut.fire) {
    when(replayIndexReg + 1.U === descriptorReg.mainBytes) {
      when(descriptorReg.outlierBytes === 0.U) {
        resetLoad()
      }.otherwise {
        replayIndexReg := descriptorReg.mainBytes
        stateReg := Outlier
      }
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
    }
  }
  when(stateReg === Outlier && io.outlierOut.fire) {
    when(replayIndexReg + 1.U === payloadCountReg) {
      resetLoad()
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
    }
  }
}

object EmitSperrFp32StreamAssembler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32StreamAssembler,
    Array("--target-dir", "build/sperr_fp32_stream_assembler"))
}

object EmitSperrFp32StreamParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32StreamParser,
    Array("--target-dir", "build/sperr_fp32_stream_parser"))
}
