/*
 * ReMoZ | sperr | SperrPweCoefficientAnalyzer16x16
 *
 * - Inputs: pwe (UInt), in (SampleBeat).
 * - Outputs: metadata (SperrPweTileMetadata), replay (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.Binary64ToSignedInt64RneSelected
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.{Binary64DivRne, Binary64MulRne}

/** Metadata fixed before SPERR coefficient quantization and SPECK coding. */
final class SperrPweTileMetadata extends Bundle {
  val qBits = UInt(64.W)
  val integerWidthBytes = UInt(4.W)
  val sampleCount = UInt(9.W)
}

/**
  * Exact SPERR-PWE analysis and replay boundary for one 16x16 coefficient tile.
  *
  * The module retains all 256 finite transformed coefficients in synchronous
  * storage while finding the first maximum absolute binary64 value. It then
  * follows upstream v0.8.5's configuration sequence exactly: q=RNE(PWE*1.5),
  * maxll=llrint(RNE(maxAbs/q)), and uint width is the smallest of 1/2/4/8
  * bytes that can hold maxll. Metadata is committed before the unchanged tile
  * is replayed to the scalar mid-tread quantizer.
  *
  * Keeping this scheduler separate preserves the reusable arithmetic and
  * storage boundaries and, importantly, does not infer integer width from the
  * reciprocal-multiply coefficient path (which is not the upstream rule).
  */
class SperrPweCoefficientAnalyzer16x16(
    val usePipelinedRneConversion: Boolean = false) extends Module {
  private object State extends ChiselEnum {
    val Unconfigured, Load, LaunchQ, WaitQ, LaunchWidthDivide,
        WaitWidthDivide, LaunchWidthConvert, WaitWidthConvert,
        Metadata, IssueReplay, WaitReplay, Replay = Value
  }
  import State._

  val io = IO(new Bundle {
    val pwe = Flipped(Decoupled(UInt(64.W)))
    val in = Flipped(Decoupled(new SampleBeat(1, 64)))
    val metadata = Decoupled(new SperrPweTileMetadata)
    val replay = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val qMultiply = Module(new Binary64MulRne)
  private val widthDivide = Module(new Binary64DivRne)
  private val widthConvert = Module(new Binary64ToSignedInt64RneSelected(
    usePipelinedRneConversion))
  private val samples = SyncReadMem(256, UInt(64.W))
  private val stateReg = RegInit(Unconfigured)
  private val pweReg = Reg(UInt(64.W))
  private val qReg = Reg(UInt(64.W))
  private val maximumMagnitudeReg = Reg(UInt(64.W))
  private val widthQuotientReg = Reg(UInt(64.W))
  private val loadIndexReg = RegInit(0.U(8.W))
  private val replayIndexReg = RegInit(0.U(8.W))
  private val replayValueReg = Reg(UInt(64.W))
  private val widthBytesReg = Reg(UInt(4.W))

  private def finite(bits: UInt): Bool = bits(62, 52) =/= "h7ff".U
  private def positiveFiniteNonzero(bits: UInt): Bool =
    !bits(63) && finite(bits) && bits(62, 0).orR

  io.pwe.ready := stateReg === Unconfigured
  io.in.ready := stateReg === Load
  io.metadata.valid := stateReg === Metadata
  io.metadata.bits.qBits := qReg
  io.metadata.bits.integerWidthBytes := widthBytesReg
  io.metadata.bits.sampleCount := 256.U
  io.replay.valid := stateReg === Replay
  io.replay.bits.samples(0) := replayValueReg
  io.replay.bits.nSamples := 1.U
  io.replay.bits.frameStart := replayIndexReg === 0.U
  io.replay.bits.frameEnd := replayIndexReg === 255.U
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  qMultiply.io.in.valid := stateReg === LaunchQ
  qMultiply.io.in.bits.lhsBits := pweReg
  qMultiply.io.in.bits.rhsBits := "h3ff8000000000000".U
  qMultiply.io.out.ready := stateReg === WaitQ
  widthDivide.io.in.valid := stateReg === LaunchWidthDivide
  widthDivide.io.in.bits.numeratorBits := maximumMagnitudeReg
  widthDivide.io.in.bits.denominatorBits := qReg
  widthDivide.io.out.ready := stateReg === WaitWidthDivide
  widthConvert.io.in.valid := stateReg === LaunchWidthConvert
  widthConvert.io.in.bits.storedBits := widthQuotientReg
  widthConvert.io.out.ready := stateReg === WaitWidthConvert

  private val replayRead = samples.read(
    replayIndexReg, stateReg === IssueReplay)

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    loadIndexReg := 0.U
    replayIndexReg := 0.U
    stateReg := Unconfigured
  }

  when(io.pwe.fire) {
    when(positiveFiniteNonzero(io.pwe.bits)) {
      pweReg := io.pwe.bits
      loadIndexReg := 0.U
      maximumMagnitudeReg := 0.U
      stateReg := Load
    }.otherwise {
      abort(StreamStatus.UnsupportedConfig)
    }
  }

  when(io.in.fire) {
    val markersValid = io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === (loadIndexReg === 0.U) &&
      io.in.bits.frameEnd === (loadIndexReg === 255.U)
    when(!markersValid || !finite(io.in.bits.samples(0))) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      val magnitude = Cat(0.U(1.W), io.in.bits.samples(0)(62, 0))
      samples.write(loadIndexReg, io.in.bits.samples(0))
      when(magnitude > maximumMagnitudeReg) {
        maximumMagnitudeReg := magnitude
      }
      when(loadIndexReg === 255.U) {
        loadIndexReg := 0.U
        stateReg := LaunchQ
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  when(stateReg === LaunchQ && qMultiply.io.in.fire) {
    stateReg := WaitQ
  }
  when(stateReg === WaitQ && qMultiply.io.out.fire) {
    when(!positiveFiniteNonzero(qMultiply.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      qReg := qMultiply.io.out.bits.storedBits
      stateReg := LaunchWidthDivide
    }
  }
  when(stateReg === LaunchWidthDivide && widthDivide.io.in.fire) {
    stateReg := WaitWidthDivide
  }
  when(stateReg === WaitWidthDivide && widthDivide.io.out.fire) {
    when(!finite(widthDivide.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      widthQuotientReg := widthDivide.io.out.bits.storedBits
      stateReg := LaunchWidthConvert
    }
  }
  when(stateReg === LaunchWidthConvert && widthConvert.io.in.fire) {
    stateReg := WaitWidthConvert
  }
  when(stateReg === WaitWidthConvert && widthConvert.io.out.fire) {
    val value = widthConvert.io.out.bits.valueBits
    when(!widthConvert.io.out.bits.isValid || value(63)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      widthBytesReg := MuxCase(8.U, Seq(
        (value <= 255.U) -> 1.U,
        (value <= 65535.U) -> 2.U,
        (value <= "hffffffff".U) -> 4.U))
      stateReg := Metadata
    }
  }

  when(io.metadata.fire) {
    replayIndexReg := 0.U
    stateReg := IssueReplay
  }
  when(stateReg === IssueReplay) {
    stateReg := WaitReplay
  }
  when(stateReg === WaitReplay) {
    replayValueReg := replayRead
    stateReg := Replay
  }
  when(io.replay.fire) {
    when(replayIndexReg === 255.U) {
      replayIndexReg := 0.U
      stateReg := Unconfigured
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := IssueReplay
    }
  }
}

object EmitSperrPweCoefficientAnalyzer16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrPweCoefficientAnalyzer16x16,
    Array("--target-dir", "build/sperr_pwe_coefficient_analyzer16x16")
  )
}
