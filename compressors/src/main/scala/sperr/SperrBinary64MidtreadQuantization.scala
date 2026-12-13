/*
 * ReMoZ | sperr | SperrBinary64MidtreadQuantization
 *
 * One frame-scoped SPERR mid-tread quantization step.
 * - Definitions: SperrBinary64MidtreadConfig, SperrQuantizedCoefficient,
 *   SperrBinary64MidtreadQuantizer.
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.{
  Binary64ToSignedInt64RneSelected,
  UnsignedInt64ToBinary64Rne
}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.{Binary64DivRne, Binary64MulRne}

/** One frame-scoped SPERR mid-tread quantization step. */
final class SperrBinary64MidtreadConfig extends Bundle {
  val qBits = UInt(64.W)
}

/** One sign/magnitude coefficient produced by SPERR's floating quantizer. */
final class SperrQuantizedCoefficient extends Bundle {
  val magnitude = UInt(64.W)
  val nonnegative = Bool()
  val exceptionFlags = UInt(5.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Reference-faithful SPERR binary64 mid-tread coefficient quantizer.
  *
  * A positive finite frame-scoped q is converted once to `RNE(1/q)`. Each
  * finite input coefficient then follows upstream v0.8.5 exactly:
  * `scaled = RNE(coefficient * reciprocalQ)`, `signed = llrint(scaled)`, and
  * the result is split into a nonnegative bit and unsigned magnitude. Ties are
  * rounded to even. The service is intentionally scalar and elastic so a
  * downstream reusable frame store can derive SPERR's uint8/16/32/64 choice
  * without embedding storage policy in numeric arithmetic.
  *
  * Malformed markers, non-finite coefficients, invalid q, and signed-int64
  * overflow are consumed with a typed error and abort the configured frame.
  */
class SperrBinary64MidtreadQuantizer(
    val usePipelinedRneConversion: Boolean = false) extends Module {
  private object State extends ChiselEnum {
    val Unconfigured, LaunchReciprocal, WaitReciprocal, Ready,
        LaunchMultiply, WaitMultiply, LaunchConvert, WaitConvert,
        Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrBinary64MidtreadConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, 64)))
    val out = Decoupled(new SperrQuantizedCoefficient)
    val error = Valid(StreamStatus())
  })

  private val divide = Module(new Binary64DivRne)
  private val multiply = Module(new Binary64MulRne)
  private val convert = Module(new Binary64ToSignedInt64RneSelected(
    usePipelinedRneConversion))
  private val stateReg = RegInit(Unconfigured)
  private val qReg = Reg(UInt(64.W))
  private val reciprocalReg = Reg(UInt(64.W))
  private val requestReg = Reg(new SampleBeat(1, 64))
  private val scaledReg = Reg(UInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val frameOpenReg = RegInit(false.B)
  private val resultReg = Reg(new SperrQuantizedCoefficient)

  private def finite(bits: UInt): Bool = bits(62, 52) =/= "h7ff".U
  private def positiveFiniteNonzero(bits: UInt): Bool =
    !bits(63) && finite(bits) && bits(62, 0).orR

  io.cfg.ready := stateReg === Unconfigured
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === Result
  io.out.bits := resultReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  divide.io.in.valid := stateReg === LaunchReciprocal
  divide.io.in.bits.numeratorBits := "h3ff0000000000000".U
  divide.io.in.bits.denominatorBits := qReg
  divide.io.out.ready := stateReg === WaitReciprocal

  multiply.io.in.valid := stateReg === LaunchMultiply
  multiply.io.in.bits.lhsBits := requestReg.samples(0)
  multiply.io.in.bits.rhsBits := reciprocalReg
  multiply.io.out.ready := stateReg === WaitMultiply

  convert.io.in.valid := stateReg === LaunchConvert
  convert.io.in.bits.storedBits := scaledReg
  convert.io.out.ready := stateReg === WaitConvert

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    frameOpenReg := false.B
    flagsReg := 0.U
    stateReg := Unconfigured
  }

  when(io.cfg.fire) {
    when(positiveFiniteNonzero(io.cfg.bits.qBits)) {
      qReg := io.cfg.bits.qBits
      flagsReg := 0.U
      frameOpenReg := false.B
      stateReg := LaunchReciprocal
    }.otherwise {
      abort(StreamStatus.UnsupportedConfig)
    }
  }

  when(stateReg === LaunchReciprocal && divide.io.in.fire) {
    stateReg := WaitReciprocal
  }
  when(stateReg === WaitReciprocal && divide.io.out.fire) {
    when(!finite(divide.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      reciprocalReg := divide.io.out.bits.storedBits
      flagsReg := divide.io.out.bits.exceptionFlags
      stateReg := Ready
    }
  }

  when(io.in.fire) {
    val markersValid = io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === !frameOpenReg
    when(!markersValid || !finite(io.in.bits.samples(0))) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      requestReg := io.in.bits
      stateReg := LaunchMultiply
    }
  }

  when(stateReg === LaunchMultiply && multiply.io.in.fire) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiply.io.out.fire) {
    when(!finite(multiply.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      scaledReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := LaunchConvert
    }
  }

  when(stateReg === LaunchConvert && convert.io.in.fire) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convert.io.out.fire) {
    when(!convert.io.out.bits.isValid) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      val signedBits = convert.io.out.bits.valueBits
      val negative = signedBits(63)
      resultReg.magnitude := Mux(
        negative, (~signedBits).asUInt +% 1.U(64.W), signedBits)
      resultReg.nonnegative := !negative
      resultReg.exceptionFlags := flagsReg |
        Mux(convert.io.out.bits.inexact, 1.U(5.W), 0.U(5.W))
      resultReg.frameStart := requestReg.frameStart
      resultReg.frameEnd := requestReg.frameEnd
      stateReg := Result
    }
  }

  when(io.out.fire) {
    flagsReg := 0.U
    when(resultReg.frameEnd) {
      frameOpenReg := false.B
      stateReg := Unconfigured
    }.otherwise {
      frameOpenReg := true.B
      stateReg := Ready
    }
  }
}

/**
  * Reciprocal SPERR inverse mid-tread coefficient service.
  *
  * Each unsigned magnitude is converted to binary64 using nearest-even and
  * multiplied by q in the same operand order as upstream v0.8.5. The stored
  * sign is then applied exactly. Zero must use the canonical nonnegative sign,
  * matching the compressor's `ll >= 0` rule.
  */
class SperrBinary64MidtreadDequantizer extends Module {
  private object State extends ChiselEnum {
    val Unconfigured, Ready, LaunchConvert, WaitConvert,
        LaunchMultiply, WaitMultiply, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SperrBinary64MidtreadConfig))
    val in = Flipped(Decoupled(new SperrQuantizedCoefficient))
    val out = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val convert = Module(new UnsignedInt64ToBinary64Rne)
  private val multiply = Module(new Binary64MulRne)
  private val stateReg = RegInit(Unconfigured)
  private val qReg = Reg(UInt(64.W))
  private val requestReg = Reg(new SperrQuantizedCoefficient)
  private val convertedReg = Reg(UInt(64.W))
  private val frameOpenReg = RegInit(false.B)
  private val resultReg = Reg(new SampleBeat(1, 64))

  private def finite(bits: UInt): Bool = bits(62, 52) =/= "h7ff".U
  private def positiveFiniteNonzero(bits: UInt): Bool =
    !bits(63) && finite(bits) && bits(62, 0).orR

  io.cfg.ready := stateReg === Unconfigured
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === Result
  io.out.bits := resultReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  convert.io.in.valid := stateReg === LaunchConvert
  convert.io.in.bits.value := requestReg.magnitude
  convert.io.out.ready := stateReg === WaitConvert
  multiply.io.in.valid := stateReg === LaunchMultiply
  multiply.io.in.bits.lhsBits := qReg
  multiply.io.in.bits.rhsBits := convertedReg
  multiply.io.out.ready := stateReg === WaitMultiply

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    frameOpenReg := false.B
    stateReg := Unconfigured
  }

  when(io.cfg.fire) {
    when(positiveFiniteNonzero(io.cfg.bits.qBits)) {
      qReg := io.cfg.bits.qBits
      frameOpenReg := false.B
      stateReg := Ready
    }.otherwise {
      abort(StreamStatus.UnsupportedConfig)
    }
  }

  when(io.in.fire) {
    val markersValid = io.in.bits.frameStart === !frameOpenReg
    val canonicalZero = io.in.bits.magnitude.orR || io.in.bits.nonnegative
    when(!markersValid || !canonicalZero) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      requestReg := io.in.bits
      stateReg := LaunchConvert
    }
  }

  when(stateReg === LaunchConvert && convert.io.in.fire) {
    stateReg := WaitConvert
  }
  when(stateReg === WaitConvert && convert.io.out.fire) {
    convertedReg := convert.io.out.bits.storedBits
    stateReg := LaunchMultiply
  }
  when(stateReg === LaunchMultiply && multiply.io.in.fire) {
    stateReg := WaitMultiply
  }
  when(stateReg === WaitMultiply && multiply.io.out.fire) {
    when(!finite(multiply.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      resultReg.samples(0) := Mux(
        requestReg.nonnegative,
        multiply.io.out.bits.storedBits,
        multiply.io.out.bits.storedBits ^ (BigInt(1) << 63).U(64.W))
      resultReg.nSamples := 1.U
      resultReg.frameStart := requestReg.frameStart
      resultReg.frameEnd := requestReg.frameEnd
      stateReg := Result
    }
  }

  when(io.out.fire) {
    when(resultReg.frameEnd) {
      frameOpenReg := false.B
      stateReg := Unconfigured
    }.otherwise {
      frameOpenReg := true.B
      stateReg := Ready
    }
  }
}

object EmitSperrBinary64MidtreadQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64MidtreadQuantizer,
    Array("--target-dir", "build/sperr_binary64_midtread_quantizer")
  )
}

object EmitSperrBinary64MidtreadDequantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64MidtreadDequantizer,
    Array("--target-dir", "build/sperr_binary64_midtread_dequantizer")
  )
}
