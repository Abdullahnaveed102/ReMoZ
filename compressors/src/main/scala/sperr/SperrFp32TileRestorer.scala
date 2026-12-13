/*
 * ReMoZ | sperr | SperrFp32TileRestorer
 *
 * - Inputs: summary (SperrFp32ConditionerSummary), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.Binary64FiniteToBinary32Rne
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.Binary64AddSubRneIterative

/**
  * Exact inverse conditioner for the selected 16x16 SPERR FP32 profile.
  *
  * A constant conditioner record is narrowed once and expanded to 256 FP32
  * values. For a non-constant tile, the stored binary64 mean is added to each
  * corrected conditioned value with one upstream-ordered binary64 rounding,
  * then the result is narrowed to FP32 with nearest-even rounding. The module
  * preserves exact frame markers and holds output stable under backpressure.
  */
class SperrFp32TileRestorer extends Module {
  private object State extends ChiselEnum {
    val AwaitSummary, LaunchConstantNarrow, WaitConstantNarrow,
        ConstantOutput, Ready, LaunchAdd, WaitAdd, LaunchNarrow,
        WaitNarrow, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val summary = Flipped(Decoupled(new SperrFp32ConditionerSummary))
    val in = Flipped(Decoupled(new SampleBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val add = Module(new Binary64AddSubRneIterative)
  private val narrow = Module(new Binary64FiniteToBinary32Rne)
  private val stateReg = RegInit(AwaitSummary)
  private val meanReg = Reg(UInt(64.W))
  private val requestReg = Reg(new SampleBeat(1, 64))
  private val restoredReg = Reg(UInt(64.W))
  private val resultReg = Reg(UInt(32.W))
  private val indexReg = RegInit(0.U(8.W))

  private def finite64(bits: UInt): Bool = bits(62, 52) =/= 2047.U

  io.summary.ready := stateReg === AwaitSummary
  io.in.ready := stateReg === Ready
  io.out.valid := stateReg === ConstantOutput || stateReg === Result
  io.out.bits.samples(0) := resultReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd := indexReg === 255.U
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  add.io.in.valid := stateReg === LaunchAdd
  add.io.in.bits.lhsBits := requestReg.samples(0)
  add.io.in.bits.rhsBits := meanReg
  add.io.in.bits.subtract := false.B
  add.io.out.ready := stateReg === WaitAdd

  narrow.io.in.valid :=
    stateReg === LaunchConstantNarrow || stateReg === LaunchNarrow
  narrow.io.in.bits.storedBits := Mux(
    stateReg === LaunchConstantNarrow, meanReg, restoredReg)
  narrow.io.out.ready :=
    stateReg === WaitConstantNarrow || stateReg === WaitNarrow

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    indexReg := 0.U
    stateReg := AwaitSummary
  }

  when(io.summary.fire) {
    val valid = io.summary.bits.sampleCount === 256.U &&
      finite64(io.summary.bits.meanOrConstantBits)
    when(!valid) {
      abort(StreamStatus.UnsupportedConfig)
    }.otherwise {
      meanReg := io.summary.bits.meanOrConstantBits
      indexReg := 0.U
      stateReg := Mux(io.summary.bits.isConstant,
        LaunchConstantNarrow, Ready)
    }
  }

  when(stateReg === LaunchConstantNarrow && narrow.io.in.fire) {
    stateReg := WaitConstantNarrow
  }
  when(stateReg === WaitConstantNarrow && narrow.io.out.fire) {
    when(!narrow.io.out.bits.isValid) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      resultReg := narrow.io.out.bits.storedBits
      stateReg := ConstantOutput
    }
  }
  when(stateReg === ConstantOutput && io.out.fire) {
    when(indexReg === 255.U) {
      indexReg := 0.U
      stateReg := AwaitSummary
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }

  when(io.in.fire) {
    val markerValid = io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === (indexReg === 0.U) &&
      io.in.bits.frameEnd === (indexReg === 255.U)
    when(!markerValid || !finite64(io.in.bits.samples(0))) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      requestReg := io.in.bits
      stateReg := LaunchAdd
    }
  }
  when(stateReg === LaunchAdd && add.io.in.fire) {
    stateReg := WaitAdd
  }
  when(stateReg === WaitAdd && add.io.out.fire) {
    when(!finite64(add.io.out.bits.storedBits)) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      restoredReg := add.io.out.bits.storedBits
      stateReg := LaunchNarrow
    }
  }
  when(stateReg === LaunchNarrow && narrow.io.in.fire) {
    stateReg := WaitNarrow
  }
  when(stateReg === WaitNarrow && narrow.io.out.fire) {
    when(!narrow.io.out.bits.isValid) {
      abort(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      resultReg := narrow.io.out.bits.storedBits
      stateReg := Result
    }
  }
  when(stateReg === Result && io.out.fire) {
    when(indexReg === 255.U) {
      indexReg := 0.U
      stateReg := AwaitSummary
    }.otherwise {
      indexReg := indexReg + 1.U
      stateReg := Ready
    }
  }
}

object EmitSperrFp32TileRestorer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32TileRestorer,
    Array("--target-dir", "build/sperr_fp32_tile_restorer"))
}
