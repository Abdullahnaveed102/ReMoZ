/*
 * ReMoZ | sperr | SperrFp32TileConditioner
 *
 * - Input: in (SampleBeat).
 * - Outputs: summary (SperrFp32ConditionerSummary), out (SampleBeat), error
 *   (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.adapters.{
  Binary32FiniteToBinary64, Binary32FiniteToBinary64Request}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.{
  Binary64AddSubRneIterative, Binary64DivRne}

/** One SPERR conditioner record published before a conditioned tile. */
final class SperrFp32ConditionerSummary extends Bundle {
  val isConstant = Bool()
  val meanOrConstantBits = UInt(64.W)
  val sampleCount = UInt(9.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reference-faithful conditioner for one selected SPERR 16x16 FP32 tile.
  *
  * Every finite FP32 source value is widened exactly to binary64 and retained
  * in a compact synchronous store.  The mean follows upstream v0.8.5's exact
  * 256-stride order: start at +0, add one widened value at a time, then divide
  * by 256.  A non-constant tile is replayed and each value is separately
  * rounded after subtracting that mean.  A constant tile publishes only its
  * summary, matching SPERR's conditioner-only stream behavior.
  *
  * Numeric equality treats +0 and -0 as equal, as C++ `double ==` does after
  * widening. NaN, infinity, malformed markers, and bad lane counts are outside
  * this profile; they are consumed with a one-cycle ProtocolViolation and the
  * partial tile is aborted. Exact one-sample markers and a 256-value extent are
  * contract requirements.
  */
class SperrFp32TileConditioner extends Module {
  private object State extends ChiselEnum {
    val AwaitInput, WaitWiden, SubmitSum, WaitSum, SubmitMeanDivide,
        WaitMeanDivide, PublishSummary, ReadStored, CaptureStored,
        SubmitSubtract, WaitSubtract, PublishSample = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val summary = Decoupled(new SperrFp32ConditionerSummary)
    val out = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val widen = Module(new Binary32FiniteToBinary64)
  private val addSubtract = Module(new Binary64AddSubRneIterative)
  private val divide = Module(new Binary64DivRne)
  private val memory = SyncReadMem(
    SperrFp32TwoDimensionalProfile.TileSamples, UInt(64.W))

  private val stateReg = RegInit(AwaitInput)
  private val inputIndexReg = RegInit(0.U(8.W))
  private val replayIndexReg = RegInit(0.U(8.W))
  private val pendingRawReg = Reg(UInt(32.W))
  private val firstRawReg = Reg(UInt(32.W))
  private val firstDoubleReg = Reg(UInt(64.W))
  private val widenedReg = Reg(UInt(64.W))
  private val sumReg = RegInit(0.U(64.W))
  private val meanReg = Reg(UInt(64.W))
  private val replayValueReg = Reg(UInt(64.W))
  private val outputValueReg = Reg(UInt(64.W))
  private val allSameReg = RegInit(true.B)
  private val arithmeticFlagsReg = RegInit(0.U(5.W))

  private val readEnable = stateReg === ReadStored
  private val memoryRead = memory.read(replayIndexReg, readEnable)

  private def numericEqualFp32(left: UInt, right: UInt): Bool = {
    val bothZero = !left(30, 0).orR && !right(30, 0).orR
    bothZero || left === right
  }

  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg ===
    (SperrFp32TwoDimensionalProfile.TileSamples - 1).U
  private val inputShapeValid =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === expectedFrameStart &&
      io.in.bits.frameEnd === expectedFrameEnd &&
      io.in.bits.samples(0)(30, 23) =/= 255.U

  widen.io.in.valid :=
    stateReg === AwaitInput && io.in.valid && inputShapeValid
  widen.io.in.bits.storedBits := io.in.bits.samples(0)
  widen.io.out.ready := stateReg === WaitWiden
  io.in.ready := stateReg === AwaitInput &&
    Mux(inputShapeValid, widen.io.in.ready, true.B)

  addSubtract.io.in.valid := false.B
  addSubtract.io.in.bits.lhsBits := 0.U
  addSubtract.io.in.bits.rhsBits := 0.U
  addSubtract.io.in.bits.subtract := false.B
  addSubtract.io.out.ready := false.B
  divide.io.in.valid := false.B
  divide.io.in.bits.numeratorBits := sumReg
  divide.io.in.bits.denominatorBits := "h4070000000000000".U
  divide.io.out.ready := false.B

  io.summary.valid := stateReg === PublishSummary
  io.summary.bits.isConstant := allSameReg
  io.summary.bits.meanOrConstantBits :=
    Mux(allSameReg, firstDoubleReg, meanReg)
  io.summary.bits.sampleCount :=
    SperrFp32TwoDimensionalProfile.TileSamples.U
  io.summary.bits.exceptionFlags := arithmeticFlagsReg

  io.out.valid := stateReg === PublishSample
  io.out.bits.samples(0) := outputValueReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := replayIndexReg === 0.U
  io.out.bits.frameEnd := replayIndexReg ===
    (SperrFp32TwoDimensionalProfile.TileSamples - 1).U

  io.error.valid := stateReg === AwaitInput && io.in.valid &&
    io.in.ready && !inputShapeValid
  io.error.bits := StreamStatus.ProtocolViolation

  when(io.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
      replayIndexReg := 0.U
      sumReg := 0.U
      allSameReg := true.B
      arithmeticFlagsReg := 0.U
      stateReg := AwaitInput
    }.otherwise {
      pendingRawReg := io.in.bits.samples(0)
      stateReg := WaitWiden
    }
  }

  when(stateReg === WaitWiden && widen.io.out.valid) {
    assert(widen.io.out.bits.isValid,
      "SPERR finite FP32 widening unexpectedly failed")
    memory.write(inputIndexReg, widen.io.out.bits.storedBits)
    widenedReg := widen.io.out.bits.storedBits
    arithmeticFlagsReg :=
      arithmeticFlagsReg | widen.io.out.bits.exceptionFlags
    when(inputIndexReg === 0.U) {
      firstRawReg := pendingRawReg
      firstDoubleReg := widen.io.out.bits.storedBits
      allSameReg := true.B
    }.otherwise {
      allSameReg := allSameReg && numericEqualFp32(
        pendingRawReg, firstRawReg)
    }
    stateReg := SubmitSum
  }

  when(stateReg === SubmitSum) {
    addSubtract.io.in.valid := true.B
    addSubtract.io.in.bits.lhsBits := sumReg
    addSubtract.io.in.bits.rhsBits := widenedReg
    when(addSubtract.io.in.ready) {
      stateReg := WaitSum
    }
  }

  when(stateReg === WaitSum) {
    addSubtract.io.out.ready := true.B
    when(addSubtract.io.out.valid) {
      sumReg := addSubtract.io.out.bits.storedBits
      arithmeticFlagsReg :=
        arithmeticFlagsReg | addSubtract.io.out.bits.exceptionFlags
      when(inputIndexReg ===
          (SperrFp32TwoDimensionalProfile.TileSamples - 1).U) {
        stateReg := SubmitMeanDivide
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
        stateReg := AwaitInput
      }
    }
  }

  when(stateReg === SubmitMeanDivide) {
    divide.io.in.valid := true.B
    divide.io.in.bits.numeratorBits := sumReg
    when(divide.io.in.ready) {
      stateReg := WaitMeanDivide
    }
  }

  when(stateReg === WaitMeanDivide) {
    divide.io.out.ready := true.B
    when(divide.io.out.valid) {
      meanReg := divide.io.out.bits.storedBits
      arithmeticFlagsReg :=
        arithmeticFlagsReg | divide.io.out.bits.exceptionFlags
      stateReg := PublishSummary
    }
  }

  when(stateReg === PublishSummary && io.summary.ready) {
    when(allSameReg) {
      inputIndexReg := 0.U
      sumReg := 0.U
      arithmeticFlagsReg := 0.U
      stateReg := AwaitInput
    }.otherwise {
      replayIndexReg := 0.U
      stateReg := ReadStored
    }
  }

  when(stateReg === ReadStored) {
    stateReg := CaptureStored
  }
  when(stateReg === CaptureStored) {
    replayValueReg := memoryRead
    stateReg := SubmitSubtract
  }
  when(stateReg === SubmitSubtract) {
    addSubtract.io.in.valid := true.B
    addSubtract.io.in.bits.lhsBits := replayValueReg
    addSubtract.io.in.bits.rhsBits := meanReg
    addSubtract.io.in.bits.subtract := true.B
    when(addSubtract.io.in.ready) {
      stateReg := WaitSubtract
    }
  }
  when(stateReg === WaitSubtract) {
    addSubtract.io.out.ready := true.B
    when(addSubtract.io.out.valid) {
      outputValueReg := addSubtract.io.out.bits.storedBits
      stateReg := PublishSample
    }
  }
  when(stateReg === PublishSample && io.out.ready) {
    when(replayIndexReg ===
        (SperrFp32TwoDimensionalProfile.TileSamples - 1).U) {
      inputIndexReg := 0.U
      sumReg := 0.U
      arithmeticFlagsReg := 0.U
      stateReg := AwaitInput
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := ReadStored
    }
  }
}

object EmitSperrFp32TileConditioner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrFp32TileConditioner,
    Array("--target-dir", "build/sperr_fp32_tile_conditioner")
  )
}
