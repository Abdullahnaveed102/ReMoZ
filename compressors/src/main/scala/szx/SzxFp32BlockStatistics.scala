/*
 * ReMoZ | szx | SzxFp32BlockStatistics
 *
 * - Input: in (MinMaxBlock).
 * - Output: out (SzxFp32BlockStatistics).
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.protocol.{
  MinMaxBlock,
  StreamStatus,
  SzxFp32BlockStatistics
}
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32MulRneIterative
}

/**
  * Genuine SZx binary32 range, radius, and median derivation.
  *
  * For a finite min/max block this module evaluates the upstream sequence
  * exactly as three separate IEEE-binary32 round-to-nearest-even operations:
  * range = max - min, radius = range * 0.5, then median = min + radius.
  * The two generic iterative arithmetic services keep long normalization logic
  * off the timing path while this family stage sequences the operations.
  *
  * The complete source block and BlockTag are preserved. Infinities/NaNs,
  * reversed bounds, or a non-finite intermediate produce a canonical invalid
  * result instead of entering SZx precision derivation. A successful result is
  * held stable under arbitrary downstream backpressure.
  */
class SzxFp32BlockStatisticsStage(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1,
    "SZx FP32 statistics block capacity must be positive")

  private object State extends ChiselEnum {
    val Idle, LaunchRange, WaitRange, LaunchRadius, WaitRadius,
        LaunchMedian, WaitMedian, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new MinMaxBlock(maxBlockSize, 32)))
    val out = Decoupled(new SzxFp32BlockStatistics(maxBlockSize))
  })

  private val addSub = Module(new Binary32AddSubRneIterative)
  private val multiply = Module(new Binary32MulRneIterative)
  private val stateReg = RegInit(Idle)
  private val inputReg = Reg(new MinMaxBlock(maxBlockSize, 32))
  private val rangeReg = Reg(UInt(32.W))
  private val radiusReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new SzxFp32BlockStatistics(maxBlockSize))

  private def exponent(word: UInt): UInt = word(30, 23)
  private def finite(word: UInt): Bool = exponent(word) =/= 255.U
  private def zero(word: UInt): Bool = !word(30, 0).orR
  private def less(left: UInt, right: UInt): Bool =
    !(zero(left) && zero(right)) &&
      FloatingSortableKey.encodeUInt(left, 32) <
        FloatingSortableKey.encodeUInt(right, 32)

  private def clearResult(status: StreamStatus.Type): Unit = {
    resultReg := 0.U.asTypeOf(new SzxFp32BlockStatistics(maxBlockSize))
    resultReg.isValid := false.B
    resultReg.status := status
    stateReg := Result
  }

  private def publish(median: UInt, flags: UInt): Unit = {
    resultReg.tag := inputReg.tag
    resultReg.samples := inputReg.samples
    resultReg.minBits := inputReg.min
    resultReg.maxBits := inputReg.max
    resultReg.radiusBits := radiusReg
    resultReg.medianBits := median
    resultReg.arithmeticExceptionFlags := flags
    resultReg.isValid := true.B
    resultReg.status := StreamStatus.Success
    stateReg := Result
  }

  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
  addSub.io.out.ready := false.B

  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  when(io.in.fire) {
    val malformed =
      io.in.bits.tag.itemCount < 1.U ||
        io.in.bits.tag.itemCount > maxBlockSize.U ||
        !finite(io.in.bits.min) ||
        !finite(io.in.bits.max) ||
        less(io.in.bits.max, io.in.bits.min)
    when(malformed) {
      clearResult(StreamStatus.ProtocolViolation)
    }.otherwise {
      inputReg := io.in.bits
      flagsReg := 0.U
      stateReg := LaunchRange
    }
  }

  when(stateReg === LaunchRange) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := inputReg.max
    addSub.io.in.bits.rhsBits := inputReg.min
    addSub.io.in.bits.subtract := true.B
    when(addSub.io.in.fire) {
      stateReg := WaitRange
    }
  }
  when(stateReg === WaitRange) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      val range = addSub.io.out.bits.storedBits
      when(!finite(range)) {
        clearResult(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        rangeReg := range
        flagsReg := addSub.io.out.bits.exceptionFlags
        stateReg := LaunchRadius
      }
    }
  }

  when(stateReg === LaunchRadius) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := rangeReg
    multiply.io.in.bits.rhsBits := "h3f000000".U
    when(multiply.io.in.fire) {
      stateReg := WaitRadius
    }
  }
  when(stateReg === WaitRadius) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      val radius = multiply.io.out.bits.storedBits
      when(!finite(radius)) {
        clearResult(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        radiusReg := radius
        flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
        stateReg := LaunchMedian
      }
    }
  }

  when(stateReg === LaunchMedian) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := inputReg.min
    addSub.io.in.bits.rhsBits := radiusReg
    addSub.io.in.bits.subtract := false.B
    when(addSub.io.in.fire) {
      stateReg := WaitMedian
    }
  }
  when(stateReg === WaitMedian) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      val median = addSub.io.out.bits.storedBits
      val flags = flagsReg | addSub.io.out.bits.exceptionFlags
      when(!finite(median)) {
        clearResult(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        publish(median, flags)
      }
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitSzxFp32BlockStatisticsStage128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32BlockStatisticsStage(128),
    Array("--target-dir", "build/szx_fp32_block_statistics_128")
  )
}
