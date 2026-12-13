/*
 * ReMoZ | szx | SzxFp32StatisticsStages
 *
 * Genuine SZx binary32 range/radius derivation.
 * - Methods: exponent, finite, zero.
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.FloatingSortableKey
import modularhwcomp.protocol.{
  FloatingMinMaxSummary,
  SampleBlock,
  StreamStatus,
  SzxFp32MedianSummary,
  SzxFp32RadiusSummary
}
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32MulRneIterative
}
import modularhwcomp.statistics.FloatingSequentialBlockMinMax

private[szx] object SzxFp32StatisticsChecks {
  def exponent(word: UInt): UInt = word(30, 23)
  def finite(word: UInt): Bool = exponent(word) =/= 255.U
  def zero(word: UInt): Bool = !word(30, 0).orR
  def less(left: UInt, right: UInt): Bool =
    !(zero(left) && zero(right)) &&
      FloatingSortableKey.encodeUInt(left, 32) <
        FloatingSortableKey.encodeUInt(right, 32)
}

/**
  * Genuine SZx binary32 range/radius derivation.
  *
  * This family module consumes only the compact tagged result of the generic
  * floating min/max scan. It evaluates the two upstream operations separately:
  * range = RNE(max-min), then radius = RNE(range*0.5). Intermediate overflow,
  * malformed tags, non-finite bounds, and reversed bounds return a canonical
  * invalid result. The associated samples remain in their artifact owner.
  */
class SzxFp32RadiusDeriver(val maxBlockSize: Int = 128) extends Module {
  require(maxBlockSize >= 1,
    "SZx FP32 radius block capacity must be positive")

  private object State extends ChiselEnum {
    val Idle, LaunchRange, WaitRange, LaunchRadius, WaitRadius, Result = Value
  }
  import State._
  import SzxFp32StatisticsChecks._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FloatingMinMaxSummary(32)))
    val out = Decoupled(new SzxFp32RadiusSummary)
  })

  private val addSub = Module(new Binary32AddSubRneIterative)
  private val multiply = Module(new Binary32MulRneIterative)
  private val stateReg = RegInit(Idle)
  private val inputReg = Reg(new FloatingMinMaxSummary(32))
  private val rangeReg = Reg(UInt(32.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new SzxFp32RadiusSummary)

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

  private def reject(status: StreamStatus.Type): Unit = {
    resultReg := 0.U.asTypeOf(new SzxFp32RadiusSummary)
    resultReg.status := status
    stateReg := Result
  }

  when(io.in.fire) {
    val malformed =
      io.in.bits.tag.itemCount < 1.U ||
        io.in.bits.tag.itemCount > maxBlockSize.U ||
        !finite(io.in.bits.minBits) ||
        !finite(io.in.bits.maxBits) ||
        less(io.in.bits.maxBits, io.in.bits.minBits)
    when(malformed) {
      reject(StreamStatus.ProtocolViolation)
    }.otherwise {
      inputReg := io.in.bits
      flagsReg := 0.U
      stateReg := LaunchRange
    }
  }

  when(stateReg === LaunchRange) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := inputReg.maxBits
    addSub.io.in.bits.rhsBits := inputReg.minBits
    addSub.io.in.bits.subtract := true.B
    when(addSub.io.in.fire) { stateReg := WaitRange }
  }
  when(stateReg === WaitRange) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      when(!finite(addSub.io.out.bits.storedBits)) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        rangeReg := addSub.io.out.bits.storedBits
        flagsReg := addSub.io.out.bits.exceptionFlags
        stateReg := LaunchRadius
      }
    }
  }
  when(stateReg === LaunchRadius) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := rangeReg
    multiply.io.in.bits.rhsBits := "h3f000000".U
    when(multiply.io.in.fire) { stateReg := WaitRadius }
  }
  when(stateReg === WaitRadius) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      when(!finite(multiply.io.out.bits.storedBits)) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        resultReg.tag := inputReg.tag
        resultReg.minBits := inputReg.minBits
        resultReg.maxBits := inputReg.maxBits
        resultReg.radiusBits := multiply.io.out.bits.storedBits
        resultReg.arithmeticExceptionFlags :=
          flagsReg | multiply.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        stateReg := Result
      }
    }
  }

  when(io.out.fire) { stateReg := Idle }
}

/**
  * Genuine SZx binary32 median derivation.
  *
  * The service evaluates median = RNE(min+radius), retains the compact block
  * identity and prior arithmetic flags, and reports any invalid predecessor or
  * non-finite result as a canonical invalid record. It owns no sample storage,
  * precision decision, truncation, leading-byte map, or external format.
  */
class SzxFp32MedianDeriver(val maxBlockSize: Int = 128) extends Module {
  require(maxBlockSize >= 1,
    "SZx FP32 median block capacity must be positive")

  private object State extends ChiselEnum {
    val Idle, LaunchMedian, WaitMedian, Result = Value
  }
  import State._
  import SzxFp32StatisticsChecks._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzxFp32RadiusSummary))
    val out = Decoupled(new SzxFp32MedianSummary)
  })

  private val addSub = Module(new Binary32AddSubRneIterative)
  private val stateReg = RegInit(Idle)
  private val inputReg = Reg(new SzxFp32RadiusSummary)
  private val resultReg = Reg(new SzxFp32MedianSummary)

  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
  addSub.io.out.ready := false.B

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def reject(status: StreamStatus.Type): Unit = {
    resultReg := 0.U.asTypeOf(new SzxFp32MedianSummary)
    resultReg.status := status
    stateReg := Result
  }

  when(io.in.fire) {
    val malformed =
      !io.in.bits.isValid ||
        io.in.bits.status =/= StreamStatus.Success ||
        io.in.bits.tag.itemCount < 1.U ||
        io.in.bits.tag.itemCount > maxBlockSize.U ||
        !finite(io.in.bits.minBits) ||
        !finite(io.in.bits.maxBits) ||
        !finite(io.in.bits.radiusBits) ||
        io.in.bits.radiusBits(31)
    when(malformed) {
      reject(StreamStatus.ProtocolViolation)
    }.otherwise {
      inputReg := io.in.bits
      stateReg := LaunchMedian
    }
  }
  when(stateReg === LaunchMedian) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := inputReg.minBits
    addSub.io.in.bits.rhsBits := inputReg.radiusBits
    when(addSub.io.in.fire) { stateReg := WaitMedian }
  }
  when(stateReg === WaitMedian) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      when(!finite(addSub.io.out.bits.storedBits)) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        resultReg.tag := inputReg.tag
        resultReg.minBits := inputReg.minBits
        resultReg.maxBits := inputReg.maxBits
        resultReg.radiusBits := inputReg.radiusBits
        resultReg.medianBits := addSub.io.out.bits.storedBits
        resultReg.arithmeticExceptionFlags :=
          inputReg.arithmeticExceptionFlags |
            addSub.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        stateReg := Result
      }
    }
  }

  when(io.out.fire) { stateReg := Idle }
}

object EmitSzxFp32RadiusDeriver128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32RadiusDeriver(128),
    Array("--target-dir", "build/szx_fp32_radius_deriver_128")
  )
}

object EmitSzxFp32MedianDeriver128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32MedianDeriver(128),
    Array("--target-dir", "build/szx_fp32_median_deriver_128")
  )
}
/**
  * Contract-shaped genuine-SZx block statistics composition.
  *
  * This wrapper demonstrates the intended library use: a generic finite
  * floating min/max primitive feeds two family-specific, compact arithmetic
  * stages through direct ready/valid edges. Only the compact tagged statistics
  * leave the spine; the complete samples are expected to reside in a separate
  * block artifact store owned by the parent compressor.
  */
class SzxFp32BlockStatisticsSpine(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1,
    "SZx FP32 statistics spine capacity must be positive")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, 32)))
    val out = Decoupled(new SzxFp32MedianSummary)
    val error = Valid(StreamStatus())
  })

  private val minMax = Module(new FloatingSequentialBlockMinMax(
    modularhwcomp.api.ScalarFormat.binary32, maxBlockSize))
  private val radius = Module(new SzxFp32RadiusDeriver(maxBlockSize))
  private val median = Module(new SzxFp32MedianDeriver(maxBlockSize))

  minMax.io.in <> io.in
  radius.io.in <> minMax.io.out
  median.io.in <> radius.io.out
  io.out <> median.io.out
  io.error.valid := minMax.io.error.valid
  io.error.bits := minMax.io.error.bits
}

object EmitSzxFp32BlockStatisticsSpine128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32BlockStatisticsSpine(128),
    Array("--target-dir", "build/szx_fp32_block_statistics_spine_128")
  )
}
