/*
 * ReMoZ | prediction | FloatingSequentialBlockMinMax
 *
 * - Input: in (SampleBlock).
 * - Outputs: out (FloatingMinMaxSummary), error (StreamStatus).
 */

package modularhwcomp.statistics

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  FloatingSortableKey,
  FloatingStoredPatternClassifier
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{FloatingMinMaxSummary, SampleBlock, StreamStatus}

/**
  * Sequential numeric minimum/maximum scan for selected floating formats.
  *
  * The compact output retains exact min/max IEEE/bfloat stored patterns and
  * the complete BlockTag. A sortable-key comparison gives numeric order for
  * finite values; the explicit zero tie rule matches ordinary IEEE `>`/`<`
  * comparisons, so the first encountered sign of zero is retained. The
  * module accepts finite normals, subnormals, and either signed zero, rejects
  * NaN/infinity with a ProtocolViolation pulse, and verifies canonical-zero
  * padding beyond itemCount.
  *
  * One stored value is examined per cycle. The resulting registered record is
  * stable under output backpressure, avoiding a block-wide comparison tree on
  * the timing path. This is a generic statistics primitive: it computes no
  * SZx radius, median, precision, or byte format.
  */
class FloatingSequentialBlockMinMax(
    val scalarFormat: ScalarFormat,
    val maxBlockSize: Int = 128
) extends Module {
  private val selected =
    FloatingStoredPatternClassifier.requireParameters(scalarFormat)
  FloatingSortableKey.requireParameters(scalarFormat)
  require(maxBlockSize >= 1,
    "FloatingSequentialBlockMinMax maxBlockSize must be positive")

  private val width = selected.width
  private val indexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, width)))
    val out = Decoupled(new FloatingMinMaxSummary(width))
    val error = Valid(StreamStatus())
  })

  private def exponent(word: UInt): UInt = word(
    selected.fractionBits + selected.exponentBits - 1,
    selected.fractionBits)
  private def finite(word: UInt): Bool = !exponent(word).andR
  private def zero(word: UInt): Bool = !word(width - 2, 0).orR
  private def key(word: UInt): UInt =
    FloatingSortableKey.encodeUInt(word, width)
  private def numericLess(left: UInt, right: UInt): Bool =
    !(zero(left) && zero(right)) && key(left) < key(right)

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val scanIndexReg = RegInit(0.U(indexBits.W))
  val minimumReg = Reg(UInt(width.W))
  val maximumReg = Reg(UInt(width.W))
  val invalidReg = RegInit(false.B)
  val inputReg = Reg(new SampleBlock(maxBlockSize, width))
  val resultReg = Reg(new FloatingMinMaxSummary(width))

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "floating block min/max itemCount is outside the bounded block")
    for (lane <- 0 until maxBlockSize) {
      when(lane.U >= io.in.bits.tag.itemCount) {
        assert(io.in.bits.samples(lane) === 0.U,
          "floating block min/max inactive sample lanes must be canonical zero")
      }
    }
    inputReg := io.in.bits
    minimumReg := io.in.bits.samples(0)
    maximumReg := io.in.bits.samples(0)
    invalidReg := !finite(io.in.bits.samples(0))
    scanIndexReg := 1.U
    busyReg := true.B
  }

  val scanNeeded = scanIndexReg < inputReg.tag.itemCount
  val scannedValue = Mux(
    scanNeeded,
    inputReg.samples(scanIndexReg),
    inputReg.samples(0)
  )
  val nextMinimum = Mux(
    scanNeeded && numericLess(scannedValue, minimumReg),
    scannedValue,
    minimumReg
  )
  val nextMaximum = Mux(
    scanNeeded && numericLess(maximumReg, scannedValue),
    scannedValue,
    maximumReg
  )
  val nextInvalid = invalidReg || (scanNeeded && !finite(scannedValue))

  when(busyReg) {
    minimumReg := nextMinimum
    maximumReg := nextMaximum
    invalidReg := nextInvalid
    when(!scanNeeded || scanIndexReg +& 1.U >= inputReg.tag.itemCount) {
      busyReg := false.B
      when(nextInvalid) {
        io.error.valid := true.B
        io.error.bits := StreamStatus.ProtocolViolation
      }.otherwise {
        resultReg.tag := inputReg.tag
        resultReg.minBits := nextMinimum
        resultReg.maxBits := nextMaximum
        resultValidReg := true.B
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}

object EmitFloatingSequentialBlockMinMaxBinary16x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSequentialBlockMinMax(ScalarFormat.binary16, 128),
    Array("--target-dir", "build/floating_sequential_block_min_max_binary16x128")
  )
}

object EmitFloatingSequentialBlockMinMaxBFloat16x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSequentialBlockMinMax(ScalarFormat.BFloat16, 128),
    Array("--target-dir", "build/floating_sequential_block_min_max_bfloat16x128")
  )
}

object EmitFloatingSequentialBlockMinMaxBinary32x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSequentialBlockMinMax(ScalarFormat.binary32, 128),
    Array("--target-dir", "build/floating_sequential_block_min_max_binary32x128")
  )
}
