/*
 * ReMoZ | prediction | SequentialBlockMinMax
 *
 * - Input: in (SampleBlock).
 * - Output: out (MinMaxBlock).
 */

package modularhwcomp.statistics

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{MinMaxBlock, SampleBlock}

/**
  * Registered exact minimum/maximum scan for a reserved sample block.
  *
  * This module has the same Decoupled contract and signedness semantics as
  * [[BlockMinMax]], but compares one stored sample per cycle. The bounded
  * latency removes the long item-count-dependent comparison cascade from the
  * critical path and holds the completed record under output backpressure.
  */
class SequentialBlockMinMax(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val signedData: Boolean = true
) extends Module {
  require(sampleBits >= 1, "SequentialBlockMinMax sampleBits must be positive")
  require(maxBlockSize >= 1,
    "SequentialBlockMinMax maxBlockSize must be positive")

  private val indexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new MinMaxBlock(maxBlockSize, sampleBits))
  })

  private def less(left: UInt, right: UInt): Bool = {
    if (signedData) left.asSInt < right.asSInt else left < right
  }

  private def greater(left: UInt, right: UInt): Bool = {
    if (signedData) left.asSInt > right.asSInt else left > right
  }

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val scanIndexReg = RegInit(0.U(indexBits.W))
  val minimumReg = Reg(UInt(sampleBits.W))
  val maximumReg = Reg(UInt(sampleBits.W))
  val inputReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val resultReg = Reg(new MinMaxBlock(maxBlockSize, sampleBits))

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SequentialBlockMinMax: itemCount is outside the bounded block")
    inputReg := io.in.bits
    minimumReg := io.in.bits.samples(0)
    maximumReg := io.in.bits.samples(0)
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
    scanNeeded && less(scannedValue, minimumReg),
    scannedValue,
    minimumReg
  )
  val nextMaximum = Mux(
    scanNeeded && greater(scannedValue, maximumReg),
    scannedValue,
    maximumReg
  )

  when(busyReg) {
    minimumReg := nextMinimum
    maximumReg := nextMaximum
    when(!scanNeeded || scanIndexReg +& 1.U >= inputReg.tag.itemCount) {
      resultReg.tag := inputReg.tag
      resultReg.samples := inputReg.samples
      resultReg.min := nextMinimum
      resultReg.max := nextMaximum
      busyReg := false.B
      resultValidReg := true.B
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}
