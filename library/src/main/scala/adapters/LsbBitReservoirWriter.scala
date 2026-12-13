/*
 * ReMoZ | adapters | LsbBitReservoirWriter
 *
 * - Input: in (LsbBitField).
 * - Output: out (LsbBitWord).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs bounded LSB-first fields into fixed-width physical words.
  *
  * Fields remain contiguous across both field and word boundaries. Full words
  * are emitted as soon as they are available; only the final word may be
  * partial, and its unused high bits remain zero. The implementation accepts
  * one complete bounded field, drains it, and retains at most wordBits - 1 bits
  * before accepting the next field.
  */
class LsbBitReservoirWriter(
    val maxFieldBits: Int = 136,
    val wordBits: Int = 64
) extends Module {
  require(maxFieldBits >= 1)
  require(wordBits >= 1)

  private val capacityBits = maxFieldBits + wordBits - 1
  private val countBits = log2Ceil(capacityBits + 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new LsbBitField(maxFieldBits)))
    val out = Decoupled(new LsbBitWord(wordBits))
  })

  val bufferReg = RegInit(0.U(capacityBits.W))
  val bitCountReg = RegInit(0.U(countBits.W))
  val drainingReg = RegInit(false.B)
  val endPendingReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val firstWordPendingReg = RegInit(false.B)

  val paddedInput = Cat(
    0.U((capacityBits - maxFieldBits).W),
    io.in.bits.data
  )
  val combinedBuffer = bufferReg | (paddedInput << bitCountReg)
  val combinedCount = bitCountReg +& io.in.bits.bitCount
  val haveFullWord = bitCountReg >= wordBits.U
  val haveFinalPartial = endPendingReg && bitCountReg =/= 0.U
  val outputIsFinal = endPendingReg && bitCountReg <= wordBits.U
  val outputValidBits = Mux(haveFullWord, wordBits.U, bitCountReg)

  io.in.ready := !drainingReg
  io.out.valid := drainingReg && (haveFullWord || haveFinalPartial)
  io.out.bits.data := bufferReg(wordBits - 1, 0)
  io.out.bits.validBits := outputValidBits
  io.out.bits.frameStart := firstWordPendingReg
  io.out.bits.frameEnd := outputIsFinal

  when(io.in.fire) {
    assert(io.in.bits.bitCount >= 1.U &&
      io.in.bits.bitCount <= maxFieldBits.U,
      "LsbBitReservoirWriter: field count is outside its bounded contract")
    assert((io.in.bits.data >> io.in.bits.bitCount) === 0.U,
      "LsbBitReservoirWriter: unused high field bits must be zero")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "LsbBitReservoirWriter: frameStart does not match reservoir state")
    assert(combinedCount <= capacityBits.U,
      "LsbBitReservoirWriter: bounded field exceeded reservoir capacity")

    bufferReg := combinedBuffer
    bitCountReg := combinedCount
    drainingReg := true.B
    endPendingReg := io.in.bits.frameEnd
    when(io.in.bits.frameStart) {
      frameOpenReg := true.B
      firstWordPendingReg := true.B
    }
  }

  // A non-final field with fewer than one word leaves its remainder resident.
  when(drainingReg && !haveFullWord && !endPendingReg) {
    drainingReg := false.B
  }

  when(io.out.fire) {
    firstWordPendingReg := false.B
    when(haveFullWord) {
      bufferReg := bufferReg >> wordBits
      bitCountReg := bitCountReg - wordBits.U
    }.otherwise {
      bufferReg := 0.U
      bitCountReg := 0.U
    }

    when(outputIsFinal) {
      bufferReg := 0.U
      bitCountReg := 0.U
      drainingReg := false.B
      endPendingReg := false.B
      frameOpenReg := false.B
      firstWordPendingReg := false.B
    }.elsewhen(haveFullWord && bitCountReg === wordBits.U) {
      drainingReg := false.B
    }
  }
}

object EmitLsbBitReservoirWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LsbBitReservoirWriter(136, 64),
    Array("--target-dir", "build/lsb_bit_reservoir_writer")
  )
}
