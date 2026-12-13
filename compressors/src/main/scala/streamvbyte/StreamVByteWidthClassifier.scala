/*
 * ReMoZ | streamvbyte | StreamVByteWidthClassifier
 *
 * - Input: in (SampleBeat).
 * - Output: out (StreamVByteClassifiedGroup).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Classifies up to four unsigned values by their minimal little-endian width.
  *
  * The output code matches the StreamVByte reference: code zero through three
  * means one through four data bytes. Values remain attached to their codes so
  * later key and data stages do not repeat classification. A short group is
  * legal only at frame end, and every invalid lane is cleared.
  */
class StreamVByteWidthClassifier(val valueBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteWidthClassifier supports unsigned 16- or 32-bit values")

  private val groupSize = StreamVByteConstants.ValuesPerGroup

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SampleBeat(groupSize, valueBits)))
    val out = Decoupled(new StreamVByteClassifiedGroup(valueBits))
  })

  private def byteCode(value: UInt): UInt = {
    if (valueBits == 16) {
      Mux(value < (BigInt(1) << 8).U, 0.U(2.W), 1.U(2.W))
    } else {
      Mux(value < (BigInt(1) << 8).U, 0.U(2.W),
        Mux(value < (BigInt(1) << 16).U, 1.U(2.W),
          Mux(value < (BigInt(1) << 24).U, 2.U(2.W), 3.U(2.W))))
    }
  }

  io.out.valid           := io.in.valid
  io.out.bits.nValues    := io.in.bits.nSamples
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  val laneBytes = Wire(Vec(groupSize, UInt(3.W)))
  for (index <- 0 until groupSize) {
    val valid = index.U < io.in.bits.nSamples
    val code = byteCode(io.in.bits.samples(index))
    io.out.bits.values(index) := Mux(valid, io.in.bits.samples(index), 0.U)
    io.out.bits.codes(index)  := Mux(valid, code, 0.U)
    laneBytes(index) := Mux(valid, code +& 1.U, 0.U)
  }
  io.out.bits.dataBytes := laneBytes.reduce(_ +& _)

  when(io.in.fire) {
    assert(io.in.bits.nSamples >= 1.U && io.in.bits.nSamples <= groupSize.U,
      "StreamVByteWidthClassifier: nSamples must describe one to four values")
    assert(io.in.bits.nSamples === groupSize.U || io.in.bits.frameEnd,
      "StreamVByteWidthClassifier: a partial group must be the final group")
  }
}

/** Emits a 32-bit StreamVByte width classifier for RTL inspection. */
object EmitStreamVByteWidthClassifier extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteWidthClassifier(valueBits = 32),
    Array("--target-dir", "build/streamvbyte_width_classifier")
  )
}
