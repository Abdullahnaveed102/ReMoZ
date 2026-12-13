/*
 * ReMoZ | streamvbyte | StreamVByteControlKeyParser
 *
 * - Input: in (StreamVByteKeyGroup).
 * - Outputs: out (StreamVByteDecodedControl), error (StreamStatus).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Parses one StreamVByte key into four per-value byte-width codes.
  *
  * The layout reader supplies the number of values in the group because the
  * raw key byte does not encode final-group length. Partial groups require zero
  * unused high fields, and a 16-bit stream rejects codes that request three or
  * four bytes. Malformed keys are consumed and reported without producing a
  * decoded control record.
  */
class StreamVByteControlKeyParser(val valueBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteControlKeyParser supports unsigned 16- or 32-bit values")

  private val groupSize = StreamVByteConstants.ValuesPerGroup

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new StreamVByteKeyGroup))
    val out   = Decoupled(new StreamVByteDecodedControl)
    val error = Valid(StreamStatus())
  })

  val decodedCodes = Wire(Vec(groupSize, UInt(2.W)))
  val laneBytes = Wire(Vec(groupSize, UInt(3.W)))
  for (index <- 0 until groupSize) {
    decodedCodes(index) := io.in.bits.key(2 * index + 1, 2 * index)
    val valid = index.U < io.in.bits.nValues
    laneBytes(index) := Mux(valid, decodedCodes(index) +& 1.U, 0.U)
    io.out.bits.codes(index) := Mux(valid, decodedCodes(index), 0.U)
  }

  val invalidCount = io.in.bits.nValues < 1.U || io.in.bits.nValues > groupSize.U
  val noncanonicalPadding = MuxLookup(io.in.bits.nValues, true.B, Seq(
    1.U -> (io.in.bits.key(7, 2) =/= 0.U),
    2.U -> (io.in.bits.key(7, 4) =/= 0.U),
    3.U -> (io.in.bits.key(7, 6) =/= 0.U),
    4.U -> false.B
  ))
  val unsupported16BitCode =
    if (valueBits == 16) {
      (0 until groupSize).map { index =>
        index.U < io.in.bits.nValues && decodedCodes(index) > 1.U
      }.reduce(_ || _)
    } else {
      false.B
    }
  val partialBeforeFrameEnd =
    io.in.bits.nValues < groupSize.U && !io.in.bits.frameEnd
  val malformed = invalidCount || partialBeforeFrameEnd ||
    noncanonicalPadding || unsupported16BitCode

  io.out.valid           := io.in.valid && !malformed
  io.out.bits.nValues    := io.in.bits.nValues
  io.out.bits.dataBytes  := laneBytes.reduce(_ +& _)
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := Mux(malformed, true.B, io.out.ready)

  io.error.valid := io.in.valid && io.in.ready && malformed
  io.error.bits  := StreamStatus.MalformedStream
}

/** Emits a 32-bit StreamVByte control-key parser for RTL inspection. */
object EmitStreamVByteControlKeyParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteControlKeyParser(valueBits = 32),
    Array("--target-dir", "build/streamvbyte_control_key_parser")
  )
}
