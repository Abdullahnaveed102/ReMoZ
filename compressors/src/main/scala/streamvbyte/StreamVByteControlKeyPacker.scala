/*
 * ReMoZ | streamvbyte | StreamVByteControlKeyPacker
 *
 * - Input: in (StreamVByteClassifiedGroup).
 * - Output: out (StreamVByteKeyedGroup).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs four 2-bit StreamVByte width codes into one canonical control key.
  *
  * Lane zero occupies key bits 1:0, lane one bits 3:2, and so on, exactly
  * matching the software reference. The key, classified values and reserved
  * byte count must reach the data emitter in the same transfer. Unused
  * lanes must already be zero, making partial-group keys canonical.
  */
class StreamVByteControlKeyPacker(val valueBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteControlKeyPacker supports unsigned 16- or 32-bit values")

  private val groupSize = StreamVByteConstants.ValuesPerGroup

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new StreamVByteClassifiedGroup(valueBits)))
    val out = Decoupled(new StreamVByteKeyedGroup(valueBits))
  })

  io.out.valid           := io.in.valid
  io.out.bits.values     := io.in.bits.values
  io.out.bits.codes      := io.in.bits.codes
  io.out.bits.key        := Cat(
    io.in.bits.codes(3), io.in.bits.codes(2),
    io.in.bits.codes(1), io.in.bits.codes(0)
  )
  io.out.bits.nValues    := io.in.bits.nValues
  io.out.bits.dataBytes  := io.in.bits.dataBytes
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  val recomputedBytes = (0 until groupSize).map { index =>
    Mux(index.U < io.in.bits.nValues, io.in.bits.codes(index) +& 1.U, 0.U(3.W))
  }.reduce(_ +& _)

  when(io.in.fire) {
    assert(io.in.bits.nValues >= 1.U && io.in.bits.nValues <= groupSize.U,
      "StreamVByteControlKeyPacker: nValues must describe one to four values")
    assert(io.in.bits.dataBytes === recomputedBytes,
      "StreamVByteControlKeyPacker: dataBytes disagrees with the width codes")
    assert(io.in.bits.nValues === groupSize.U || io.in.bits.frameEnd,
      "StreamVByteControlKeyPacker: a partial group must be the final group")

    for (index <- 0 until groupSize) {
      when(index.U >= io.in.bits.nValues) {
        assert(io.in.bits.codes(index) === 0.U && io.in.bits.values(index) === 0.U,
          "StreamVByteControlKeyPacker: invalid lanes must be canonical zero")
      }
      if (valueBits == 16) {
        when(index.U < io.in.bits.nValues) {
          assert(io.in.bits.codes(index) <= 1.U,
            "StreamVByteControlKeyPacker: a 16-bit value cannot require 3 or 4 bytes")
        }
      }
    }
  }
}

/** Emits a 32-bit StreamVByte control-key packer for RTL inspection. */
object EmitStreamVByteControlKeyPacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteControlKeyPacker(valueBits = 32),
    Array("--target-dir", "build/streamvbyte_control_key_packer")
  )
}
