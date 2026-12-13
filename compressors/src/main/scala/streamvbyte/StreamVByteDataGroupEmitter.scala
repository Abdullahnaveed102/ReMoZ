/*
 * ReMoZ | streamvbyte | StreamVByteDataGroupEmitter
 *
 * - Input: in (StreamVByteKeyedGroup).
 * - Output: out (StreamVByteEncodedGroup).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs one keyed StreamVByte group into up to sixteen data bytes.
  *
  * Each value contributes exactly `code + 1` little-endian bytes. The first
  * byte occupies payload bits 7:0 and later values follow without padding.
  * Keeping the key and payload in one bounded record lets a later layout writer
  * separate the control and data regions without changing the arithmetic path.
  */
class StreamVByteDataGroupEmitter(val valueBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteDataGroupEmitter supports unsigned 16- or 32-bit values")

  private val groupSize = StreamVByteConstants.ValuesPerGroup
  private val payloadBits = StreamVByteConstants.MaxDataBytesPerGroup * 8

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new StreamVByteKeyedGroup(valueBits)))
    val out = Decoupled(new StreamVByteEncodedGroup)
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

  val laneBytes = Wire(Vec(groupSize, UInt(3.W)))
  val prefixBytes = Wire(Vec(groupSize, UInt(5.W)))
  val lanePayloads = Wire(Vec(groupSize, UInt(payloadBits.W)))

  for (index <- 0 until groupSize) {
    val valid = index.U < io.in.bits.nValues
    laneBytes(index) := Mux(valid, io.in.bits.codes(index) +& 1.U, 0.U)
    if (index == 0) {
      prefixBytes(index) := 0.U
    } else {
      prefixBytes(index) := prefixBytes(index - 1) + laneBytes(index - 1)
    }

    val shiftBits = prefixBytes(index) << 3
    val shifted = io.in.bits.values(index).pad(payloadBits) << shiftBits
    lanePayloads(index) := Mux(valid, shifted(payloadBits - 1, 0), 0.U)
  }

  val recomputedBytes = laneBytes.reduce(_ +& _)
  val recomputedKey = Cat(
    io.in.bits.codes(3), io.in.bits.codes(2),
    io.in.bits.codes(1), io.in.bits.codes(0)
  )

  io.out.valid           := io.in.valid
  io.out.bits.key        := io.in.bits.key
  io.out.bits.payload    := lanePayloads.reduce(_ | _)
  io.out.bits.nBytes     := io.in.bits.dataBytes
  io.out.bits.nValues    := io.in.bits.nValues
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nValues >= 1.U && io.in.bits.nValues <= groupSize.U,
      "StreamVByteDataGroupEmitter: nValues must describe one to four values")
    assert(io.in.bits.dataBytes === recomputedBytes,
      "StreamVByteDataGroupEmitter: dataBytes disagrees with the width codes")
    assert(io.in.bits.key === recomputedKey,
      "StreamVByteDataGroupEmitter: key disagrees with the width codes")
    assert(io.in.bits.nValues === groupSize.U || io.in.bits.frameEnd,
      "StreamVByteDataGroupEmitter: a partial group must be the final group")

    for (index <- 0 until groupSize) {
      when(index.U < io.in.bits.nValues) {
        assert(io.in.bits.codes(index) === byteCode(io.in.bits.values(index)),
          "StreamVByteDataGroupEmitter: width code is not the canonical value width")
      }.otherwise {
        assert(io.in.bits.codes(index) === 0.U && io.in.bits.values(index) === 0.U,
          "StreamVByteDataGroupEmitter: invalid lanes must be canonical zero")
      }
    }
  }
}

/** Emits a 32-bit StreamVByte data-group emitter for RTL inspection. */
object EmitStreamVByteDataGroupEmitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteDataGroupEmitter(valueBits = 32),
    Array("--target-dir", "build/streamvbyte_data_group_emitter")
  )
}
