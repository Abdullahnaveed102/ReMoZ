/*
 * ReMoZ | szx | SzxBlockSerializer
 *
 * - Input: in (PackedBlock).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, PackedBlock}

/**
  * Serializes one `PackedBlock` in the exact `SZx_simple_INT` block format.
  *
  * Constant blocks emit tag 0, ULEB128 item count, and a 32-bit base. Variable
  * blocks emit tag 1, count, base, bit width, and the LSB-first payload bytes.
  * The global stream header is intentionally handled by a separate module.
  */
class SzxBlockSerializer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxBlockSerializer supports the SZx integer widths 8, 16, and 32")
  require(maxBlockSize >= 1, "SzxBlockSerializer maxBlockSize must be positive")

  private val maxPayloadBytes = (maxBlockSize * sampleBits + 7) / 8
  private val payloadIndexWidth = math.max(1, log2Ceil(maxPayloadBytes + 1))

  object State extends ChiselEnum {
    val idle, tag, length, base, bitWidth, payload = Value
  }

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new PackedBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg            = RegInit(State.idle)
  val blockReg            = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val lengthRemainingReg  = RegInit(0.U(32.W))
  val baseIndexReg        = RegInit(0.U(2.W))
  val payloadIndexReg     = RegInit(0.U(payloadIndexWidth.W))

  val constantBlock = blockReg.bitWidth === 0.U
  val base32        = blockReg.base.pad(32)
  val lengthByte    = Cat(lengthRemainingReg >= 128.U, lengthRemainingReg(6, 0))
  val finalBaseByte = baseIndexReg === 3.U
  val finalPayloadByte = payloadIndexReg === (blockReg.nBytes - 1.U)

  val outputByte = WireDefault(0.U(8.W))
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.tag) {
      outputByte := Mux(constantBlock, 0.U, 1.U)
    }
    is(State.length) {
      outputByte := lengthByte
    }
    is(State.base) {
      outputByte := (base32 >> (baseIndexReg << 3))(7, 0)
      finalRecordByte := constantBlock && finalBaseByte
    }
    is(State.bitWidth) {
      outputByte := blockReg.bitWidth
    }
    is(State.payload) {
      outputByte := (blockReg.payload >> (payloadIndexReg << 3))(7, 0)
      finalRecordByte := finalPayloadByte
    }
  }

  io.in.ready            := stateReg === State.idle
  io.out.valid           := stateReg =/= State.idle
  io.out.bits.data       := outputByte
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd   := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    val expectedBits  = io.in.bits.tag.itemCount * io.in.bits.bitWidth
    val expectedBytes = (expectedBits + 7.U) >> 3

    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzxBlockSerializer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "SzxBlockSerializer: bitWidth exceeds the sample representation")
    assert(io.in.bits.nBits === expectedBits && io.in.bits.nBytes === expectedBytes,
      "SzxBlockSerializer: packed payload counts are inconsistent")

    blockReg           := io.in.bits
    lengthRemainingReg := io.in.bits.tag.itemCount
    baseIndexReg       := 0.U
    assert((io.in.bits.payload >> io.in.bits.nBits) === 0.U,
      "SzxBlockSerializer: payload contains nonzero bits above nBits")
    payloadIndexReg    := 0.U
    stateReg           := State.tag
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.tag) {
        stateReg := State.length
      }
      is(State.length) {
        when(lengthRemainingReg >= 128.U) {
          lengthRemainingReg := lengthRemainingReg >> 7
        }.otherwise {
          baseIndexReg := 0.U
          stateReg     := State.base
        }
      }
      is(State.base) {
        when(finalBaseByte) {
          baseIndexReg := 0.U
          when(constantBlock) {
            stateReg := State.idle
          }.otherwise {
            stateReg := State.bitWidth
          }
        }.otherwise {
          baseIndexReg := baseIndexReg + 1.U
        }
      }
      is(State.bitWidth) {
        payloadIndexReg := 0.U
        stateReg        := State.payload
      }
      is(State.payload) {
        when(finalPayloadByte) {
          payloadIndexReg := 0.U
          stateReg        := State.idle
        }.otherwise {
          payloadIndexReg := payloadIndexReg + 1.U
        }
      }
    }
  }
}
