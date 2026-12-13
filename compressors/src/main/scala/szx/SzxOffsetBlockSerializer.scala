/*
 * ReMoZ | szx | SzxOffsetBlockSerializer
 *
 * - Input: in (OffsetBlock).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, OffsetBlock}

/**
  * Streams an analyzed SZx offset block directly into its external byte record.
  *
  * Metadata matches [[SzxBlockSerializer]], but payload codes are consumed one
  * bit per cycle and accumulated into an eight-bit output register. This avoids
  * both the full-block payload register and the array of wide variable shifters
  * while retaining exact LSB-first codes and stable Decoupled backpressure.
  */
class SzxOffsetBlockSerializer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxOffsetBlockSerializer supports SZx integer widths 8, 16, and 32")
  require(maxBlockSize >= 1,
    "SzxOffsetBlockSerializer maxBlockSize must be positive")

  private val laneBits = math.max(1, log2Ceil(maxBlockSize))
  private val codeBitBits = math.max(1, log2Ceil(sampleBits))

  object State extends ChiselEnum {
    val idle, tag, length, base, bitWidth, payloadBuild, payloadEmit = Value
  }

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val lengthRemainingReg = RegInit(0.U(32.W))
  val baseIndexReg = RegInit(0.U(2.W))
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val codeBitIndexReg = RegInit(0.U(codeBitBits.W))
  val byteBitIndexReg = RegInit(0.U(3.W))
  val byteAccumulatorReg = RegInit(0.U(8.W))
  val payloadByteReg = RegInit(0.U(8.W))
  val finalPayloadByteReg = RegInit(false.B)

  val constantBlock = blockReg.bitWidth === 0.U
  val base32 = blockReg.base.pad(32)
  val lengthByte = Cat(lengthRemainingReg >= 128.U, lengthRemainingReg(6, 0))
  val finalBaseByte = baseIndexReg === 3.U

  val outputByte = WireDefault(0.U(8.W))
  val outputValid = WireDefault(false.B)
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.tag) {
      outputValid := true.B
      outputByte := Mux(constantBlock, 0.U, 1.U)
    }
    is(State.length) {
      outputValid := true.B
      outputByte := lengthByte
    }
    is(State.base) {
      outputValid := true.B
      outputByte := (base32 >> (baseIndexReg << 3))(7, 0)
      finalRecordByte := constantBlock && finalBaseByte
    }
    is(State.bitWidth) {
      outputValid := true.B
      outputByte := blockReg.bitWidth
    }
    is(State.payloadEmit) {
      outputValid := true.B
      outputByte := payloadByteReg
      finalRecordByte := finalPayloadByteReg
    }
  }

  io.in.ready := stateReg === State.idle
  io.out.valid := outputValid
  io.out.bits.data := outputByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzxOffsetBlockSerializer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "SzxOffsetBlockSerializer: bitWidth exceeds the sample representation")
    blockReg := io.in.bits
    lengthRemainingReg := io.in.bits.tag.itemCount
    baseIndexReg := 0.U
    stateReg := State.tag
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
          stateReg := State.base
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
        laneIndexReg := 0.U
        codeBitIndexReg := 0.U
        byteBitIndexReg := 0.U
        byteAccumulatorReg := 0.U
        finalPayloadByteReg := false.B
        stateReg := State.payloadBuild
      }
      is(State.payloadEmit) {
        when(finalPayloadByteReg) {
          stateReg := State.idle
        }.otherwise {
          stateReg := State.payloadBuild
        }
      }
    }
  }

  val currentCode = blockReg.offsets(laneIndexReg)
  val currentBit = currentCode(codeBitIndexReg)
  val nextAccumulator =
    byteAccumulatorReg | (currentBit.asUInt << byteBitIndexReg)
  val finalCodeBit = codeBitIndexReg +& 1.U >= blockReg.bitWidth
  val finalLane = laneIndexReg +& 1.U >= blockReg.tag.itemCount
  val finalPayloadBit = finalCodeBit && finalLane
  val completesByte = byteBitIndexReg === 7.U

  when(stateReg === State.payloadBuild) {
    when(codeBitIndexReg === 0.U) {
      assert((currentCode >> blockReg.bitWidth) === 0.U,
        "SzxOffsetBlockSerializer: code does not fit its declared bitWidth")
    }

    when(finalCodeBit) {
      codeBitIndexReg := 0.U
      when(!finalLane) {
        laneIndexReg := laneIndexReg + 1.U
      }
    }.otherwise {
      codeBitIndexReg := codeBitIndexReg + 1.U
    }

    when(completesByte || finalPayloadBit) {
      payloadByteReg := nextAccumulator
      finalPayloadByteReg := finalPayloadBit
      byteAccumulatorReg := 0.U
      byteBitIndexReg := 0.U
      stateReg := State.payloadEmit
    }.otherwise {
      byteAccumulatorReg := nextAccumulator
      byteBitIndexReg := byteBitIndexReg + 1.U
    }
  }
}
