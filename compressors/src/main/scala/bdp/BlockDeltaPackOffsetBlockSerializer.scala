/*
 * ReMoZ | bdp | BlockDeltaPackOffsetBlockSerializer
 *
 * - Input: in (OffsetBlock).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, OffsetBlock}

/**
  * Streams a restartable delta block directly into its exact BDP1 record.
  *
  * This timing/area-oriented writer is byte-identical to the composition of
  * `FixedWidthBlockPacker` and [[BlockDeltaPackBlockSerializer]], but consumes
  * one code bit per cycle into an eight-bit register. It therefore removes the
  * full 1,088-bit payload register and 64-wide variable-shift OR network while
  * preserving the generic packed-block path as a compact functional baseline.
  */
class BlockDeltaPackOffsetBlockSerializer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val omitAnchorLane: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val codeBits = sampleBits + 1
  private val sampleBytes = sampleBits / 8
  private val anchorIndexBits = math.max(1, log2Ceil(sampleBytes))
  private val laneBits = math.max(1, log2Ceil(maxBlockSize))
  private val codeBitBits = math.max(1, log2Ceil(codeBits))

  object State extends ChiselEnum {
    val idle, count, bitWidth, anchor, payloadBuild, payloadEmit = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, codeBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new OffsetBlock(maxBlockSize, codeBits))
  val anchorIndexReg = RegInit(0.U(anchorIndexBits.W))
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val codeBitIndexReg = RegInit(0.U(codeBitBits.W))
  val byteBitIndexReg = RegInit(0.U(3.W))
  val byteAccumulatorReg = RegInit(0.U(8.W))
  val payloadByteReg = RegInit(0.U(8.W))
  val finalPayloadByteReg = RegInit(false.B)

  val payloadEmpty = blockReg.bitWidth === 0.U ||
    (if (omitAnchorLane) blockReg.tag.itemCount === 1.U else false.B)

  val finalAnchorByte = anchorIndexReg === (sampleBytes - 1).U
  val outputByte = WireDefault(0.U(8.W))
  val outputValid = WireDefault(false.B)
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.count) {
      outputValid := true.B
      outputByte := blockReg.tag.itemCount
    }
    is(State.bitWidth) {
      outputValid := true.B
      outputByte := blockReg.bitWidth
    }
    is(State.anchor) {
      outputValid := true.B
      outputByte := (blockReg.base >> (anchorIndexReg << 3))(7, 0)
      finalRecordByte := finalAnchorByte && payloadEmpty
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
      "BlockDeltaPackOffsetBlockSerializer: itemCount is outside the block")
    assert(io.in.bits.bitWidth <= codeBits.U,
      "BlockDeltaPackOffsetBlockSerializer: width exceeds the delta code")
    assert(!io.in.bits.base(codeBits - 1, sampleBits).orR,
      "BlockDeltaPackOffsetBlockSerializer: anchor exceeds the element width")
    for (index <- 0 until maxBlockSize) {
      when(index.U < io.in.bits.tag.itemCount) {
        assert((io.in.bits.offsets(index) >> io.in.bits.bitWidth) === 0.U,
          "BlockDeltaPackOffsetBlockSerializer: code exceeds declared width")
      }
    }
    blockReg := io.in.bits
    anchorIndexReg := 0.U
    stateReg := State.count
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.count) {
        stateReg := State.bitWidth
      }
      is(State.bitWidth) {
        anchorIndexReg := 0.U
        stateReg := State.anchor
      }
      is(State.anchor) {
        when(finalAnchorByte) {
          anchorIndexReg := 0.U
          when(payloadEmpty) {
            stateReg := State.idle
          }.otherwise {
            laneIndexReg := (if (omitAnchorLane) 1.U else 0.U)
            codeBitIndexReg := 0.U
            byteBitIndexReg := 0.U
            byteAccumulatorReg := 0.U
            finalPayloadByteReg := false.B
            stateReg := State.payloadBuild
          }
        }.otherwise {
          anchorIndexReg := anchorIndexReg + 1.U
        }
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

object EmitBlockDeltaPackOffsetBlockSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockDeltaPackOffsetBlockSerializer(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/block_delta_pack_offset_serializer_uint16")
  )
}
