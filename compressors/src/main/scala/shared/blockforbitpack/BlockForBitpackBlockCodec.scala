/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackBlockCodec
 *
 * Serializes one exact BFP1 compressed block as:.
 * - Definitions: BlockForBitpackOffsetBlockSerializer, BlockForBitpackBlockParser,
 *   EmitBlockForBitpackBlockParserUInt16.
 */

package modularhwcomp.formats.blockforbitpack

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one exact BFP1 compressed block as:
  *
  *   little-endian base, one-byte bit width, LSB-first packed offsets.
  *
  * Block length is omitted because the 64-sample size and final partial count
  * are implied by the frame header. One-bit-at-a-time packing avoids a wide
  * variable-shift network while preserving arbitrary output backpressure.
  */
class BlockForBitpackOffsetBlockSerializer(
    val sampleBits: Int = 16,
    val blockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(blockSize >= 1 && blockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val baseIndexBits = math.max(1, log2Ceil(sampleBytes))
  private val laneBits = math.max(1, log2Ceil(blockSize))
  private val codeBitBits = math.max(1, log2Ceil(sampleBits))

  object State extends ChiselEnum {
    val idle, base, bitWidth, payloadBuild, payloadEmit = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new OffsetBlock(blockSize, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new OffsetBlock(blockSize, sampleBits))
  val baseIndexReg = RegInit(0.U(baseIndexBits.W))
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val codeBitIndexReg = RegInit(0.U(codeBitBits.W))
  val byteBitIndexReg = RegInit(0.U(3.W))
  val byteAccumulatorReg = RegInit(0.U(8.W))
  val payloadByteReg = RegInit(0.U(8.W))
  val finalPayloadByteReg = RegInit(false.B)

  val finalBaseByte = baseIndexReg === (sampleBytes - 1).U
  val outputByte = WireDefault(0.U(8.W))
  val outputValid = WireDefault(false.B)
  val finalRecordByte = WireDefault(false.B)

  switch(stateReg) {
    is(State.base) {
      outputValid := true.B
      outputByte := (blockReg.base >> (baseIndexReg << 3))(7, 0)
    }
    is(State.bitWidth) {
      outputValid := true.B
      outputByte := blockReg.bitWidth
      finalRecordByte := blockReg.bitWidth === 0.U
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
  io.out.bits.frameStart :=
    stateReg === State.base && baseIndexReg === 0.U &&
      blockReg.tag.blockIndex === 0.U
  io.out.bits.frameEnd := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= blockSize.U,
      "BFP1 serializer: item count is outside the selected block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "BFP1 serializer: bit width exceeds the sample representation")
    for (index <- 0 until blockSize) {
      when(index.U < io.in.bits.tag.itemCount) {
        assert((io.in.bits.offsets(index) >> io.in.bits.bitWidth) === 0.U,
          "BFP1 serializer: offset exceeds the declared width")
      }
    }
    blockReg := io.in.bits
    baseIndexReg := 0.U
    stateReg := State.base
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.base) {
        when(finalBaseByte) {
          baseIndexReg := 0.U
          stateReg := State.bitWidth
        }.otherwise {
          baseIndexReg := baseIndexReg + 1.U
        }
      }
      is(State.bitWidth) {
        when(blockReg.bitWidth === 0.U) {
          stateReg := State.idle
        }.otherwise {
          laneIndexReg := 0.U
          codeBitIndexReg := 0.U
          byteBitIndexReg := 0.U
          byteAccumulatorReg := 0.U
          finalPayloadByteReg := false.B
          stateReg := State.payloadBuild
        }
      }
      is(State.payloadEmit) {
        stateReg := Mux(
          finalPayloadByteReg, State.idle, State.payloadBuild)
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

/**
  * Parses BFP1 block records and validates exact section arithmetic.
  *
  * Counts are derived from the header, widths are bounded, high padding bits
  * must be zero, and cumulative block/bit/byte totals must exactly match the
  * declared frame before the final block is released.
  */
class BlockForBitpackBlockParser(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val blockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(blockSize >= 1 && blockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val maxPayloadBits = blockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val sampleCountBits = log2Ceil(maxFrameSamples + 1)
  private val widthBits = log2Ceil(sampleBits + 1)
  private val baseIndexBits = math.max(1, log2Ceil(sampleBytes))
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes + 1))

  object State extends ChiselEnum {
    val idle, base, bitWidth, clearPayload, payload, validate, finish, waitOutput = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new BlockForBitpackParseConfig(
        maxFrameSamples, blockSize, sampleBits)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new PackedBlock(blockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val configReg = Reg(new BlockForBitpackParseConfig(
    maxFrameSamples, blockSize, sampleBits))
  val blockIndexReg = RegInit(0.U(sampleCountBits.W))
  val remainingSamplesReg = RegInit(0.U(sampleCountBits.W))
  val baseReg = RegInit(0.U(sampleBits.W))
  val baseIndexReg = RegInit(0.U(baseIndexBits.W))
  val widthReg = RegInit(0.U(widthBits.W))
  val expectedBitsReg = RegInit(0.U(log2Ceil(maxPayloadBits + 1).W))
  val expectedBytesReg = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  val payloadReg = Reg(UInt(maxPayloadBits.W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))
  val consumedBytesReg = RegInit(0.U(32.W))
  val accumulatedBitsReg =
    RegInit(0.U(log2Ceil(maxFrameSamples * sampleBits + 1).W))
  val outReg = Reg(new PackedBlock(blockSize, sampleBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val currentCount = Mux(
    remainingSamplesReg > blockSize.U,
    blockSize.U,
    remainingSamplesReg
  )
  val currentLastBlock = remainingSamplesReg <= blockSize.U
  val completedBase = baseReg |
    ((byte.asUInt << (baseIndexReg << 3))(sampleBits - 1, 0))
  val finalBaseByte = baseIndexReg === (sampleBytes - 1).U
  val finalPayloadByte = payloadIndexReg +& 1.U >= expectedBytesReg
  val completedPayload = payloadReg |
    ((byte.asUInt << (payloadIndexReg << 3))(maxPayloadBits - 1, 0))
  val recordEndsOnWidth = stateReg === State.bitWidth && byte === 0.U
  val recordEndsOnPayload =
    stateReg === State.payload && finalPayloadByte
  val recordEnds = recordEndsOnWidth || recordEndsOnPayload
  val expectedFrameStart =
    blockIndexReg === 0.U && stateReg === State.base &&
      baseIndexReg === 0.U
  val expectedFrameEnd = recordEnds && currentLastBlock
  val badWidth = stateReg === State.bitWidth && byte > sampleBits.U
  val validLastPayloadBits = expectedBitsReg(2, 0)
  val badPadding =
    stateReg === State.payload && finalPayloadByte &&
      validLastPayloadBits =/= 0.U &&
      (byte >> validLastPayloadBits).orR
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedFrameStart ||
      io.in.bits.frameEnd =/= expectedFrameEnd
  val consuming =
    stateReg === State.base || stateReg === State.bitWidth ||
      stateReg === State.payload

  io.cfg.ready :=
    !configuredReg && stateReg === State.idle && !outValidReg
  io.in.ready := configuredReg && !outValidReg && consuming
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    configuredReg := true.B
    blockIndexReg := 0.U
    remainingSamplesReg := io.cfg.bits.sampleCount
    baseReg := 0.U
    baseIndexReg := 0.U
    consumedBytesReg := 0.U
    accumulatedBitsReg := 0.U
    stateReg := State.base
  }

  when(stateReg === State.clearPayload) {
    payloadReg := 0.U
    payloadIndexReg := 0.U
    stateReg := State.payload
  }

  // Validate frame totals from registered record metadata. Keeping this work
  // out of the final input-byte cycle avoids placing payload assembly, a
  // variable-width product, and all three frame-total comparisons on one path.
  // The extra internal cycle does not change the byte-stream protocol because
  // input is already stopped until the completed block is released.
  when(stateReg === State.validate) {
    val completedBlockCount = blockIndexReg +& 1.U
    val totalsValid =
      completedBlockCount === configReg.blockCount &&
        consumedBytesReg === configReg.payloadByteCount &&
        accumulatedBitsReg === configReg.entropyBitCount
    val blockCountValid = Mux(
      currentLastBlock,
      totalsValid,
      completedBlockCount < configReg.blockCount
    )

    when(!blockCountValid) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      stateReg := State.idle
      blockIndexReg := 0.U
      remainingSamplesReg := 0.U
      baseReg := 0.U
      payloadIndexReg := 0.U
    }.otherwise {
      stateReg := State.finish
    }
  }

  when(stateReg === State.finish) {
    outReg.tag.frameId := configReg.frameId
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount := currentCount
    outReg.tag.lastBlock := currentLastBlock
    outReg.base := baseReg
    outReg.bitWidth := widthReg
    outReg.nBits := expectedBitsReg
    outReg.nBytes := expectedBytesReg
    outReg.payload := Mux(widthReg === 0.U, 0.U, payloadReg)
    outValidReg := true.B
    stateReg := State.waitOutput
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      blockIndexReg := 0.U
      remainingSamplesReg := 0.U
      stateReg := State.idle
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
      remainingSamplesReg :=
        remainingSamplesReg - outReg.tag.itemCount
      baseReg := 0.U
      baseIndexReg := 0.U
      stateReg := State.base
    }
  }

  when(io.in.fire) {
    val nextConsumedBytes = consumedBytesReg + 1.U
    // A zero-width record contributes no bits. A nonzero record reaches its
    // end only after expectedBitsReg has been registered in the width state.
    val nextAccumulatedBits = accumulatedBitsReg + Mux(
      recordEndsOnPayload,
      expectedBitsReg,
      0.U
    )

    when(markerMalformed || badWidth || badPadding) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      stateReg := State.idle
      blockIndexReg := 0.U
      remainingSamplesReg := 0.U
      baseReg := 0.U
      payloadIndexReg := 0.U
    }.otherwise {
      consumedBytesReg := nextConsumedBytes
      switch(stateReg) {
        is(State.base) {
          baseReg := completedBase
          when(finalBaseByte) {
            baseIndexReg := 0.U
            stateReg := State.bitWidth
          }.otherwise {
            baseIndexReg := baseIndexReg + 1.U
          }
        }
        is(State.bitWidth) {
          val boundedWidth = byte(widthBits - 1, 0)
          val expectedBits = currentCount * boundedWidth
          widthReg := boundedWidth
          expectedBitsReg := expectedBits
          expectedBytesReg := (expectedBits + 7.U) >> 3
          when(byte === 0.U) {
            accumulatedBitsReg := nextAccumulatedBits
            stateReg := State.validate
          }.otherwise {
            stateReg := State.clearPayload
          }
        }
        is(State.payload) {
          payloadReg := completedPayload
          when(finalPayloadByte) {
            accumulatedBitsReg := nextAccumulatedBits
            stateReg := State.validate
          }.otherwise {
            payloadIndexReg := payloadIndexReg + 1.U
          }
        }
      }
    }
  }
}

object EmitBlockForBitpackBlockParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockForBitpackBlockParser(16, 4096, 64),
    Array("--target-dir", "build/block_for_bitpack_block_parser_uint16")
  )
}

