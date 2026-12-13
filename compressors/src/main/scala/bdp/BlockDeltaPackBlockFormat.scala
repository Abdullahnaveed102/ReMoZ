/*
 * ReMoZ | bdp | BlockDeltaPackBlockFormat
 *
 * Serializes one packed restartable-delta block.
 * - Definitions: BlockDeltaPackBlockSerializer, BlockDeltaPackBlockParser.
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one packed restartable-delta block.
  *
  * The exact record is `itemCount, bitWidth, anchor, payload`. Count and width
  * are one byte, the anchor uses the frame element width in little-endian
  * order, and the LSB-first payload contains `itemCount` fixed-width codes.
  * Width zero is a constant block and therefore has no payload bytes.
  */
class BlockDeltaPackBlockSerializer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val codeBits = sampleBits + 1
  private val sampleBytes = sampleBits / 8
  private val maxPayloadBits = maxBlockSize * codeBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val anchorIndexBits = math.max(1, log2Ceil(sampleBytes))
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))

  object State extends ChiselEnum {
    val idle, count, bitWidth, anchor, payload = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new PackedBlock(maxBlockSize, codeBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new PackedBlock(maxBlockSize, codeBits))
  val anchorIndexReg = RegInit(0.U(anchorIndexBits.W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))

  val finalAnchorByte = anchorIndexReg === (sampleBytes - 1).U
  val finalPayloadByte = payloadIndexReg +& 1.U >= blockReg.nBytes
  val outputByte = WireDefault(0.U(8.W))
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.count) {
      outputByte := blockReg.tag.itemCount
    }
    is(State.bitWidth) {
      outputByte := blockReg.bitWidth
    }
    is(State.anchor) {
      outputByte := (blockReg.base >> (anchorIndexReg << 3))(7, 0)
      finalRecordByte := finalAnchorByte && blockReg.bitWidth === 0.U
    }
    is(State.payload) {
      outputByte := (blockReg.payload >> (payloadIndexReg << 3))(7, 0)
      finalRecordByte := finalPayloadByte
    }
  }

  io.in.ready := stateReg === State.idle
  io.out.valid := stateReg =/= State.idle
  io.out.bits.data := outputByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    val expectedBits = io.in.bits.tag.itemCount * io.in.bits.bitWidth
    val expectedBytes = (expectedBits + 7.U) >> 3
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockDeltaPackBlockSerializer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= codeBits.U,
      "BlockDeltaPackBlockSerializer: width exceeds the delta code")
    assert(io.in.bits.nBits === expectedBits &&
      io.in.bits.nBytes === expectedBytes,
      "BlockDeltaPackBlockSerializer: payload counts are inconsistent")
    assert(!io.in.bits.base(codeBits - 1, sampleBits).orR,
      "BlockDeltaPackBlockSerializer: anchor has bits above element width")
    blockReg := io.in.bits
    anchorIndexReg := 0.U
    payloadIndexReg := 0.U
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
          when(blockReg.bitWidth === 0.U) {
            stateReg := State.idle
          }.otherwise {
            payloadIndexReg := 0.U
            stateReg := State.payload
          }
        }.otherwise {
          anchorIndexReg := anchorIndexReg + 1.U
        }
      }
      is(State.payload) {
        when(finalPayloadByte) {
          payloadIndexReg := 0.U
          stateReg := State.idle
        }.otherwise {
          payloadIndexReg := payloadIndexReg + 1.U
        }
      }
    }
  }
}

/** Validating inverse of [[BlockDeltaPackBlockSerializer]]. */
class BlockDeltaPackBlockParser(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val omitAnchorLane: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val codeBits = sampleBits + 1
  private val sampleBytes = sampleBits / 8
  private val maxPayloadBits = maxBlockSize * codeBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val countBits = log2Ceil(maxBlockSize + 1)
  private val widthBits = log2Ceil(codeBits + 1)
  private val anchorIndexBits = math.max(1, log2Ceil(sampleBytes))
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes + 1))

  object State extends ChiselEnum {
    val idle, count, bitWidth, anchor, clearPayload, payload, finalizeBlock,
      waitOutput = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockDeltaPackParseConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new PackedBlock(maxBlockSize, codeBits))
    val error = Valid(StreamStatus())
  })

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val blockSizeReg = RegInit(0.U(countBits.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val countReg = RegInit(0.U(countBits.W))
  val widthReg = RegInit(0.U(widthBits.W))
  val anchorReg = RegInit(0.U(sampleBits.W))
  val anchorIndexReg = RegInit(0.U(anchorIndexBits.W))
  val expectedBitsReg = RegInit(0.U(log2Ceil(maxPayloadBits + 1).W))
  val expectedBytesReg = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  val payloadReg = Reg(UInt(maxPayloadBits.W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))
  val lastBlockReg = RegInit(false.B)
  val outReg = Reg(new PackedBlock(maxBlockSize, codeBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedAnchor = anchorReg |
    ((byte.asUInt << (anchorIndexReg << 3))(sampleBits - 1, 0))
  val completedPayload = payloadReg |
    ((byte.asUInt << (payloadIndexReg << 3))(maxPayloadBits - 1, 0))
  val finalAnchorByte = anchorIndexReg === (sampleBytes - 1).U
  val finalPayloadByte = payloadIndexReg +& 1.U >= expectedBytesReg
  val recordEndsOnAnchor = stateReg === State.anchor && finalAnchorByte &&
    (widthReg === 0.U ||
      (if (omitAnchorLane) countReg === 1.U else false.B))
  val recordEndsOnPayload = stateReg === State.payload && finalPayloadByte
  val recordEnds = recordEndsOnAnchor || recordEndsOnPayload

  val badCount = stateReg === State.count &&
    (byte === 0.U || byte > blockSizeReg)
  val badWidth = stateReg === State.bitWidth && byte > codeBits.U
  val prematureEnd = io.in.bits.frameEnd && (
    stateReg === State.count || stateReg === State.bitWidth ||
      (stateReg === State.anchor && !recordEndsOnAnchor) ||
      (stateReg === State.payload && !recordEndsOnPayload)
  )
  val wrongNonFinalCount = recordEnds && !io.in.bits.frameEnd &&
    countReg =/= blockSizeReg
  val validLastPayloadBits = expectedBitsReg(2, 0)
  val badPayloadPadding = stateReg === State.payload && finalPayloadByte &&
    validLastPayloadBits =/= 0.U && (byte >> validLastPayloadBits).orR
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    badCount || badWidth || prematureEnd || wrongNonFinalCount ||
    badPayloadPadding
  val consuming = stateReg === State.count || stateReg === State.bitWidth ||
    stateReg === State.anchor || stateReg === State.payload

  io.cfg.ready := !configuredReg && stateReg === State.idle && !outValidReg
  io.in.ready := configuredReg && !outValidReg && consuming
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    assert(io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U,
      "BlockDeltaPackBlockParser: blockSize is outside the bounded implementation")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    blockSizeReg := io.cfg.bits.blockSize
    blockIndexReg := 0.U
    stateReg := State.count
  }

  when(stateReg === State.clearPayload) {
    payloadReg := 0.U
    payloadIndexReg := 0.U
    stateReg := State.payload
  }

  when(stateReg === State.finalizeBlock) {
    outReg.tag.frameId := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount := countReg
    outReg.tag.lastBlock := lastBlockReg
    outReg.base := anchorReg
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
      stateReg := State.idle
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
      stateReg := State.count
    }
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      stateReg := State.idle
      countReg := 0.U
      widthReg := 0.U
      anchorReg := 0.U
      payloadIndexReg := 0.U
    }.otherwise {
      switch(stateReg) {
        is(State.count) {
          countReg := byte
          stateReg := State.bitWidth
        }
        is(State.bitWidth) {
          val boundedCount = countReg(countBits - 1, 0)
          val boundedWidth = byte(widthBits - 1, 0)
          val payloadCount = if (omitAnchorLane) boundedCount - 1.U else boundedCount
          val expectedBits = payloadCount * boundedWidth
          widthReg := boundedWidth
          expectedBitsReg := expectedBits
          expectedBytesReg := (expectedBits + 7.U) >> 3
          anchorReg := 0.U
          anchorIndexReg := 0.U
          stateReg := State.anchor
        }
        is(State.anchor) {
          anchorReg := completedAnchor
          when(finalAnchorByte) {
            anchorIndexReg := 0.U
            when(widthReg === 0.U ||
                (if (omitAnchorLane) countReg === 1.U else false.B)) {
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeBlock
            }.otherwise {
              stateReg := State.clearPayload
            }
          }.otherwise {
            anchorIndexReg := anchorIndexReg + 1.U
          }
        }
        is(State.payload) {
          payloadReg := completedPayload
          when(finalPayloadByte) {
            lastBlockReg := io.in.bits.frameEnd
            stateReg := State.finalizeBlock
          }.otherwise {
            payloadIndexReg := payloadIndexReg + 1.U
          }
        }
      }
    }
  }
}
