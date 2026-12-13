/*
 * ReMoZ | szx | SzxBlockParser
 *
 * - Inputs: cfg (SzxBlockParseConfig), in (ByteBeat).
 * - Outputs: out (PackedBlock), error (StreamStatus).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, PackedBlock, StreamStatus, SzxBlockParseConfig}

/**
  * Parses `SZx_simple_INT` constant and variable block records.
  *
  * Lengths use canonical bounded ULEB128, bases are 32-bit little-endian, and
  * payload bytes are accumulated in the same LSB-first order used by the
  * fixed-width packer. Malformed tags, lengths, widths, and premature frame
  * endings are rejected before a block is released.
  */
class SzxBlockParser(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxBlockParser supports the SZx integer widths 8, 16, and 32")
  require(maxBlockSize >= 1, "SzxBlockParser maxBlockSize must be positive")

  private val maxPayloadBits  = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val blockLengthWidth = math.max(1, log2Ceil(maxBlockSize + 1))
  private val bitWidthWidth = math.max(1, log2Ceil(sampleBits + 1))
  private val payloadIndexWidth = math.max(1, log2Ceil(maxPayloadBytes + 1))

  object State extends ChiselEnum {
    val idle, tag, length, base, clearPayload, bitWidth, payload,
      finalizeConstant, finalizePayload, waitOutput = Value
  }

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzxBlockParseConfig(maxBlockSize)))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new PackedBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  val stateReg          = RegInit(State.idle)
  val configuredReg     = RegInit(false.B)
  val frameIdReg        = RegInit(0.U(16.W))
  val blockSizeReg      = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val blockIndexReg     = RegInit(0.U(32.W))
  val tagReg            = RegInit(0.U(1.W))
  val lengthReg         = RegInit(0.U(32.W))
  val lengthShiftReg    = RegInit(0.U(6.W))
  val baseReg           = RegInit(0.U(32.W))
  val baseIndexReg      = RegInit(0.U(2.W))
  val bitWidthReg       = RegInit(0.U(6.W))
  val expectedBitsReg   = RegInit(0.U(log2Ceil(maxPayloadBits + 1).W))
  val expectedBytesReg  = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  // Every variable record clears this register before payload collection, so
  // reset initialization is unnecessary and would distribute reset across as
  // many as 2,048 payload bits in the selected 32-bit/64-value instance.
  val payloadReg        = Reg(UInt(maxPayloadBits.W))
  val lastBlockReg      = RegInit(false.B)
  val payloadIndexReg   = RegInit(0.U(payloadIndexWidth.W))
  val outReg            = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val outValidReg       = RegInit(false.B)
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  val byte          = io.in.bits.data(7, 0)
  val lengthPayload = byte(6, 0)
  val shiftedLength = (lengthPayload << lengthShiftReg)(31, 0)
  val nextLength    = lengthReg | shiftedLength
  val completedBase = baseReg | (byte.asUInt << 24)
  val finalBaseByte = baseIndexReg === 3.U
  val finalPayloadByte = payloadIndexReg === (expectedBytesReg - 1.U)
  val completedPayload = payloadReg |
    ((byte.asUInt << (payloadIndexReg << 3))(maxPayloadBits - 1, 0))

  val lengthOverflow = stateReg === State.length &&
    ((lengthShiftReg === 28.U && lengthPayload(6, 4).orR) ||
      (byte(7) && lengthShiftReg >= 28.U))
  val terminatingBadLength = stateReg === State.length && !byte(7) &&
    (nextLength === 0.U || nextLength > blockSizeReg ||
      (lengthShiftReg =/= 0.U && lengthPayload === 0.U))
  val badTag = stateReg === State.tag && byte =/= 0.U && byte =/= 1.U
  val badWidth = stateReg === State.bitWidth && (byte === 0.U || byte > sampleBits.U)
  val prematureEnd = io.in.bits.frameEnd && (
    stateReg === State.tag || stateReg === State.length ||
    (stateReg === State.base && (!finalBaseByte || tagReg === 1.U)) ||
    stateReg === State.bitWidth ||
    (stateReg === State.payload && !finalPayloadByte)
  )
  val badBase = if (sampleBits < 32) {
    stateReg === State.base && finalBaseByte && completedBase(31, sampleBits).orR
  } else {
    false.B
  }
  val finalRecordByte = (stateReg === State.base && finalBaseByte && tagReg === 0.U) ||
    (stateReg === State.payload && finalPayloadByte)
  val wrongNonFinalLength = finalRecordByte && !io.in.bits.frameEnd &&
    lengthReg =/= blockSizeReg
  val validLastPayloadBits = expectedBitsReg(2, 0)
  val badPayloadPadding = stateReg === State.payload && finalPayloadByte &&
    validLastPayloadBits =/= 0.U && (byte >> validLastPayloadBits).orR
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    badTag || lengthOverflow || terminatingBadLength || badWidth ||
    prematureEnd || badBase || wrongNonFinalLength || badPayloadPadding

  val consumingState = stateReg === State.tag || stateReg === State.length ||
    stateReg === State.base || stateReg === State.bitWidth ||
    stateReg === State.payload

  io.cfg.ready   := !configuredReg && stateReg === State.idle && !outValidReg
  io.in.ready    := configuredReg && !outValidReg && consumingState
  io.out.valid   := outValidReg
  io.out.bits    := outReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  // Wide payload and output registers are updated only in non-consuming
  // states. Incoming byte data therefore cannot drive their reset or enable
  // controls through malformed/final-record validation.
  when(stateReg === State.clearPayload) {
    payloadReg := 0.U
    stateReg := State.bitWidth
  }

  when(stateReg === State.finalizeConstant) {
    outReg.tag.frameId    := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount  := lengthReg
    outReg.tag.lastBlock  := lastBlockReg
    outReg.base           := baseReg(sampleBits - 1, 0)
    outReg.bitWidth       := 0.U
    outReg.nBits          := 0.U
    outReg.nBytes         := 0.U
    outReg.payload        := 0.U
    outValidReg           := true.B
    stateReg              := State.waitOutput
  }

  when(stateReg === State.finalizePayload) {
    outReg.tag.frameId    := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount  := lengthReg
    outReg.tag.lastBlock  := lastBlockReg
    outReg.base           := baseReg(sampleBits - 1, 0)
    outReg.bitWidth       := bitWidthReg
    outReg.nBits          := expectedBitsReg
    outReg.nBytes         := expectedBytesReg
    outReg.payload        := payloadReg
    outValidReg           := true.B
    stateReg              := State.waitOutput
  }

  when(io.cfg.fire) {
    configuredReg  := true.B
    frameIdReg     := io.cfg.bits.frameId
    blockSizeReg   := io.cfg.bits.blockSize
    blockIndexReg  := 0.U
    stateReg       := State.tag
    lengthReg      := 0.U
    lengthShiftReg := 0.U
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      stateReg      := State.idle
      blockIndexReg := 0.U
    }.otherwise {
      blockIndexReg  := blockIndexReg + 1.U
      lengthReg      := 0.U
      lengthShiftReg := 0.U
      stateReg       := State.tag
    }
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg  := false.B
      outValidReg     := false.B
      errorValidReg   := true.B
      errorBitsReg    := StreamStatus.MalformedStream
      stateReg        := State.idle
      lengthReg       := 0.U
      lengthShiftReg  := 0.U
      baseReg         := 0.U
    }.otherwise {
      switch(stateReg) {
        is(State.tag) {
          tagReg         := byte(0)
          lengthReg      := 0.U
          lengthShiftReg := 0.U
          stateReg       := State.length
        }
        is(State.length) {
          lengthReg := nextLength
          when(byte(7)) {
            lengthShiftReg := lengthShiftReg + 7.U
          }.otherwise {
            baseReg      := 0.U
            baseIndexReg := 0.U
            stateReg     := State.base
          }
        }
        is(State.base) {
          when(baseIndexReg === 0.U) {
            baseReg := byte
          }.otherwise {
            baseReg := baseReg | (byte.asUInt << (baseIndexReg << 3))
          }

          when(finalBaseByte) {
            baseIndexReg := 0.U
            when(tagReg === 0.U) {
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeConstant
            }.otherwise {
              stateReg := State.clearPayload
            }
          }.otherwise {
            baseIndexReg := baseIndexReg + 1.U
          }
        }
        is(State.bitWidth) {
          // The canonical length and width checks above prove these values fit
          // their elaborated bounds. Narrow them before multiplication so the
          // selected 64-by-32 parser maps a 7-by-6 product instead of carrying
          // a 32-bit ULEB accumulator through a DSP-backed timing path.
          val boundedLength = lengthReg(blockLengthWidth - 1, 0)
          val boundedWidth  = byte(bitWidthWidth - 1, 0)
          val expectedBits  = boundedLength * boundedWidth
          val expectedBytes = (expectedBits + 7.U) >> 3

          bitWidthReg      := byte
          expectedBitsReg  := expectedBits
          expectedBytesReg := expectedBytes
          payloadIndexReg  := 0.U
          stateReg         := State.payload
        }
        is(State.payload) {
          payloadReg := completedPayload
          when(finalPayloadByte) {
            lastBlockReg := io.in.bits.frameEnd
            stateReg := State.finalizePayload
          }.otherwise {
            payloadIndexReg := payloadIndexReg + 1.U
          }
        }
      }
    }
  }
}
