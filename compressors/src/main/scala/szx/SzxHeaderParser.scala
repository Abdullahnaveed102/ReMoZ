/*
 * ReMoZ | szx | SzxHeaderParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (SzxDecodedHeader), error (StreamStatus).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus, SzxDecodedHeader}

/**
  * Parses and validates the fixed `SZx_simple_INT` header one byte at a time.
  *
  * All nonzero 32-bit quantization steps are supported. Unsupported format
  * fields and malformed framing are reported before any block is read.
  */
class SzxHeaderParser(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits),
    "SzxHeaderParser supports the SZx integer widths 8, 16, and 32")
  require(maxBlockSize >= 1, "SzxHeaderParser maxBlockSize must be positive")

  private val headerBytes = 25

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new SzxDecodedHeader(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val indexReg       = RegInit(0.U(log2Ceil(headerBytes).W))
  val stepReg        = RegInit(0.U(32.W))
  val blockSizeReg   = RegInit(0.U(64.W))
  val sourceCountReg = RegInit(0.U(64.W))
  val outReg         = Reg(new SzxDecodedHeader(maxBlockSize))
  val outValidReg    = RegInit(false.B)
  val errorValidReg  = RegInit(false.B)
  val errorBitsReg   = RegInit(StreamStatus.Success)

  val byte          = io.in.bits.data(7, 0)
  val completedStep = stepReg | (byte << 24)
  val completedBlockSize = blockSizeReg | (byte.asUInt << 56)
  val completedSourceCount = sourceCountReg | (byte.asUInt << 56)

  val wrongMagic = (indexReg === 0.U && byte =/= 'Z'.U) ||
    (indexReg === 1.U && byte =/= 'X'.U) ||
    (indexReg === 2.U && byte =/= 'I'.U) ||
    (indexReg === 3.U && byte =/= '1'.U)
  val wrongFormat = indexReg === 4.U && byte =/= sampleBits.U
  val wrongStep = indexReg === 8.U && completedStep === 0.U
  val wrongBlockSize = indexReg === 16.U &&
    (completedBlockSize === 0.U || completedBlockSize > maxBlockSize.U)
  val wrongMarkersBeforeEnd = indexReg =/= 0.U && io.in.bits.frameStart ||
    indexReg =/= (headerBytes - 1).U && io.in.bits.frameEnd
  val wrongFirstMarker = indexReg === 0.U && !io.in.bits.frameStart
  val wrongFinalMarker = indexReg === (headerBytes - 1).U &&
    (io.in.bits.frameEnd =/= (completedSourceCount === 0.U))

  val malformed = wrongMagic || wrongFormat || wrongStep || wrongBlockSize ||
    wrongMarkersBeforeEnd || wrongFirstMarker || wrongFinalMarker ||
    io.in.bits.nBytes =/= 1.U

  io.in.ready   := !outValidReg
  io.out.valid  := outValidReg
  io.out.bits   := outReg
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg    := false.B
    indexReg       := 0.U
    stepReg        := 0.U
    blockSizeReg   := 0.U
    sourceCountReg := 0.U
  }

  when(io.in.fire) {
    when(malformed) {
      indexReg       := 0.U
      stepReg        := 0.U
      blockSizeReg   := 0.U
      sourceCountReg := 0.U
      outValidReg    := false.B
      errorValidReg  := true.B
      errorBitsReg   := StreamStatus.MalformedStream
    }.otherwise {
      switch(indexReg) {
        is(5.U) { stepReg := byte }
        is(6.U) { stepReg := stepReg | (byte << 8) }
        is(7.U) { stepReg := stepReg | (byte << 16) }
        is(8.U) { stepReg := completedStep }

        is(9.U)  { blockSizeReg := byte }
        is(10.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 8) }
        is(11.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 16) }
        is(12.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 24) }
        is(13.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 32) }
        is(14.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 40) }
        is(15.U) { blockSizeReg := blockSizeReg | (byte.asUInt << 48) }
        is(16.U) { blockSizeReg := completedBlockSize }

        is(17.U) { sourceCountReg := byte }
        is(18.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 8) }
        is(19.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 16) }
        is(20.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 24) }
        is(21.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 32) }
        is(22.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 40) }
        is(23.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 48) }
        is(24.U) {
          sourceCountReg          := completedSourceCount
          outReg.elementBits      := sampleBits.U
          outReg.quantStep        := stepReg
          outReg.blockSize        := blockSizeReg
          outReg.sourceItemCount  := completedSourceCount
          outValidReg             := true.B
        }
      }

      when(indexReg =/= (headerBytes - 1).U) {
        indexReg := indexReg + 1.U
      }
    }
  }
}
