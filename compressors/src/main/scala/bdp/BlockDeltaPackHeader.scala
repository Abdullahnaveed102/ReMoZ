/*
 * ReMoZ | bdp | BlockDeltaPackHeader
 *
 * Emits a compact self-describing block-delta frame header.
 * - Definitions: BlockDeltaPackHeaderSerializer, BlockDeltaPackHeaderParser.
 */

package modularhwcomp.formats.blockdeltapack

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Emits a compact self-describing block-delta frame header.
  *
  * Layout: magic (4), element bits (1), block size (1), flags (1), reserved
  * zero (1), and source item count (u64le). Flag bit zero is signedness.
  */
class BlockDeltaPackHeaderSerializer(
    val maxBlockSize: Int = 64,
    val formatMagic: String = "BDP1"
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4 && formatMagic.forall(_.toInt < 128))

  private val headerBytes = 16

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockDeltaPackCodecConfig(maxBlockSize)))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
  })

  val busyReg = RegInit(false.B)
  val indexReg = RegInit(0.U(log2Ceil(headerBytes).W))
  val elementBitsReg = RegInit(0.U(7.W))
  val blockSizeReg = RegInit(0.U(8.W))
  val signedReg = RegInit(false.B)
  val sourceCountReg = RegInit(0.U(64.W))

  val bytes = Wire(Vec(headerBytes, UInt(8.W)))
  bytes(0) := formatMagic(0).U
  bytes(1) := formatMagic(1).U
  bytes(2) := formatMagic(2).U
  bytes(3) := formatMagic(3).U
  bytes(4) := elementBitsReg
  bytes(5) := blockSizeReg
  bytes(6) := signedReg.asUInt
  bytes(7) := 0.U
  for (index <- 0 until 8) {
    bytes(8 + index) := sourceCountReg(8 * index + 7, 8 * index)
  }

  io.cfg.ready := !busyReg
  io.out.valid := busyReg
  io.out.bits.data := bytes(indexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd := sourceCountReg === 0.U &&
    indexReg === (headerBytes - 1).U
  io.done := io.out.fire && indexReg === (headerBytes - 1).U

  when(io.cfg.fire) {
    busyReg := true.B
    indexReg := 0.U
    elementBitsReg := io.cfg.bits.frame.elementBits
    blockSizeReg := io.cfg.bits.blockSize
    signedReg := io.cfg.bits.frame.signedData
    sourceCountReg := io.cfg.bits.frame.sourceItemCount
  }

  when(io.out.fire) {
    when(indexReg === (headerBytes - 1).U) {
      busyReg := false.B
      indexReg := 0.U
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

/** Validates and recovers one scalar-byte block-delta header. */
class BlockDeltaPackHeaderParser(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val formatMagic: String = "BDP1"
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4 && formatMagic.forall(_.toInt < 128))

  private val headerBytes = 16

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new BlockDeltaPackDecodedHeader(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val indexReg = RegInit(0.U(log2Ceil(headerBytes).W))
  val blockSizeReg = RegInit(0.U(8.W))
  val signedReg = RegInit(false.B)
  val sourceCountReg = RegInit(0.U(64.W))
  val outReg = Reg(new BlockDeltaPackDecodedHeader(maxBlockSize))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedSourceCount = sourceCountReg | (byte.asUInt << 56)
  val wrongMagic = (indexReg === 0.U && byte =/= formatMagic(0).U) ||
    (indexReg === 1.U && byte =/= formatMagic(1).U) ||
    (indexReg === 2.U && byte =/= formatMagic(2).U) ||
    (indexReg === 3.U && byte =/= formatMagic(3).U)
  val wrongFormat = indexReg === 4.U && byte =/= sampleBits.U
  val wrongBlockSize = indexReg === 5.U &&
    (byte === 0.U || byte > maxBlockSize.U)
  val wrongFlags = indexReg === 6.U && byte(7, 1).orR
  val wrongReserved = indexReg === 7.U && byte =/= 0.U
  val wrongMarkersBeforeEnd = indexReg =/= 0.U && io.in.bits.frameStart ||
    indexReg =/= (headerBytes - 1).U && io.in.bits.frameEnd
  val wrongFirstMarker = indexReg === 0.U && !io.in.bits.frameStart
  val wrongFinalMarker = indexReg === (headerBytes - 1).U &&
    (io.in.bits.frameEnd =/= (completedSourceCount === 0.U))
  val malformed = io.in.bits.nBytes =/= 1.U || wrongMagic || wrongFormat ||
    wrongBlockSize || wrongFlags || wrongReserved || wrongMarkersBeforeEnd ||
    wrongFirstMarker || wrongFinalMarker

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
    indexReg := 0.U
    blockSizeReg := 0.U
    signedReg := false.B
    sourceCountReg := 0.U
  }

  when(io.in.fire) {
    when(malformed) {
      indexReg := 0.U
      blockSizeReg := 0.U
      signedReg := false.B
      sourceCountReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      switch(indexReg) {
        is(5.U) { blockSizeReg := byte }
        is(6.U) { signedReg := byte(0) }
        is(8.U) { sourceCountReg := byte }
        is(9.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 8) }
        is(10.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 16) }
        is(11.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 24) }
        is(12.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 32) }
        is(13.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 40) }
        is(14.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 48) }
        is(15.U) {
          sourceCountReg := completedSourceCount
          outReg.elementBits := sampleBits.U
          outReg.signedData := signedReg
          outReg.blockSize := blockSizeReg
          outReg.sourceItemCount := completedSourceCount
          outValidReg := true.B
        }
      }
      when(indexReg =/= (headerBytes - 1).U) {
        indexReg := indexReg + 1.U
      }
    }
  }
}
