/*
 * ReMoZ | qsm | QuantizedSparseMapHeader
 *
 * Emits the exact 20-byte unsigned `QSM1` header.
 * - Definitions: QuantizedSparseMapHeaderSerializer, QuantizedSparseMapHeaderParser,
 *   EmitQuantizedSparseMapHeaderSerializer.
 */

package modularhwcomp.formats.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Emits the exact 20-byte unsigned `QSM1` header.
  *
  * Layout: magic (4), element bits (1), block size (1), zero flags (1), zero
  * reserved byte (1), absolute error bound (u32le), and source count (u64le).
  * Version one intentionally rejects signed input so the zero anchor and error
  * proof cannot be confused with two's-complement ordering.
  */
class QuantizedSparseMapHeaderSerializer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val formatMagic: String = "QSM1"
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4 && formatMagic.forall(_ <= 0x7f),
    "QSM header magic must contain exactly four ASCII characters")

  private val headerBytes = 20
  private val maximumError = (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new QuantizedSparseMapCodecConfig(maxBlockSize)))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
  })

  val busyReg = RegInit(false.B)
  val indexReg = RegInit(0.U(log2Ceil(headerBytes).W))
  val blockSizeReg = RegInit(0.U(8.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val sourceCountReg = RegInit(0.U(64.W))

  val bytes = Wire(Vec(headerBytes, UInt(8.W)))
  for (index <- 0 until 4) {
    bytes(index) := formatMagic.charAt(index).toInt.U
  }
  bytes(4) := sampleBits.U
  bytes(5) := blockSizeReg
  bytes(6) := 0.U
  bytes(7) := 0.U
  for (index <- 0 until 4) {
    bytes(8 + index) := errorBoundReg(8 * index + 7, 8 * index)
  }
  for (index <- 0 until 8) {
    bytes(12 + index) := sourceCountReg(8 * index + 7, 8 * index)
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
    assert(io.cfg.bits.frame.elementBits === sampleBits.U,
      "QSM1 header: configured element width differs from hardware width")
    assert(!io.cfg.bits.frame.signedData,
      "QSM1 header: version one supports unsigned samples only")
    assert(io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U,
      "QSM1 header: block size is outside the bounded implementation")
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "QSM1 header: absolute error bound is outside the unsigned domain")
    busyReg := true.B
    indexReg := 0.U
    blockSizeReg := io.cfg.bits.blockSize
    errorBoundReg := io.cfg.bits.errorBound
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

/** Strict validating inverse of [[QuantizedSparseMapHeaderSerializer]]. */
class QuantizedSparseMapHeaderParser(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val formatMagic: String = "QSM1"
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(formatMagic.length == 4 && formatMagic.forall(_ <= 0x7f),
    "QSM header magic must contain exactly four ASCII characters")

  private val headerBytes = 20
  private val maximumError = (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new QuantizedSparseMapDecodedHeader(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val indexReg = RegInit(0.U(log2Ceil(headerBytes).W))
  val blockSizeReg = RegInit(0.U(8.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val sourceCountReg = RegInit(0.U(64.W))
  val outReg = Reg(new QuantizedSparseMapDecodedHeader(maxBlockSize))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedErrorBound = errorBoundReg | (byte.asUInt << 24)
  val completedSourceCount = sourceCountReg | (byte.asUInt << 56)
  val wrongMagic = (0 until 4).map { index =>
    indexReg === index.U && byte =/= formatMagic.charAt(index).toInt.U
  }.reduce(_ || _)
  val wrongFormat = indexReg === 4.U && byte =/= sampleBits.U
  val wrongBlockSize = indexReg === 5.U &&
    (byte === 0.U || byte > maxBlockSize.U)
  val wrongFlags = indexReg === 6.U && byte =/= 0.U
  val wrongReserved = indexReg === 7.U && byte =/= 0.U
  val wrongErrorBound = indexReg === 11.U &&
    (completedErrorBound === 0.U || completedErrorBound > maximumError)
  val wrongMarkersBeforeEnd = indexReg =/= 0.U && io.in.bits.frameStart ||
    indexReg =/= (headerBytes - 1).U && io.in.bits.frameEnd
  val wrongFirstMarker = indexReg === 0.U && !io.in.bits.frameStart
  val wrongFinalMarker = indexReg === (headerBytes - 1).U &&
    (io.in.bits.frameEnd =/= (completedSourceCount === 0.U))
  val malformed = io.in.bits.nBytes =/= 1.U || wrongMagic || wrongFormat ||
    wrongBlockSize || wrongFlags || wrongReserved || wrongErrorBound ||
    wrongMarkersBeforeEnd || wrongFirstMarker || wrongFinalMarker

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
    errorBoundReg := 0.U
    sourceCountReg := 0.U
  }

  when(io.in.fire) {
    when(malformed) {
      indexReg := 0.U
      blockSizeReg := 0.U
      errorBoundReg := 0.U
      sourceCountReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      switch(indexReg) {
        is(5.U) { blockSizeReg := byte }
        is(8.U) { errorBoundReg := byte }
        is(9.U) { errorBoundReg := errorBoundReg | (byte.asUInt << 8) }
        is(10.U) { errorBoundReg := errorBoundReg | (byte.asUInt << 16) }
        is(11.U) { errorBoundReg := completedErrorBound }
        is(12.U) { sourceCountReg := byte }
        is(13.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 8) }
        is(14.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 16) }
        is(15.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 24) }
        is(16.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 32) }
        is(17.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 40) }
        is(18.U) { sourceCountReg := sourceCountReg | (byte.asUInt << 48) }
        is(19.U) {
          sourceCountReg := completedSourceCount
          outReg.elementBits := sampleBits.U
          outReg.blockSize := blockSizeReg
          outReg.errorBound := errorBoundReg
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

object EmitQuantizedSparseMapHeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapHeaderSerializer(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/qsm_header_serializer")
  )
}

object EmitQuantizedSparseMapHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapHeaderParser(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/qsm_header_parser")
  )
}
