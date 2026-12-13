/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackHeader
 *
 * Validated metadata carried by the fixed 28-byte BFP1 header.
 * - Methods: valid, le16, le32.
 */

package modularhwcomp.formats.blockforbitpack

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Validated metadata carried by the fixed 28-byte BFP1 header. */
class BlockForBitpackHeader extends Bundle {
  val raw = Bool()
  val sampleBytes = UInt(3.W)
  val blockSize = UInt(8.W)
  val sampleCount = UInt(32.W)
  val blockCount = UInt(16.W)
  val leafCount = UInt(16.W)
  val treeBytes = UInt(16.W)
  val entropyBitCount = UInt(32.W)
  val payloadByteCount = UInt(32.W)
}

/**
  * Structural BFP1 header checks shared by the serializer and parser.
  *
  * Exact per-block payload length and padding depend on the width descriptors,
  * so the body parser completes those checks before releasing each block.
  */
private object BlockForBitpackHeaderChecks {
  def valid(
      header: BlockForBitpackHeader,
      sampleBits: Int,
      maxFrameSamples: Int,
      blockSize: Int
  ): Bool = {
    val sampleBytes = sampleBits / 8
    val sampleCount = header.sampleCount.pad(64)
    val blockCount = header.blockCount.pad(64)
    val expectedBlocks =
      (sampleCount + (blockSize - 1).U) >> log2Ceil(blockSize)
    val rawBytes = sampleCount * sampleBytes.U
    val descriptorBytes = blockCount * (sampleBytes + 1).U
    val rawValid =
      header.blockCount === 0.U &&
        header.leafCount === 0.U &&
        header.treeBytes === 0.U &&
        header.entropyBitCount === 0.U &&
        header.payloadByteCount.pad(64) === rawBytes
    val compressedValid =
      header.sampleCount =/= 0.U &&
        blockCount === expectedBlocks &&
        header.leafCount === 0.U &&
        header.treeBytes === 0.U &&
        header.entropyBitCount.pad(64) <= sampleCount * sampleBits.U &&
        header.payloadByteCount.pad(64) >= descriptorBytes &&
        header.payloadByteCount.pad(64) <= descriptorBytes + rawBytes

    header.sampleBytes === sampleBytes.U &&
      header.blockSize === blockSize.U &&
      header.sampleCount <= maxFrameSamples.U &&
      Mux(header.raw, rawValid, compressedValid)
  }
}

/** Emits one exact, independently framed 28-byte BFP1 header. */
class BlockForBitpackHeaderSerializer(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val blockSize: Int = 64,
    val validateInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(blockSize >= 1 && blockSize <= 255)
  require((blockSize & (blockSize - 1)) == 0,
    "BFP1 selected hardware requires a power-of-two block size")

  private val HeaderBytes = 28

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BlockForBitpackHeader))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val headerReg = Reg(new BlockForBitpackHeader)
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val activeReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val incomingValid = if (validateInput) {
    BlockForBitpackHeaderChecks.valid(
      io.in.bits, sampleBits, maxFrameSamples, blockSize)
  } else {
    true.B
  }

  val bytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  bytes(0) := 'B'.U
  bytes(1) := 'F'.U
  bytes(2) := 'P'.U
  bytes(3) := '1'.U
  bytes(4) := Cat(0.U(7.W), headerReg.raw)
  bytes(5) := headerReg.sampleBytes
  bytes(6) := headerReg.blockSize
  bytes(7) := 0.U
  for (index <- 0 until 4) {
    bytes(8 + index) :=
      (headerReg.sampleCount >> (8 * index))(7, 0)
  }
  for (index <- 0 until 2) {
    bytes(12 + index) :=
      (headerReg.blockCount >> (8 * index))(7, 0)
    bytes(14 + index) :=
      (headerReg.leafCount >> (8 * index))(7, 0)
    bytes(16 + index) :=
      (headerReg.treeBytes >> (8 * index))(7, 0)
  }
  bytes(18) := 0.U
  bytes(19) := 0.U
  for (index <- 0 until 4) {
    bytes(20 + index) :=
      (headerReg.entropyBitCount >> (8 * index))(7, 0)
    bytes(24 + index) :=
      (headerReg.payloadByteCount >> (8 * index))(7, 0)
  }

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data := bytes(byteIndexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := byteIndexReg === (HeaderBytes - 1).U
  io.done := io.out.fire && io.out.bits.frameEnd
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig
  errorValidReg := false.B

  when(io.in.fire) {
    when(incomingValid) {
      headerReg := io.in.bits
      byteIndexReg := 0.U
      activeReg := true.B
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(io.out.fire) {
    when(io.out.bits.frameEnd) {
      byteIndexReg := 0.U
      activeReg := false.B
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses and structurally validates one exact scalar-byte BFP1 header.
  *
  * The parser rejects wrong magic, flags, width, fixed block size, reserved
  * bytes, frame bounds, and impossible raw/compressed section sizes. It emits
  * no metadata until validation completes and recovers to byte zero on error.
  */
class BlockForBitpackHeaderParser(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val blockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(blockSize >= 1 && blockSize <= 255)
  require((blockSize & (blockSize - 1)) == 0,
    "BFP1 selected hardware requires a power-of-two block size")

  private val HeaderBytes = 28

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new BlockForBitpackHeader)
    val error = Valid(StreamStatus())
  })

  val bytesReg = RegInit(VecInit(Seq.fill(HeaderBytes)(0.U(8.W))))
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val parsedReg = Reg(new BlockForBitpackHeader)
  val fixedFieldsReg = RegInit(false.B)
  val validationPendingReg = RegInit(false.B)
  val outReg = Reg(new BlockForBitpackHeader)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val currentBytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  for (index <- 0 until HeaderBytes) {
    currentBytes(index) := Mux(
      byteIndexReg === index.U, io.in.bits.data(7, 0), bytesReg(index))
  }

  def le16(offset: Int): UInt =
    Cat(currentBytes(offset + 1), currentBytes(offset))
  def le32(offset: Int): UInt = Cat(
    currentBytes(offset + 3), currentBytes(offset + 2),
    currentBytes(offset + 1), currentBytes(offset)
  )

  val parsed = Wire(new BlockForBitpackHeader)
  parsed.raw := currentBytes(4)(0)
  parsed.sampleBytes := currentBytes(5)(2, 0)
  parsed.blockSize := currentBytes(6)
  parsed.sampleCount := le32(8)
  parsed.blockCount := le16(12)
  parsed.leafCount := le16(14)
  parsed.treeBytes := le16(16)
  parsed.entropyBitCount := le32(20)
  parsed.payloadByteCount := le32(24)

  val fixedFields =
    currentBytes(0) === 'B'.U && currentBytes(1) === 'F'.U &&
      currentBytes(2) === 'P'.U && currentBytes(3) === '1'.U &&
      !currentBytes(4)(7, 1).orR &&
      currentBytes(5) === (sampleBits / 8).U &&
      currentBytes(6) === blockSize.U &&
      currentBytes(7) === 0.U &&
      currentBytes(18) === 0.U && currentBytes(19) === 0.U

  val expectedStart = byteIndexReg === 0.U
  val expectedEnd = byteIndexReg === (HeaderBytes - 1).U
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd

  io.in.ready := !outValidReg && !validationPendingReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(markerMalformed) {
      byteIndexReg := 0.U
      validationPendingReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      bytesReg(byteIndexReg) := io.in.bits.data(7, 0)
      when(expectedEnd) {
        parsedReg := parsed
        fixedFieldsReg := fixedFields
        validationPendingReg := true.B
        byteIndexReg := 0.U
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }

  when(validationPendingReg) {
    validationPendingReg := false.B
    when(fixedFieldsReg && BlockForBitpackHeaderChecks.valid(
        parsedReg, sampleBits, maxFrameSamples, blockSize)) {
      outReg := parsedReg
      outValidReg := true.B
    }.otherwise {
      outValidReg := false.B
      errorValidReg := true.B
    }
  }
}

object EmitBlockForBitpackHeaderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockForBitpackHeaderParser(16, 4096, 64),
    Array("--target-dir", "build/block_for_bitpack_header_uint16")
  )
}
