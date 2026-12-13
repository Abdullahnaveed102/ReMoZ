/*
 * ReMoZ | boh | BlockOffsetHuffmanHeader
 *
 * Validated metadata carried by the fixed 28-byte `BOH1` frame header.
 * - Methods: valid, le16, le32.
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Validated metadata carried by the fixed 28-byte `BOH1` frame header.
  *
  * The record deliberately retains byte/count fields exactly as serialized.
  * A later payload router can therefore select raw or compressed processing
  * without reinterpreting the on-wire contract.
  */
class BlockOffsetHuffmanHeader extends Bundle {
  val raw = Bool()
  val signedData = Bool()
  val sampleBytes = UInt(3.W)
  val blockSize = UInt(8.W)
  val sampleCount = UInt(32.W)
  val blockCount = UInt(16.W)
  val leafCount = UInt(16.W)
  val treeBytes = UInt(16.W)
  val entropyBitCount = UInt(32.W)
  val payloadByteCount = UInt(32.W)
}

/** Shared BOH1 header arithmetic and validation. */
private object BlockOffsetHuffmanHeaderChecks {
  def valid(
      header: BlockOffsetHuffmanHeader,
      maxFrameSamples: Int,
      maxBlockSize: Int,
      maxLeaves: Int,
      maxCodeBits: Int
  ): Bool = {
    val sampleBytesValid =
      header.sampleBytes === 1.U || header.sampleBytes === 2.U ||
        header.sampleBytes === 4.U
    val blockSizeValid =
      header.blockSize =/= 0.U && header.blockSize <= maxBlockSize.U
    val sampleCountValid = header.sampleCount <= maxFrameSamples.U

    val sampleCountWide = header.sampleCount.pad(64)
    val sampleBytesWide = header.sampleBytes.pad(64)
    val blockSizeWide = header.blockSize.pad(64)
    val blockCountWide = header.blockCount.pad(64)
    val leafCountWide = header.leafCount.pad(64)
    val expectedRawBytes = sampleCountWide * sampleBytesWide
    // Exact ceil(sampleCount / blockSize) without a runtime divider.
    val blockCountValid =
      header.blockCount =/= 0.U &&
        (blockCountWide - 1.U) * blockSizeWide < sampleCountWide &&
        blockCountWide * blockSizeWide >= sampleCountWide
    val expectedNodes = (leafCountWide << 1) - 1.U
    val expectedTreeBytes =
      expectedNodes + leafCountWide * sampleBytesWide
    val expectedEntropyBytes =
      (header.entropyBitCount.pad(64) + 7.U) >> 3
    val expectedCompressedBytes =
      blockCountWide * sampleBytesWide + expectedTreeBytes +
        expectedEntropyBytes
    val maxEntropyBits = sampleCountWide * maxCodeBits.U

    val rawValid =
      header.blockCount === 0.U && header.leafCount === 0.U &&
        header.treeBytes === 0.U && header.entropyBitCount === 0.U &&
        header.payloadByteCount.pad(64) === expectedRawBytes
    val compressedValid =
      header.sampleCount =/= 0.U && blockCountValid &&
        header.leafCount =/= 0.U && header.leafCount <= maxLeaves.U &&
        header.treeBytes.pad(64) === expectedTreeBytes &&
        header.entropyBitCount.pad(64) >= sampleCountWide &&
        header.entropyBitCount.pad(64) <= maxEntropyBits &&
        header.payloadByteCount.pad(64) === expectedCompressedBytes

    sampleBytesValid && blockSizeValid && sampleCountValid &&
      Mux(header.raw, rawValid, compressedValid)
  }
}

/** Emits one exact, independently framed 28-byte `BOH1` header. */
class BlockOffsetHuffmanHeaderSerializer(
    val maxFrameSamples: Int = 4096,
    val maxBlockSize: Int = 64,
    val maxLeaves: Int = 128,
    val maxCodeBits: Int = 32,
    val validateInput: Boolean = true
) extends Module {
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)

  private val HeaderBytes = 28

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BlockOffsetHuffmanHeader))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val headerReg = Reg(new BlockOffsetHuffmanHeader)
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val activeReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val incomingValid = if (validateInput) {
    BlockOffsetHuffmanHeaderChecks.valid(
      io.in.bits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits
    )
  } else {
    true.B
  }

  val bytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  bytes(0) := 'B'.U
  bytes(1) := 'O'.U
  bytes(2) := 'H'.U
  bytes(3) := '1'.U
  bytes(4) := Cat(0.U(6.W), headerReg.signedData, headerReg.raw)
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
      activeReg := false.B
      byteIndexReg := 0.U
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses and validates one exact scalar-byte `BOH1` header.
  *
  * No metadata is published until magic, flags, reserved bytes, bounds, raw
  * invariants, and compressed section arithmetic all agree. After an error the
  * parser returns directly to the first-byte state for clean frame recovery.
  */
class BlockOffsetHuffmanHeaderParser(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxBlockSize: Int = 64,
    val maxLeaves: Int = 128,
    val maxCodeBits: Int = 32
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)

  private val HeaderBytes = 28

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new BlockOffsetHuffmanHeader)
    val error = Valid(StreamStatus())
  })

  val bytesReg = RegInit(VecInit(Seq.fill(HeaderBytes)(0.U(8.W))))
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val outReg = Reg(new BlockOffsetHuffmanHeader)
  val validationHeaderReg = Reg(new BlockOffsetHuffmanHeader)
  val validationFixedFieldsReg = RegInit(false.B)
  val validationExpectedRawBytesReg = RegInit(0.U(64.W))
  val validationBlockSpanReg = RegInit(0.U(64.W))
  val validationExpectedTreeBytesReg = RegInit(0.U(64.W))
  val validationBlockBaseBytesReg = RegInit(0.U(64.W))
  val validationMaxEntropyBitsReg = RegInit(0.U(64.W))
  val validationPendingReg = RegInit(false.B)
  val validationDecisionPendingReg = RegInit(false.B)
  val validationDecisionValidReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val currentBytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  for (index <- 0 until HeaderBytes) {
    currentBytes(index) := Mux(byteIndexReg === index.U,
      io.in.bits.data(7, 0), bytesReg(index))
  }

  def le16(offset: Int): UInt =
    Cat(currentBytes(offset + 1), currentBytes(offset))
  def le32(offset: Int): UInt = Cat(
    currentBytes(offset + 3), currentBytes(offset + 2),
    currentBytes(offset + 1), currentBytes(offset)
  )

  val parsedHeader = Wire(new BlockOffsetHuffmanHeader)
  parsedHeader.raw := currentBytes(4)(0)
  parsedHeader.signedData := currentBytes(4)(1)
  parsedHeader.sampleBytes := currentBytes(5)(2, 0)
  parsedHeader.blockSize := currentBytes(6)
  parsedHeader.sampleCount := le32(8)
  parsedHeader.blockCount := le16(12)
  parsedHeader.leafCount := le16(14)
  parsedHeader.treeBytes := le16(16)
  parsedHeader.entropyBitCount := le32(20)
  parsedHeader.payloadByteCount := le32(24)

  val fixedFieldsValid =
    currentBytes(0) === 'B'.U && currentBytes(1) === 'O'.U &&
      currentBytes(2) === 'H'.U && currentBytes(3) === '1'.U &&
      !currentBytes(4)(7, 2).orR &&
      currentBytes(5) === (sampleBits / 8).U &&
      currentBytes(7) === 0.U && currentBytes(18) === 0.U &&
      currentBytes(19) === 0.U

  // The final-byte edge captures independent products. The following cycle
  // performs only comparisons and additions, removing a two-DSP cascade from
  // the parser's byte-register enable path without weakening validation.
  val validatedBlockSize = validationHeaderReg.blockSize.pad(64)
  val validatedSampleCount = validationHeaderReg.sampleCount.pad(64)
  val validatedEntropyBytes =
    (validationHeaderReg.entropyBitCount.pad(64) + 7.U) >> 3
  val validatedPriorBlockSpan =
    validationBlockSpanReg - validatedBlockSize
  val validatedBlockCount =
    validationHeaderReg.blockCount =/= 0.U &&
      validatedPriorBlockSpan < validatedSampleCount &&
      validationBlockSpanReg >= validatedSampleCount
  val validatedCompressedBytes =
    validationBlockBaseBytesReg + validationExpectedTreeBytesReg +
      validatedEntropyBytes
  val validatedRaw =
    validationHeaderReg.blockCount === 0.U &&
      validationHeaderReg.leafCount === 0.U &&
      validationHeaderReg.treeBytes === 0.U &&
      validationHeaderReg.entropyBitCount === 0.U &&
      validationHeaderReg.payloadByteCount.pad(64) ===
        validationExpectedRawBytesReg
  val validatedCompressed =
    validationHeaderReg.sampleCount =/= 0.U && validatedBlockCount &&
      validationHeaderReg.leafCount =/= 0.U &&
      validationHeaderReg.leafCount <= maxLeaves.U &&
      validationHeaderReg.treeBytes.pad(64) ===
        validationExpectedTreeBytesReg &&
      validationHeaderReg.entropyBitCount.pad(64) >= validatedSampleCount &&
      validationHeaderReg.entropyBitCount.pad(64) <=
        validationMaxEntropyBitsReg &&
      validationHeaderReg.payloadByteCount.pad(64) ===
        validatedCompressedBytes
  val completedHeaderValid =
    validationFixedFieldsReg &&
      validationHeaderReg.sampleBytes === (sampleBits / 8).U &&
      validationHeaderReg.blockSize =/= 0.U &&
      validationHeaderReg.blockSize <= maxBlockSize.U &&
      validationHeaderReg.sampleCount <= maxFrameSamples.U &&
      Mux(validationHeaderReg.raw, validatedRaw, validatedCompressed)

  val expectedStart = byteIndexReg === 0.U
  val expectedEnd = byteIndexReg === (HeaderBytes - 1).U
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd

  io.in.ready :=
    !outValidReg && !validationPendingReg && !validationDecisionPendingReg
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
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      bytesReg(byteIndexReg) := io.in.bits.data(7, 0)
      when(expectedEnd) {
        val sampleCountWide = parsedHeader.sampleCount.pad(64)
        val sampleBytesWide = parsedHeader.sampleBytes.pad(64)
        val blockCountWide = parsedHeader.blockCount.pad(64)
        val blockSizeWide = parsedHeader.blockSize.pad(64)
        val leafCountWide = parsedHeader.leafCount.pad(64)

        validationHeaderReg := parsedHeader
        validationFixedFieldsReg := fixedFieldsValid
        validationExpectedRawBytesReg :=
          sampleCountWide * sampleBytesWide
        validationBlockSpanReg := blockCountWide * blockSizeWide
        validationExpectedTreeBytesReg :=
          ((leafCountWide << 1) - 1.U) +
            leafCountWide * sampleBytesWide
        validationBlockBaseBytesReg :=
          blockCountWide * sampleBytesWide
        validationMaxEntropyBitsReg :=
          sampleCountWide * maxCodeBits.U
        validationPendingReg := true.B
        byteIndexReg := 0.U
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }

  // Register the complete arithmetic/validation decision before it fans out
  // to every output-record enable. This preserves all checks while making the
  // header publication cycle a short registered decision.
  when(validationPendingReg) {
    validationPendingReg := false.B
    validationDecisionValidReg := completedHeaderValid
    validationDecisionPendingReg := true.B
  }

  when(validationDecisionPendingReg) {
    validationDecisionPendingReg := false.B
    when(validationDecisionValidReg) {
      outReg := validationHeaderReg
      outValidReg := true.B
    }.otherwise {
      outValidReg := false.B
      errorValidReg := true.B
    }
  }
}

