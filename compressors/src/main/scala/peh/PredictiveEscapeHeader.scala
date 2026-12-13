/*
 * ReMoZ | peh | PredictiveEscapeHeader
 *
 * Shared PEH1 header arithmetic and mode-specific section validation.
 * - Methods: valid, le16, le32.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared PEH1 header arithmetic and mode-specific section validation. */
private object PredictiveEscapeHeaderChecks {
  def valid(
      header: PredictiveEscapeHeader,
      sampleBits: Int,
      signedData: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Bool = {
    val maxError =
      if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
      else (BigInt(1) << sampleBits) - 1

    val sampleCount = header.sampleCount.pad(64)
    val sampleBytes = header.sampleBytes.pad(64)
    val sideCount = header.sideCount.pad(64)
    val leafCount = header.leafCount.pad(64)
    val entropyBits = header.entropyBitCount.pad(64)

    val rawBytes = sampleCount * sampleBytes
    val fixedDenseBytes = (sampleCount * 7.U + 7.U) >> 3
    val sideBytes = sideCount * sampleBytes
    val fixedBytes = fixedDenseBytes + sideBytes
    val expectedTreeBytes = leafCount * 3.U - 1.U
    val entropyBytes = (entropyBits + 7.U) >> 3
    val huffmanBytes = expectedTreeBytes + entropyBytes + sideBytes
    val maxEntropyBits = sampleCount * maxCodeBits.U

    val commonValid =
      header.mode <= PredictiveEscapeMode.huffman &&
        header.signedData === signedData.B &&
        header.sampleBytes === (sampleBits / 8).U &&
        header.sampleCount =/= 0.U &&
        header.sampleCount <= maxFrameSamples.U &&
        header.errorBound =/= 0.U &&
        header.errorBound <= maxError.U(32.W) &&
        header.restartInterval =/= 0.U &&
        header.restartInterval <= header.sampleCount &&
        header.sideCount <= header.sampleCount

    val rawValid =
      header.sideCount === 0.U && header.leafCount === 0.U &&
        header.treeBytes === 0.U && header.entropyBitCount === 0.U &&
        header.payloadByteCount.pad(64) === rawBytes
    val fixedValid =
      header.leafCount === 0.U && header.treeBytes === 0.U &&
        header.entropyBitCount === 0.U &&
        header.payloadByteCount.pad(64) === fixedBytes
    val huffmanValid =
      header.leafCount =/= 0.U &&
        header.leafCount <= maxCodeEntries.U &&
        header.leafCount.pad(64) <= sampleCount &&
        header.treeBytes.pad(64) === expectedTreeBytes &&
        entropyBits >= sampleCount && entropyBits <= maxEntropyBits &&
        header.payloadByteCount.pad(64) === huffmanBytes

    commonValid && MuxLookup(
      header.mode,
      false.B,
      Seq(
        PredictiveEscapeMode.raw -> rawValid,
        PredictiveEscapeMode.fixed -> fixedValid,
        PredictiveEscapeMode.huffman -> huffmanValid
      )
    )
  }
}

/**
  * Emits one exact, independently framed 40-byte `PEH1` header.
  *
  * Multi-byte integers are little-endian. Byte four carries mode in bits 1:0
  * and signedness in bit 2; byte six is format version one. Bytes 7 and 10:11
  * are reserved zero. The remaining fields describe the selected payload only,
  * so raw, fixed-width, and Huffman readers can reject inconsistent lengths
  * before accepting any payload byte.
  */
class PredictiveEscapeHeaderSerializer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val validateInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeEntries <= maxFrameSamples)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val HeaderBytes = 40

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new PredictiveEscapeHeader))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val headerReg = Reg(new PredictiveEscapeHeader)
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val activeReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val incomingValid = if (validateInput) {
    PredictiveEscapeHeaderChecks.valid(
      io.in.bits,
      sampleBits,
      signedData,
      maxFrameSamples,
      maxCodeEntries,
      maxCodeBits
    )
  } else {
    true.B
  }

  val bytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  bytes(0) := 'P'.U
  bytes(1) := 'E'.U
  bytes(2) := 'H'.U
  bytes(3) := '1'.U
  bytes(4) := Cat(0.U(5.W), headerReg.signedData, headerReg.mode)
  bytes(5) := headerReg.sampleBytes
  bytes(6) := 1.U
  bytes(7) := 0.U
  for (index <- 0 until 2) {
    bytes(8 + index) := (headerReg.frameId >> (8 * index))(7, 0)
  }
  bytes(10) := 0.U
  bytes(11) := 0.U
  for (index <- 0 until 4) {
    bytes(12 + index) := (headerReg.sampleCount >> (8 * index))(7, 0)
    bytes(16 + index) := (headerReg.errorBound >> (8 * index))(7, 0)
    bytes(20 + index) :=
      (headerReg.restartInterval >> (8 * index))(7, 0)
    bytes(24 + index) := (headerReg.sideCount >> (8 * index))(7, 0)
    bytes(32 + index) :=
      (headerReg.entropyBitCount >> (8 * index))(7, 0)
    bytes(36 + index) :=
      (headerReg.payloadByteCount >> (8 * index))(7, 0)
  }
  for (index <- 0 until 2) {
    bytes(28 + index) := (headerReg.leafCount >> (8 * index))(7, 0)
    bytes(30 + index) := (headerReg.treeBytes >> (8 * index))(7, 0)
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
  * Strict validating inverse of [[PredictiveEscapeHeaderSerializer]].
  *
  * The parser checks framing, magic, version, reserved bits, static datatype,
  * prediction bounds, and exact mode-dependent section arithmetic. It never
  * publishes partially validated metadata and returns to the first-byte state
  * after any malformed header so the next independent frame can recover.
  */
class PredictiveEscapeHeaderParser(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeEntries <= maxFrameSamples)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val HeaderBytes = 40

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new PredictiveEscapeHeader)
    val error = Valid(StreamStatus())
  })

  val bytesReg = RegInit(VecInit(Seq.fill(HeaderBytes)(0.U(8.W))))
  val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  val validationHeaderReg = Reg(new PredictiveEscapeHeader)
  val validationFixedFieldsReg = RegInit(false.B)
  val validationPartialsPendingReg = RegInit(false.B)
  val validationModePendingReg = RegInit(false.B)
  val validationComparePendingReg = RegInit(false.B)
  val validationPublishPendingReg = RegInit(false.B)
  val validationCommonValidReg = RegInit(false.B)
  val validationRawBytesReg = RegInit(0.U(64.W))
  val validationFixedDenseBytesReg = RegInit(0.U(64.W))
  val validationSideBytesReg = RegInit(0.U(64.W))
  val validationTreeBytesReg = RegInit(0.U(64.W))
  val validationEntropyBytesReg = RegInit(0.U(64.W))
  val validationMaxEntropyBitsReg = RegInit(0.U(64.W))
  val validationModeStructuralValidReg = RegInit(false.B)
  val validationExpectedPayloadBytesReg = RegInit(0.U(64.W))
  val validationFinalValidReg = RegInit(false.B)
  val outReg = Reg(new PredictiveEscapeHeader)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val currentBytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  for (index <- 0 until HeaderBytes) {
    currentBytes(index) := Mux(
      byteIndexReg === index.U,
      io.in.bits.data(7, 0),
      bytesReg(index)
    )
  }

  def le16(offset: Int): UInt =
    Cat(currentBytes(offset + 1), currentBytes(offset))
  def le32(offset: Int): UInt = Cat(
    currentBytes(offset + 3),
    currentBytes(offset + 2),
    currentBytes(offset + 1),
    currentBytes(offset)
  )

  val parsedHeader = Wire(new PredictiveEscapeHeader)
  parsedHeader.mode := currentBytes(4)(1, 0)
  parsedHeader.signedData := currentBytes(4)(2)
  parsedHeader.sampleBytes := currentBytes(5)(2, 0)
  parsedHeader.frameId := le16(8)
  parsedHeader.sampleCount := le32(12)
  parsedHeader.errorBound := le32(16)
  parsedHeader.restartInterval := le32(20)
  parsedHeader.sideCount := le32(24)
  parsedHeader.leafCount := le16(28)
  parsedHeader.treeBytes := le16(30)
  parsedHeader.entropyBitCount := le32(32)
  parsedHeader.payloadByteCount := le32(36)

  val fixedFieldsValid =
    currentBytes(0) === 'P'.U && currentBytes(1) === 'E'.U &&
      currentBytes(2) === 'H'.U && currentBytes(3) === '1'.U &&
      !currentBytes(4)(7, 3).orR &&
      currentBytes(5) === (sampleBits / 8).U &&
      currentBytes(6) === 1.U && currentBytes(7) === 0.U &&
      currentBytes(10) === 0.U && currentBytes(11) === 0.U

  // Header arithmetic is staged because the complete inverse otherwise places
  // tree/entropy/side length arithmetic, all comparisons, and output-register
  // enables on one long path. Each stage stores only bounded scalar artifacts;
  // no header becomes visible until the final decision stage succeeds.
  val stagedSampleCount = validationHeaderReg.sampleCount.pad(64)
  val stagedSampleBytes = validationHeaderReg.sampleBytes.pad(64)
  val stagedSideCount = validationHeaderReg.sideCount.pad(64)
  val stagedLeafCount = validationHeaderReg.leafCount.pad(64)
  val stagedEntropyBits = validationHeaderReg.entropyBitCount.pad(64)
  val stagedRawBytes = stagedSampleCount * stagedSampleBytes
  val stagedFixedDenseBytes = (stagedSampleCount * 7.U + 7.U) >> 3
  val stagedSideBytes = stagedSideCount * stagedSampleBytes
  val stagedTreeBytes = stagedLeafCount * 3.U - 1.U
  val stagedEntropyBytes = (stagedEntropyBits + 7.U) >> 3
  val stagedMaxEntropyBits = stagedSampleCount * maxCodeBits.U
  val stagedMaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1
  val stagedCommonValid =
    validationFixedFieldsReg &&
      validationHeaderReg.mode <= PredictiveEscapeMode.huffman &&
      validationHeaderReg.signedData === signedData.B &&
      validationHeaderReg.sampleBytes === (sampleBits / 8).U &&
      validationHeaderReg.sampleCount =/= 0.U &&
      validationHeaderReg.sampleCount <= maxFrameSamples.U &&
      validationHeaderReg.errorBound =/= 0.U &&
      validationHeaderReg.errorBound <= stagedMaxError.U(32.W) &&
      validationHeaderReg.restartInterval =/= 0.U &&
      validationHeaderReg.restartInterval <=
        validationHeaderReg.sampleCount &&
      validationHeaderReg.sideCount <= validationHeaderReg.sampleCount

  val stagedRawStructuralValid =
    validationHeaderReg.sideCount === 0.U &&
      validationHeaderReg.leafCount === 0.U &&
      validationHeaderReg.treeBytes === 0.U &&
      validationHeaderReg.entropyBitCount === 0.U
  val stagedFixedStructuralValid =
    validationHeaderReg.leafCount === 0.U &&
      validationHeaderReg.treeBytes === 0.U &&
      validationHeaderReg.entropyBitCount === 0.U
  val stagedHuffmanStructuralValid =
    validationHeaderReg.leafCount =/= 0.U &&
      validationHeaderReg.leafCount <= maxCodeEntries.U &&
      validationHeaderReg.leafCount.pad(64) <=
        validationHeaderReg.sampleCount.pad(64) &&
      validationHeaderReg.treeBytes.pad(64) === validationTreeBytesReg &&
      validationHeaderReg.entropyBitCount.pad(64) >=
        validationHeaderReg.sampleCount.pad(64) &&
      validationHeaderReg.entropyBitCount.pad(64) <=
        validationMaxEntropyBitsReg
  val stagedModeStructuralValid = MuxLookup(
    validationHeaderReg.mode,
    false.B,
    Seq(
      PredictiveEscapeMode.raw -> stagedRawStructuralValid,
      PredictiveEscapeMode.fixed -> stagedFixedStructuralValid,
      PredictiveEscapeMode.huffman -> stagedHuffmanStructuralValid
    )
  )
  val stagedExpectedPayloadBytes = MuxLookup(
    validationHeaderReg.mode,
    0.U(64.W),
    Seq(
      PredictiveEscapeMode.raw -> validationRawBytesReg,
      PredictiveEscapeMode.fixed ->
        (validationFixedDenseBytesReg + validationSideBytesReg),
      PredictiveEscapeMode.huffman ->
        (validationTreeBytesReg + validationEntropyBytesReg +
          validationSideBytesReg)
    )
  )

  val expectedStart = byteIndexReg === 0.U
  val expectedEnd = byteIndexReg === (HeaderBytes - 1).U
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd

  io.in.ready := !outValidReg &&
    !validationPartialsPendingReg &&
    !validationModePendingReg &&
    !validationComparePendingReg &&
    !validationPublishPendingReg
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
      validationPartialsPendingReg := false.B
      validationModePendingReg := false.B
      validationComparePendingReg := false.B
      validationPublishPendingReg := false.B
      errorValidReg := true.B
    }.otherwise {
      bytesReg(byteIndexReg) := io.in.bits.data(7, 0)
      when(expectedEnd) {
        validationHeaderReg := parsedHeader
        validationFixedFieldsReg := fixedFieldsValid
        validationPartialsPendingReg := true.B
        validationModePendingReg := false.B
        validationComparePendingReg := false.B
        validationPublishPendingReg := false.B
        byteIndexReg := 0.U
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }

  when(validationPartialsPendingReg) {
    validationPartialsPendingReg := false.B
    validationCommonValidReg := stagedCommonValid
    validationRawBytesReg := stagedRawBytes
    validationFixedDenseBytesReg := stagedFixedDenseBytes
    validationSideBytesReg := stagedSideBytes
    validationTreeBytesReg := stagedTreeBytes
    validationEntropyBytesReg := stagedEntropyBytes
    validationMaxEntropyBitsReg := stagedMaxEntropyBits
    validationModePendingReg := true.B
  }

  when(validationModePendingReg) {
    validationModePendingReg := false.B
    validationModeStructuralValidReg := stagedModeStructuralValid
    validationExpectedPayloadBytesReg := stagedExpectedPayloadBytes
    validationComparePendingReg := true.B
  }

  when(validationComparePendingReg) {
    validationComparePendingReg := false.B
    validationFinalValidReg :=
      validationCommonValidReg &&
        validationModeStructuralValidReg &&
        validationHeaderReg.payloadByteCount.pad(64) ===
          validationExpectedPayloadBytesReg
    validationPublishPendingReg := true.B
  }

  when(validationPublishPendingReg) {
    validationPublishPendingReg := false.B
    when(validationFinalValidReg) {
      outReg := validationHeaderReg
      outValidReg := true.B
    }.otherwise {
      outValidReg := false.B
      errorValidReg := true.B
    }
  }
}

object EmitPredictiveEscapeHeaderSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHeaderSerializer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_header_serializer_u16")
  )
}

object EmitPredictiveEscapeHeaderParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHeaderParser(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_header_parser_u16")
  )
}
