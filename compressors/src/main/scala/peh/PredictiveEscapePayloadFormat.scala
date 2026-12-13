/*
 * ReMoZ | peh | PredictiveEscapePayloadFormat
 *
 * Shared validation and metadata projection for exact PEH1 payload sections.
 * - Methods: commonHeaderValid, rawHeaderValid, fixedHeaderValid.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared validation and metadata projection for exact PEH1 payload sections. */
private[predictiveescapehuffman] object PredictiveEscapePayloadChecks {
  def commonHeaderValid(
      header: PredictiveEscapeHeader,
      sampleBits: Int,
      signedData: Boolean,
      maxFrameSamples: Int
  ): Bool = {
    val maxError =
      if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
      else (BigInt(1) << sampleBits) - 1

    header.signedData === signedData.B &&
      header.sampleBytes === (sampleBits / 8).U &&
      header.sampleCount =/= 0.U &&
      header.sampleCount <= maxFrameSamples.U &&
      header.errorBound =/= 0.U &&
      header.errorBound <= maxError.U(32.W) &&
      header.restartInterval =/= 0.U &&
      header.restartInterval <= header.sampleCount &&
      header.sideCount <= header.sampleCount
  }

  def rawHeaderValid(
      header: PredictiveEscapeHeader,
      sampleBits: Int,
      signedData: Boolean,
      maxFrameSamples: Int
  ): Bool = {
    val expectedBytes = header.sampleCount.pad(64) * (sampleBits / 8).U
    commonHeaderValid(header, sampleBits, signedData, maxFrameSamples) &&
      header.mode === PredictiveEscapeMode.raw &&
      header.sideCount === 0.U &&
      header.leafCount === 0.U &&
      header.treeBytes === 0.U &&
      header.entropyBitCount === 0.U &&
      header.payloadByteCount.pad(64) === expectedBytes
  }

  def fixedHeaderValid(
      header: PredictiveEscapeHeader,
      sampleBits: Int,
      signedData: Boolean,
      maxFrameSamples: Int
  ): Bool = {
    val denseBytes =
      (header.sampleCount.pad(64) * 7.U + 7.U) >> 3
    val sideBytes =
      header.sideCount.pad(64) * (sampleBits / 8).U
    commonHeaderValid(header, sampleBits, signedData, maxFrameSamples) &&
      header.mode === PredictiveEscapeMode.fixed &&
      header.leafCount === 0.U &&
      header.treeBytes === 0.U &&
      header.entropyBitCount === 0.U &&
      header.payloadByteCount.pad(64) === denseBytes + sideBytes
  }

  def metadataFromHeader(
      header: PredictiveEscapeHeader,
      maxFrameSamples: Int
  ): UInt = {
    val restartBits = PredictiveEscapeStorage.restartBits(maxFrameSamples)
    Cat(header.restartInterval(restartBits - 1, 0), header.errorBound)
  }
}

/**
  * Serializes the selected PEH1 raw payload as exact little-endian samples.
  *
  * The input is the dense-only record retained by the raw-candidate path. The
  * serializer rechecks its identity, prediction metadata, empty side stream,
  * and inactive padding before exposing any byte. Payload markers describe
  * only this section; a later complete-file assembler replaces them with the
  * global PEH1 frame markers after the 40-byte header.
  */
class PredictiveEscapeRawPayloadSerializer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxPayloadBytes = maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      sampleBits, 1, maxFrameSamples, 1, 16, MetadataBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sFrame :: sEmit :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val frameReg = Reg(new DenseSideStoredFrame(
    sampleBits, 1, maxFrameSamples, 1, 16, MetadataBits))
  val byteIndexReg = RegInit(0.U(ByteCountBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.rawHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B
  val expectedMetadata =
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples)
  val densePaddingCanonical = (0 until maxFrameSamples).map { index =>
    index.U < io.in.bits.denseCount ||
      io.in.bits.denseData(index) === 0.U
  }.reduce(_ && _)
  val markerPaddingCanonical =
    !io.in.bits.denseNeedsSide.asUInt.orR &&
      io.in.bits.sideData(0) === 0.U
  val frameValid =
    io.in.bits.frameId === headerReg.frameId &&
      io.in.bits.denseCount === headerReg.sampleCount(CountBits - 1, 0) &&
      io.in.bits.sideCount === 0.U &&
      io.in.bits.metadata === expectedMetadata &&
      densePaddingCanonical && markerPaddingCanonical

  val sampleIndex = byteIndexReg / SampleBytes.U
  val byteInSample = byteIndexReg % SampleBytes.U
  val finalByte = byteIndexReg + 1.U === headerReg.payloadByteCount

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sFrame
  io.out.valid := stateReg === sEmit
  io.out.bits.data :=
    (frameReg.denseData(sampleIndex) >> (byteInSample << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := finalByte
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      stateReg := sFrame
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    when(frameValid) {
      frameReg := io.in.bits
      byteIndexReg := 0.U
      stateReg := sEmit
    }.otherwise {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }

  when(io.out.fire) {
    when(finalByte) {
      byteIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/** Strict inverse of [[PredictiveEscapeRawPayloadSerializer]]. */
class PredictiveEscapeRawPayloadParser(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxPayloadBytes = maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val SampleIndexBits = math.max(1, log2Ceil(maxFrameSamples))
  private val ByteInSampleBits = math.max(1, log2Ceil(SampleBytes))
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new DenseSideStoredFrame(
      sampleBits, 1, maxFrameSamples, 1, 16, MetadataBits))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sCollect :: sPublish :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val sampleRegs = RegInit(VecInit(
    Seq.fill(maxFrameSamples)(0.U(sampleBits.W))))
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val sampleIndexReg = RegInit(0.U(SampleIndexBits.W))
  val byteInSampleReg = RegInit(0.U(ByteInSampleBits.W))
  val errorValidReg = RegInit(false.B)

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.rawHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B
  val finalByte = byteCountReg + 1.U === headerReg.payloadByteCount
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalByte
  val insertedByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (byteInSampleReg << 3)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sCollect
  io.out.valid := stateReg === sPublish
  io.out.bits.frameId := headerReg.frameId
  io.out.bits.denseCount := headerReg.sampleCount(CountBits - 1, 0)
  io.out.bits.sideCount := 0.U
  io.out.bits.metadata :=
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples)
  io.out.bits.denseData := sampleRegs
  io.out.bits.denseNeedsSide := VecInit(
    Seq.fill(maxFrameSamples)(false.B))
  io.out.bits.sideData(0) := 0.U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      sampleRegs := VecInit(
        Seq.fill(maxFrameSamples)(0.U(sampleBits.W)))
      byteCountReg := 0.U
      sampleIndexReg := 0.U
      byteInSampleReg := 0.U
      stateReg := sCollect
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(io.in.fire) {
    when(markerMalformed) {
      byteCountReg := 0.U
      sampleIndexReg := 0.U
      byteInSampleReg := 0.U
      stateReg := sIdle
      errorValidReg := true.B
    }.otherwise {
      sampleRegs(sampleIndexReg) :=
        sampleRegs(sampleIndexReg) | insertedByte(sampleBits - 1, 0)
      byteCountReg := byteCountReg + 1.U
      when(byteInSampleReg === (SampleBytes - 1).U) {
        byteInSampleReg := 0.U
        sampleIndexReg := sampleIndexReg + 1.U
      }.otherwise {
        byteInSampleReg := byteInSampleReg + 1.U
      }
      when(finalByte) {
        stateReg := sPublish
      }
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/**
  * Serializes PEH1 fixed mode: seven-bit codes LSB-first, followed by exact
  * side samples in encounter order and little-endian sample representation.
  */
class PredictiveEscapeFixedPayloadSerializer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxDenseBits = maxFrameSamples * 7
  private val MaxPayloadBytes =
    (MaxDenseBits + 7) / 8 + maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new FixedWidthDenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sFrame :: sEmit :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val frameReg = Reg(new FixedWidthDenseSideStoredFrame(
    7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
  val denseBytesReg = RegInit(0.U(ByteCountBits.W))
  val byteIndexReg = RegInit(0.U(ByteCountBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B
  val expectedMetadata =
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples)
  val codesCanonical = (0 until maxFrameSamples).map { index =>
    val code = io.in.bits.densePayload(7 * index + 6, 7 * index)
    val used = index.U < io.in.bits.denseCount
    Mux(
      used,
      io.in.bits.denseNeedsSide(index) === (code === 0.U),
      code === 0.U && !io.in.bits.denseNeedsSide(index)
    )
  }.reduce(_ && _)
  val derivedSideCount = PopCount((0 until maxFrameSamples).map { index =>
    index.U < io.in.bits.denseCount && io.in.bits.denseNeedsSide(index)
  })
  val sidePaddingCanonical = (0 until maxFrameSamples).map { index =>
    index.U < io.in.bits.sideCount || io.in.bits.sideData(index) === 0.U
  }.reduce(_ && _)
  val frameValid =
    io.in.bits.frameId === headerReg.frameId &&
      io.in.bits.denseCount === headerReg.sampleCount(CountBits - 1, 0) &&
      io.in.bits.sideCount === headerReg.sideCount(CountBits - 1, 0) &&
      io.in.bits.metadata === expectedMetadata &&
      derivedSideCount === io.in.bits.sideCount &&
      codesCanonical && sidePaddingCanonical

  val inDenseSection = byteIndexReg < denseBytesReg
  val sideByteOffset = byteIndexReg - denseBytesReg
  val sideIndex = sideByteOffset / SampleBytes.U
  val sideByteIndex = sideByteOffset % SampleBytes.U
  val selectedByte = Mux(
    inDenseSection,
    (frameReg.densePayload >> (byteIndexReg << 3))(7, 0),
    (frameReg.sideData(sideIndex) >> (sideByteIndex << 3))(7, 0)
  )
  val finalByte = byteIndexReg + 1.U === headerReg.payloadByteCount

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sFrame
  io.out.valid := stateReg === sEmit
  io.out.bits.data := selectedByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := finalByte
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      denseBytesReg :=
        ((io.cfg.bits.sampleCount.pad(ByteCountBits + 3) * 7.U + 7.U) >> 3)
      stateReg := sFrame
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    when(frameValid) {
      frameReg := io.in.bits
      byteIndexReg := 0.U
      stateReg := sEmit
    }.otherwise {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }

  when(io.out.fire) {
    when(finalByte) {
      byteIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/** Strict inverse of [[PredictiveEscapeFixedPayloadSerializer]]. */
class PredictiveEscapeFixedPayloadParser(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxDenseBits = maxFrameSamples * 7
  private val MaxDenseBytes = (MaxDenseBits + 7) / 8
  private val MaxPayloadBytes =
    MaxDenseBytes + maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new FixedWidthDenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sCollect :: sValidate :: sPublish :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val denseByteRegs = RegInit(VecInit(
    Seq.fill(MaxDenseBytes)(0.U(8.W))))
  val sideRegs = RegInit(VecInit(
    Seq.fill(maxFrameSamples)(0.U(sampleBits.W))))
  val denseBytesReg = RegInit(0.U(ByteCountBits.W))
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  // Vec element zero is the least-significant packed byte. Reinterpreting the
  // fixed byte store avoids constructing thousands of progressively wider
  // constant-shift terms at the production 4,096-sample capacity.
  val densePayloadBytes = denseByteRegs.asUInt
  val densePayload = densePayloadBytes(MaxDenseBits - 1, 0)
  val needsSide = Wire(Vec(maxFrameSamples, Bool()))
  for (index <- 0 until maxFrameSamples) {
    val code = densePayload(7 * index + 6, 7 * index)
    needsSide(index) :=
      index.U < headerReg.sampleCount && code === 0.U
  }
  val derivedSideCount = PopCount(needsSide)
  val validBitsInLastDenseByte =
    (headerReg.sampleCount * 7.U)(2, 0)
  val lastDenseByte = denseByteRegs(denseBytesReg - 1.U)
  val lastByteUnusedMask = MuxLookup(
    validBitsInLastDenseByte,
    0.U(8.W),
    (1 until 8).map { validBits =>
      validBits.U ->
        ((BigInt(0xff) << validBits) & BigInt(0xff)).U(8.W)
    }
  )
  val densePaddingMalformed =
    (lastDenseByte & lastByteUnusedMask).orR
  val codesAboveCountNonZero = (0 until maxFrameSamples).map { index =>
    index.U < headerReg.sampleCount ||
      densePayload(7 * index + 6, 7 * index) === 0.U
  }.reduce(_ && _)
  val completedValid =
    !densePaddingMalformed && codesAboveCountNonZero &&
      derivedSideCount === headerReg.sideCount

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B
  val finalByte = byteCountReg + 1.U === headerReg.payloadByteCount
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalByte
  val inDenseSection = byteCountReg < denseBytesReg
  val sideByteOffset = byteCountReg - denseBytesReg
  val sideIndex = sideByteOffset / SampleBytes.U
  val sideByteIndex = sideByteOffset % SampleBytes.U
  val insertedSideByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (sideByteIndex << 3)

  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.in.ready := stateReg === sCollect
  io.out.valid := outValidReg
  io.out.bits.frameId := headerReg.frameId
  io.out.bits.denseCount := headerReg.sampleCount(CountBits - 1, 0)
  io.out.bits.sideCount := headerReg.sideCount(CountBits - 1, 0)
  io.out.bits.metadata :=
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples)
  io.out.bits.densePayload := densePayload
  io.out.bits.denseNeedsSide := needsSide.asUInt
  io.out.bits.sideData := sideRegs
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      denseByteRegs := VecInit(Seq.fill(MaxDenseBytes)(0.U(8.W)))
      sideRegs := VecInit(
        Seq.fill(maxFrameSamples)(0.U(sampleBits.W)))
      denseBytesReg :=
        ((io.cfg.bits.sampleCount.pad(ByteCountBits + 3) * 7.U + 7.U) >> 3)
      byteCountReg := 0.U
      stateReg := sCollect
    }.otherwise {
      errorValidReg := true.B
    }
  }

  when(io.in.fire) {
    when(markerMalformed) {
      byteCountReg := 0.U
      stateReg := sIdle
      errorValidReg := true.B
    }.otherwise {
      when(inDenseSection) {
        denseByteRegs(byteCountReg) := io.in.bits.data(7, 0)
      }.otherwise {
        sideRegs(sideIndex) :=
          sideRegs(sideIndex) | insertedSideByte(sampleBits - 1, 0)
      }
      byteCountReg := byteCountReg + 1.U
      when(finalByte) {
        stateReg := sValidate
      }
    }
  }

  when(stateReg === sValidate) {
    when(completedValid) {
      outValidReg := true.B
      stateReg := sPublish
    }.otherwise {
      stateReg := sIdle
      errorValidReg := true.B
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    stateReg := sIdle
  }
}

object EmitPredictiveEscapeRawPayloadSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawPayloadSerializer(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_raw_payload_serializer_u16")
  )
}

object EmitPredictiveEscapeRawPayloadParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawPayloadParser(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_raw_payload_parser_u16")
  )
}

object EmitPredictiveEscapeFixedPayloadSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadSerializer(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_fixed_payload_serializer_u16")
  )
}

object EmitPredictiveEscapeFixedPayloadParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadParser(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_fixed_payload_parser_u16")
  )
}
