/*
 * ReMoZ | sz3 | Sz3SavedConfigFormat
 *
 * Constants selected by the project-local standalone 1-D integer reference.
 * - Definitions: Sz3LocalSavedConfigConstants, Sz3SavedConfigSerializer,
 *   Sz3SavedConfigParser.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Constants selected by the project-local standalone 1-D integer reference. */
object Sz3LocalSavedConfigConstants {
  val DimensionCount: Int = 1
  val CompressionAlgorithmInterpolation: Int = 2
  val ErrorBoundModeAbsolute: Int = 0
  val DataTypeFloat: Int = 0
  val FixedBytesExcludingDimensionVector: Int = 32
}

/**
  * Serializes the exact variable-length saved configuration appended by SZ3.
  *
  * The dimension vector is little-bit/little-byte ordered and minimally sized
  * to `sampleCount`. All following native fields use the little-endian layout
  * of the local 64-bit reference build.
  */
class Sz3SavedConfigSerializer(
    val maxSamples: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxSamples >= 1)
  private val sampleBits = log2Ceil(maxSamples + 1)
  private val maxDimensionBytes = (sampleBits + 7) / 8
  private val maxConfigBytes =
    Sz3LocalSavedConfigConstants.FixedBytesExcludingDimensionVector +
      maxDimensionBytes
  private val positionBits =
    math.max(1, log2Ceil(maxConfigBytes + 1))
  private val bitWidthBits = math.max(1, log2Ceil(sampleBits + 1))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Sz3SavedConfig1D(
      maxSamples,
      frameIdBits
    )))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val configReg = Reg(new Sz3SavedConfig1D(maxSamples, frameIdBits))
  val bitWidthReg = Reg(UInt(bitWidthBits.W))
  val dimensionBytesReg =
    Reg(UInt(math.max(1, log2Ceil(maxDimensionBytes + 1)).W))
  val configBytesReg =
    Reg(UInt(positionBits.W))
  val indexReg = RegInit(0.U(positionBits.W))
  val activeReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val incomingBitWidth = WireDefault(0.U(bitWidthBits.W))
  for (bit <- 0 until sampleBits) {
    when(io.in.bits.sampleCount(bit)) {
      incomingBitWidth := (bit + 1).U
    }
  }
  val incomingDimensionBytes =
    (incomingBitWidth +& 7.U) >> 3
  val incomingConfigBytes =
    Sz3LocalSavedConfigConstants.FixedBytesExcludingDimensionVector.U +
      incomingDimensionBytes
  val incomingInvalid =
    io.in.bits.sampleCount === 0.U ||
      io.in.bits.sampleCount > maxSamples.U ||
      io.in.bits.compressionAlgorithm =/=
        Sz3LocalSavedConfigConstants.CompressionAlgorithmInterpolation.U ||
      io.in.bits.errorBoundMode =/=
        Sz3LocalSavedConfigConstants.ErrorBoundModeAbsolute.U ||
      io.in.bits.dataType =/=
        Sz3LocalSavedConfigConstants.DataTypeFloat.U ||
      io.in.bits.quantbinCount < 2.U ||
      io.in.bits.quantbinCount(0) ||
      io.in.bits.blockSize === 0.U ||
      io.in.bits.predictionDimension =/=
        Sz3LocalSavedConfigConstants.DimensionCount.U

  val fieldsBase =
    3.U(positionBits.W) + dimensionBytesReg
  val boolByte = Cat(
    configReg.lorenzo,
    configReg.lorenzo2,
    configReg.regression,
    configReg.regression2,
    configReg.openmp,
    0.U(3.W)
  )
  val currentByte = WireDefault(0.U(8.W))
  when(indexReg === 0.U) {
    currentByte := configBytesReg
  }.elsewhen(indexReg === 1.U) {
    currentByte := Sz3LocalSavedConfigConstants.DimensionCount.U
  }.elsewhen(indexReg === 2.U) {
    currentByte := bitWidthReg
  }.elsewhen(indexReg < fieldsBase) {
    currentByte :=
      (configReg.sampleCount.pad(64) >>
        ((indexReg - 3.U) << 3))(7, 0)
  }.elsewhen(indexReg < fieldsBase + 8.U) {
    currentByte :=
      (configReg.sampleCount.pad(64) >>
        ((indexReg - fieldsBase) << 3))(7, 0)
  }.elsewhen(indexReg === fieldsBase + 8.U) {
    currentByte := configReg.compressionAlgorithm
  }.elsewhen(indexReg === fieldsBase + 9.U) {
    currentByte := configReg.errorBoundMode
  }.elsewhen(indexReg < fieldsBase + 18.U) {
    currentByte :=
      (configReg.absoluteErrorBoundBits >>
        ((indexReg - fieldsBase - 10.U) << 3))(7, 0)
  }.elsewhen(indexReg === fieldsBase + 18.U) {
    currentByte := boolByte
  }.elsewhen(indexReg === fieldsBase + 19.U) {
    currentByte := configReg.dataType
  }.elsewhen(indexReg < fieldsBase + 24.U) {
    currentByte :=
      (configReg.quantbinCount >>
        ((indexReg - fieldsBase - 20.U) << 3))(7, 0)
  }.elsewhen(indexReg < fieldsBase + 28.U) {
    currentByte :=
      (configReg.blockSize >>
        ((indexReg - fieldsBase - 24.U) << 3))(7, 0)
  }.otherwise {
    currentByte := configReg.predictionDimension
  }

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data := currentByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd := indexReg + 1.U === configBytesReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig
  errorValidReg := false.B

  when(io.in.fire) {
    when(incomingInvalid) {
      errorValidReg := true.B
    }.otherwise {
      configReg := io.in.bits
      bitWidthReg := incomingBitWidth
      dimensionBytesReg := incomingDimensionBytes
      configBytesReg := incomingConfigBytes
      indexReg := 0.U
      activeReg := true.B
    }
  }

  when(io.out.fire) {
    when(indexReg + 1.U === configBytesReg) {
      indexReg := 0.U
      activeReg := false.B
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

/**
  * Parses and validates the exact project-local 1-D SZ3 saved configuration.
  *
  * Besides framing and supported-mode checks, this parser requires a minimal
  * dimension bit width, equality between both serialized sample counts, and
  * zero in the three unused predictor-flag bits.
  */
class Sz3SavedConfigParser(
    val maxSamples: Int,
    val maxConfigBytes: Int,
    val frameIdBits: Int = 16,
    val useRegisteredValidation: Boolean = false
) extends Module {
  require(maxSamples >= 1)
  require(maxConfigBytes >= 33)
  private val sampleBits = log2Ceil(maxSamples + 1)
  private val maxDimensionBytes = (sampleBits + 7) / 8
  private val requiredMaxConfigBytes =
    Sz3LocalSavedConfigConstants.FixedBytesExcludingDimensionVector +
      maxDimensionBytes
  require(maxConfigBytes >= requiredMaxConfigBytes)

  private val indexBits = math.max(1, log2Ceil(maxConfigBytes + 1))
  private val countBits = log2Ceil(maxConfigBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3SavedConfigReadConfig(
      maxConfigBytes,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new Sz3SavedConfig1D(
      maxSamples,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val configBytesReg = Reg(UInt(countBits.W))
  val indexReg = RegInit(0.U(indexBits.W))
  val bitWidthReg = RegInit(0.U(8.W))
  val dimensionBytesReg = RegInit(0.U(4.W))
  val dimensionCountReg = RegInit(0.U(64.W))
  val savedCountReg = RegInit(0.U(64.W))
  val algorithmReg = RegInit(0.U(8.W))
  val errorModeReg = RegInit(0.U(8.W))
  val absoluteErrorBoundBitsReg = RegInit(0.U(64.W))
  val boolsReg = RegInit(0.U(8.W))
  val dataTypeReg = RegInit(0.U(8.W))
  val quantbinCountReg = RegInit(0.U(32.W))
  val blockSizeReg = RegInit(0.U(32.W))
  val outReg = Reg(new Sz3SavedConfig1D(maxSamples, frameIdBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val byte = io.in.bits.data(7, 0)
  val fieldsBase =
    3.U(countBits.W) + dimensionBytesReg
  val dimensionOffset = indexReg - 3.U
  val fieldOffset = indexReg - fieldsBase
  val completedDimensionCount =
    dimensionCountReg |
      (byte.pad(64) << (dimensionOffset << 3))
  val completedSavedCount =
    savedCountReg |
      (byte.pad(64) << (fieldOffset << 3))
  val completedAbsoluteErrorBound =
    absoluteErrorBoundBitsReg |
      (byte.pad(64) << ((fieldOffset - 10.U) << 3))
  val completedQuantbinCount =
    quantbinCountReg |
      (byte << ((fieldOffset - 20.U) << 3))
  val completedBlockSize =
    blockSizeReg |
      (byte << ((fieldOffset - 24.U) << 3))

  val minimumBitWidth = WireDefault(0.U(8.W))
  for (bit <- 0 until 64) {
    when(completedDimensionCount(bit)) {
      minimumBitWidth := (bit + 1).U
    }
  }

  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (indexReg === 0.U) ||
      io.in.bits.frameEnd =/=
        (indexReg + 1.U === configBytesReg)
  val fixedMalformed =
    (indexReg === 0.U && byte =/= configBytesReg) ||
      (indexReg === 1.U &&
        byte =/= Sz3LocalSavedConfigConstants.DimensionCount.U) ||
      (indexReg === 2.U &&
        (byte === 0.U || byte > sampleBits.U ||
          ((byte +& 7.U) >> 3) > maxDimensionBytes.U)) ||
      (dimensionBytesReg =/= 0.U &&
        indexReg === fieldsBase - 1.U &&
        (completedDimensionCount === 0.U ||
          completedDimensionCount > maxSamples.U ||
          minimumBitWidth =/= bitWidthReg)) ||
      (indexReg === fieldsBase + 8.U &&
        byte =/=
          Sz3LocalSavedConfigConstants.CompressionAlgorithmInterpolation.U) ||
      (indexReg === fieldsBase + 9.U &&
        byte =/=
          Sz3LocalSavedConfigConstants.ErrorBoundModeAbsolute.U) ||
      (indexReg === fieldsBase + 18.U && byte(2, 0) =/= 0.U) ||
      (indexReg === fieldsBase + 19.U &&
        byte =/= Sz3LocalSavedConfigConstants.DataTypeFloat.U) ||
      (indexReg === fieldsBase + 28.U &&
        (configBytesReg =/= fieldsBase + 29.U ||
          savedCountReg =/= dimensionCountReg ||
          quantbinCountReg < 2.U || quantbinCountReg(0) ||
          blockSizeReg === 0.U ||
          byte =/= Sz3LocalSavedConfigConstants.DimensionCount.U))
  val malformed = markerMalformed || fixedMalformed

  io.cfg.ready := !configuredReg && !outValidReg
  val processInput = Wire(Bool())
  val selectedMalformed = Wire(Bool())
  if (useRegisteredValidation) {
    // Decoupled requires the producer to hold a valid beat stable until ready.
    // Capture the complete validation decision while ready is low, then
    // consume and update parser state from that registered decision.
    val validationValidReg = RegInit(false.B)
    val validationMalformedReg = RegInit(false.B)
    dontTouch(validationValidReg)
    dontTouch(validationMalformedReg)
    when(configuredReg && !outValidReg && io.in.valid &&
        !validationValidReg) {
      validationValidReg := true.B
      validationMalformedReg := malformed
    }
    io.in.ready := configuredReg && !outValidReg && validationValidReg
    processInput := io.in.fire
    selectedMalformed := validationMalformedReg
    when(io.cfg.fire || io.in.fire) {
      validationValidReg := false.B
    }
  } else {
    io.in.ready := configuredReg && !outValidReg
    processInput := io.in.fire
    selectedMalformed := malformed
  }
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.configByteCount < 33.U ||
        io.cfg.bits.configByteCount > maxConfigBytes.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configuredReg := true.B
      frameIdReg := io.cfg.bits.frameId
      configBytesReg := io.cfg.bits.configByteCount
      indexReg := 0.U
      bitWidthReg := 0.U
      dimensionBytesReg := 0.U
      dimensionCountReg := 0.U
      savedCountReg := 0.U
      algorithmReg := 0.U
      errorModeReg := 0.U
      absoluteErrorBoundBitsReg := 0.U
      boolsReg := 0.U
      dataTypeReg := 0.U
      quantbinCountReg := 0.U
      blockSizeReg := 0.U
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(processInput) {
    when(selectedMalformed) {
      configuredReg := false.B
      indexReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      when(indexReg === 2.U) {
        bitWidthReg := byte
        dimensionBytesReg := (byte +& 7.U) >> 3
      }.elsewhen(indexReg >= 3.U && indexReg < fieldsBase) {
        dimensionCountReg := completedDimensionCount
      }.elsewhen(indexReg >= fieldsBase &&
          indexReg < fieldsBase + 8.U) {
        savedCountReg := completedSavedCount
      }.elsewhen(indexReg === fieldsBase + 8.U) {
        algorithmReg := byte
      }.elsewhen(indexReg === fieldsBase + 9.U) {
        errorModeReg := byte
      }.elsewhen(indexReg >= fieldsBase + 10.U &&
          indexReg < fieldsBase + 18.U) {
        absoluteErrorBoundBitsReg := completedAbsoluteErrorBound
      }.elsewhen(indexReg === fieldsBase + 18.U) {
        boolsReg := byte
      }.elsewhen(indexReg === fieldsBase + 19.U) {
        dataTypeReg := byte
      }.elsewhen(indexReg >= fieldsBase + 20.U &&
          indexReg < fieldsBase + 24.U) {
        quantbinCountReg := completedQuantbinCount
      }.elsewhen(indexReg >= fieldsBase + 24.U &&
          indexReg < fieldsBase + 28.U) {
        blockSizeReg := completedBlockSize
      }

      when(indexReg === fieldsBase + 28.U) {
        outReg.frameId := frameIdReg
        outReg.sampleCount := dimensionCountReg
        outReg.compressionAlgorithm := algorithmReg
        outReg.errorBoundMode := errorModeReg
        outReg.absoluteErrorBoundBits :=
          absoluteErrorBoundBitsReg
        outReg.lorenzo := boolsReg(7)
        outReg.lorenzo2 := boolsReg(6)
        outReg.regression := boolsReg(5)
        outReg.regression2 := boolsReg(4)
        outReg.openmp := boolsReg(3)
        outReg.dataType := dataTypeReg
        outReg.quantbinCount := quantbinCountReg
        outReg.blockSize := blockSizeReg
        outReg.predictionDimension := byte
        configuredReg := false.B
        indexReg := 0.U
        outValidReg := true.B
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitSz3SavedConfigFormat extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3SavedConfigSerializer(4096),
    Array("--target-dir", "build/sz3_saved_config_serializer")
  )
}
