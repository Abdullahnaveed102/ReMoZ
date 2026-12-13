/*
 * ReMoZ | qsm | QuantizedDenseMapBlockFormat
 *
 * Writes the dense-only `QSD1` record `mode, count, width, payload`.
 * - Definitions: QuantizedDenseMapBlockSerializer, QuantizedDenseMapBlockParser,
 *   EmitQuantizedDenseMapBlockSerializerUInt16.
 */

package modularhwcomp.formats.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Writes the dense-only `QSD1` record `mode, count, width, payload`. */
class QuantizedDenseMapBlockSerializer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val maxPayloadBits = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))

  object State extends ChiselEnum {
    val idle, mode, length, bitWidth, payload = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new PackedBlock(maxBlockSize, sampleBits)
    ))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val payloadShiftReg = RegInit(0.U(maxPayloadBits.W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))

  val finalPayloadByte = payloadIndexReg +& 1.U >= blockReg.nBytes
  val recordEnds = (stateReg === State.bitWidth && blockReg.nBytes === 0.U) ||
    (stateReg === State.payload && finalPayloadByte)

  io.in.ready := stateReg === State.idle
  io.out.valid := stateReg =/= State.idle
  io.out.bits.data := MuxLookup(stateReg.asUInt, 0.U, Seq(
    State.mode.asUInt -> QuantizedSparseMapMode.DenseQuantized.U,
    State.length.asUInt -> blockReg.tag.itemCount,
    State.bitWidth.asUInt -> blockReg.bitWidth,
    State.payload.asUInt -> payloadShiftReg(7, 0)
  ))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := blockReg.tag.lastBlock && recordEnds

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "QSD1 serializer: item count is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "QSD1 serializer: bit width exceeds the sample width")
    assert(io.in.bits.base === 0.U,
      "QSD1 serializer: dense codes must use the zero anchor")
    assert(io.in.bits.nBytes <= maxPayloadBytes.U,
      "QSD1 serializer: payload byte count exceeds the bounded block")
    blockReg := io.in.bits
    payloadShiftReg := io.in.bits.payload
    payloadIndexReg := 0.U
    stateReg := State.mode
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.mode) { stateReg := State.length }
      is(State.length) { stateReg := State.bitWidth }
      is(State.bitWidth) {
        when(blockReg.nBytes === 0.U) {
          stateReg := State.idle
        }.otherwise {
          stateReg := State.payload
        }
      }
      is(State.payload) {
        payloadShiftReg := payloadShiftReg >> 8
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

/**
  * Strict dense-only parser with canonical padding and quantizer-range checks.
  *
  * Validation retains the production parser's serial shift/add range proof,
  * while removing raw-value storage, bitmap population, and sparse states.
  */
class QuantizedDenseMapBlockParser(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val maxPayloadBits = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val countBits = log2Ceil(maxBlockSize + 1)
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))
  private val validateIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val validateBitIndexBits = math.max(1, log2Ceil(sampleBits))
  private val validateNumeratorBits = sampleBits + 34
  private val maximumValue = ((BigInt(1) << sampleBits) - 1).U(33.W)
  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  object State extends ChiselEnum {
    val idle, mode, length, bitWidth, payload, validatePayload,
      validateRange, finalizeBlock, waitOutput = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new QuantizedSparseMapBlockParseConfig(maxBlockSize)
    ))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val blockSizeReg = RegInit(0.U(countBits.W))
  val errorBoundReg = RegInit(0.U(32.W))
  val remainingReg = RegInit(0.U(64.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val lengthReg = RegInit(0.U(countBits.W))
  val bitWidthReg = RegInit(0.U(log2Ceil(sampleBits + 1).W))
  val payloadReg = RegInit(0.U(maxPayloadBits.W))
  val payloadBitsReg = RegInit(0.U(log2Ceil(maxPayloadBits + 1).W))
  val payloadBytesReg = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))
  val validateIndexReg = RegInit(0.U(validateIndexBits.W))
  val validationPayloadShiftReg = RegInit(0.U(maxPayloadBits.W))
  val validationCodeBitIndexReg = RegInit(0.U(validateBitIndexBits.W))
  val validationNumeratorReg = RegInit(0.U(validateNumeratorBits.W))
  val validationWeightedStepReg = RegInit(0.U(validateNumeratorBits.W))
  val lastBlockReg = RegInit(false.B)
  val outReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val expectedLength = Mux(
    remainingReg > blockSizeReg, blockSizeReg, remainingReg(countBits - 1, 0)
  )
  val completedPayload = payloadReg |
    ((byte.asUInt << (payloadIndexReg << 3))(maxPayloadBits - 1, 0))
  val finalPayloadByte = payloadIndexReg +& 1.U >= payloadBytesReg
  val widthPayloadBits = lengthReg * byte
  val widthPayloadBytes = (widthPayloadBits + 7.U) >> 3
  val recordEnds = (stateReg === State.bitWidth && widthPayloadBytes === 0.U) ||
    (stateReg === State.payload && finalPayloadByte)
  val expectedFrameEnd = recordEnds && remainingReg === lengthReg
  val validFinalPayloadBits = payloadBitsReg.pad(3)(2, 0)

  val invalidStateByte = MuxCase(false.B, Seq(
    (stateReg === State.mode) ->
      (byte =/= QuantizedSparseMapMode.DenseQuantized.U),
    (stateReg === State.length) -> (byte =/= expectedLength),
    (stateReg === State.bitWidth) -> (byte > sampleBits.U),
    (stateReg === State.payload) -> (
      finalPayloadByte && validFinalPayloadBits =/= 0.U &&
        (byte >> validFinalPayloadBits).orR
    )
  ))
  val consuming = stateReg === State.mode || stateReg === State.length ||
    stateReg === State.bitWidth || stateReg === State.payload
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    io.in.bits.frameEnd =/= expectedFrameEnd || invalidStateByte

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
      "QSD1 parser: block size is outside the bounded implementation")
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "QSD1 parser: error bound is outside the unsigned domain")
    assert(io.cfg.bits.sourceItemCount >= 1.U,
      "QSD1 parser: empty frames end at the header")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    blockSizeReg := io.cfg.bits.blockSize
    errorBoundReg := io.cfg.bits.errorBound
    remainingReg := io.cfg.bits.sourceItemCount
    blockIndexReg := 0.U
    stateReg := State.mode
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      remainingReg := 0.U
      blockIndexReg := 0.U
      stateReg := State.idle
    }.otherwise {
      remainingReg := remainingReg - lengthReg
      blockIndexReg := blockIndexReg + 1.U
      stateReg := State.mode
    }
  }

  when(stateReg === State.validatePayload) {
    val payloadBit = validationPayloadShiftReg(0)
    val addend = Mux(
      payloadBit, validationWeightedStepReg, 0.U(validateNumeratorBits.W)
    )
    val nextNumerator = validationNumeratorReg +& addend
    val finalCodeBit = validationCodeBitIndexReg +& 1.U >= bitWidthReg
    validationPayloadShiftReg := validationPayloadShiftReg >> 1
    when(finalCodeBit) {
      validationCodeBitIndexReg := 0.U
      validationNumeratorReg := nextNumerator
      stateReg := State.validateRange
    }.otherwise {
      validationCodeBitIndexReg := validationCodeBitIndexReg + 1.U
      validationNumeratorReg := nextNumerator
      validationWeightedStepReg := validationWeightedStepReg << 1
    }
  }

  when(stateReg === State.validateRange) {
    val quantStep = (errorBoundReg << 1) + 1.U
    val legalMaximumNumerator = maximumValue +& errorBoundReg
    when(validationNumeratorReg > legalMaximumNumerator) {
      configuredReg := false.B
      stateReg := State.idle
      outValidReg := false.B
      errorValidReg := true.B
    }.elsewhen(validateIndexReg +& 1.U >= lengthReg) {
      validateIndexReg := 0.U
      validationNumeratorReg := 0.U
      validationWeightedStepReg := quantStep
      stateReg := State.finalizeBlock
    }.otherwise {
      validateIndexReg := validateIndexReg + 1.U
      validationNumeratorReg := 0.U
      validationWeightedStepReg := quantStep
      stateReg := State.validatePayload
    }
  }

  when(stateReg === State.finalizeBlock) {
    outReg.tag.frameId := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount := lengthReg
    outReg.tag.lastBlock := lastBlockReg
    outReg.mode := QuantizedSparseMapMode.DenseQuantized.U
    outReg.bitWidth := bitWidthReg
    outReg.bitmap := 0.U
    outReg.valueCount := lengthReg
    outReg.rawValues := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    outReg.payload := payloadReg
    outValidReg := true.B
    stateReg := State.waitOutput
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      stateReg := State.idle
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      switch(stateReg) {
        is(State.mode) {
          stateReg := State.length
        }
        is(State.length) {
          lengthReg := byte
          lastBlockReg := remainingReg === expectedLength
          payloadReg := 0.U
          payloadIndexReg := 0.U
          stateReg := State.bitWidth
        }
        is(State.bitWidth) {
          val quantStep = (errorBoundReg << 1) + 1.U
          bitWidthReg := byte
          payloadBitsReg := widthPayloadBits
          payloadBytesReg := widthPayloadBytes
          when(widthPayloadBytes === 0.U) {
            stateReg := State.finalizeBlock
          }.otherwise {
            validationWeightedStepReg := quantStep
            stateReg := State.payload
          }
        }
        is(State.payload) {
          payloadReg := completedPayload
          when(finalPayloadByte) {
            payloadIndexReg := 0.U
            validationPayloadShiftReg := completedPayload
            validateIndexReg := 0.U
            validationCodeBitIndexReg := 0.U
            validationNumeratorReg := 0.U
            validationWeightedStepReg := (errorBoundReg << 1) + 1.U
            stateReg := State.validatePayload
          }.otherwise {
            payloadIndexReg := payloadIndexReg + 1.U
          }
        }
      }
    }
  }
}

object EmitQuantizedDenseMapBlockSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapBlockSerializer(16, 64),
    Array("--target-dir", "build/qsd_block_serializer_uint16")
  )
}

object EmitQuantizedDenseMapBlockParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapBlockParser(16, 64),
    Array("--target-dir", "build/qsd_block_parser_uint16")
  )
}
