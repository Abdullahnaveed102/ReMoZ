/*
 * ReMoZ | qsm | QuantizedSparseMapBlockFormat
 *
 * Serializes one selected `QSM1` block into the oracle-defined byte record.
 * - Definitions: QuantizedSparseMapBlockSerializer, QuantizedSparseMapBlockParser,
 *   EmitQuantizedSparseMapBlockSerializer.
 */

package modularhwcomp.formats.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one selected `QSM1` block into the oracle-defined byte record.
  *
  * Raw records are `mode, count, little-endian samples`. Dense records are
  * `mode, count, bitWidth, packed indices`; sparse records insert an LSB-first
  * position bitmap before their packed nonzero indices. Packed fields are
  * LSB-first and must have canonical zero padding above their active bit count.
  */
class QuantizedSparseMapBlockSerializer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val maxPayloadBits = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val bitmapBytesMax = (maxBlockSize + 7) / 8
  private val bitmapIndexBits = math.max(1, log2Ceil(bitmapBytesMax))
  private val rawIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val rawByteBits = math.max(1, log2Ceil(sampleBytes))
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))

  object State extends ChiselEnum {
    val idle, mode, length, bitWidth, bitmap, rawValues, payload = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new QuantizedSparseMapBlock(maxBlockSize, sampleBits)
    ))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val bitmapIndexReg = RegInit(0.U(bitmapIndexBits.W))
  val rawIndexReg = RegInit(0.U(rawIndexBits.W))
  val rawByteReg = RegInit(0.U(rawByteBits.W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))

  val bitmapBytes = (blockReg.tag.itemCount + 7.U) >> 3
  val payloadBits = blockReg.valueCount * blockReg.bitWidth
  val payloadBytes = (payloadBits + 7.U) >> 3
  val finalBitmapByte = bitmapIndexReg +& 1.U >= bitmapBytes
  val finalRawByte = rawByteReg === (sampleBytes - 1).U &&
    rawIndexReg +& 1.U >= blockReg.tag.itemCount
  val finalPayloadByte = payloadIndexReg +& 1.U >= payloadBytes

  val outputByte = WireDefault(0.U(8.W))
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.mode) { outputByte := blockReg.mode }
    is(State.length) { outputByte := blockReg.tag.itemCount }
    is(State.bitWidth) {
      outputByte := blockReg.bitWidth
      finalRecordByte := blockReg.mode ===
        QuantizedSparseMapMode.DenseQuantized.U && payloadBytes === 0.U
    }
    is(State.bitmap) {
      outputByte := (blockReg.bitmap >> (bitmapIndexReg << 3))(7, 0)
    }
    is(State.rawValues) {
      outputByte := (blockReg.rawValues(rawIndexReg) >>
        (rawByteReg << 3))(7, 0)
      finalRecordByte := finalRawByte
    }
    is(State.payload) {
      outputByte := (blockReg.payload >> (payloadIndexReg << 3))(7, 0)
      finalRecordByte := finalPayloadByte
    }
  }

  io.in.ready := stateReg === State.idle
  io.out.valid := stateReg =/= State.idle
  io.out.bits.data := outputByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    val raw = io.in.bits.mode === QuantizedSparseMapMode.Raw.U
    val dense = io.in.bits.mode === QuantizedSparseMapMode.DenseQuantized.U
    val sparse = io.in.bits.mode === QuantizedSparseMapMode.SparseQuantized.U
    val bitmapPopulation = PopCount(io.in.bits.bitmap)
    val activePayloadBits = io.in.bits.valueCount * io.in.bits.bitWidth
    assert(raw || dense || sparse,
      "QSM1 serializer: unknown block mode")
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "QSM1 serializer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "QSM1 serializer: bit width exceeds the element width")
    assert((io.in.bits.bitmap >> io.in.bits.tag.itemCount) === 0.U,
      "QSM1 serializer: bitmap sets positions above itemCount")
    assert((io.in.bits.payload >> activePayloadBits) === 0.U,
      "QSM1 serializer: packed payload has nonzero padding")
    when(raw) {
      assert(io.in.bits.bitWidth === 0.U && io.in.bits.bitmap === 0.U &&
        io.in.bits.valueCount === io.in.bits.tag.itemCount &&
        io.in.bits.payload === 0.U,
        "QSM1 serializer: raw metadata is inconsistent")
    }
    when(dense) {
      assert(io.in.bits.bitmap === 0.U &&
        io.in.bits.valueCount === io.in.bits.tag.itemCount,
        "QSM1 serializer: dense metadata is inconsistent")
    }
    when(sparse) {
      assert(io.in.bits.bitWidth >= 1.U && io.in.bits.valueCount >= 1.U &&
        io.in.bits.valueCount === bitmapPopulation,
        "QSM1 serializer: sparse metadata is inconsistent")
    }
    blockReg := io.in.bits
    bitmapIndexReg := 0.U
    rawIndexReg := 0.U
    rawByteReg := 0.U
    payloadIndexReg := 0.U
    stateReg := State.mode
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.mode) { stateReg := State.length }
      is(State.length) {
        when(blockReg.mode === QuantizedSparseMapMode.Raw.U) {
          stateReg := State.rawValues
        }.otherwise {
          stateReg := State.bitWidth
        }
      }
      is(State.bitWidth) {
        when(blockReg.mode === QuantizedSparseMapMode.SparseQuantized.U) {
          stateReg := State.bitmap
        }.elsewhen(payloadBytes === 0.U) {
          stateReg := State.idle
        }.otherwise {
          stateReg := State.payload
        }
      }
      is(State.bitmap) {
        when(finalBitmapByte) {
          bitmapIndexReg := 0.U
          stateReg := State.payload
        }.otherwise {
          bitmapIndexReg := bitmapIndexReg + 1.U
        }
      }
      is(State.rawValues) {
        when(rawByteReg === (sampleBytes - 1).U) {
          rawByteReg := 0.U
          when(rawIndexReg +& 1.U >= blockReg.tag.itemCount) {
            rawIndexReg := 0.U
            stateReg := State.idle
          }.otherwise {
            rawIndexReg := rawIndexReg + 1.U
          }
        }.otherwise {
          rawByteReg := rawByteReg + 1.U
        }
      }
      is(State.payload) {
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

/** Strict structural and quantizer-range inverse of the QSM1 block writer. */
class QuantizedSparseMapBlockParser(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val maxPayloadBits = maxBlockSize * sampleBits
  private val maxPayloadBytes = (maxPayloadBits + 7) / 8
  private val bitmapBytesMax = (maxBlockSize + 7) / 8
  private val countBits = log2Ceil(maxBlockSize + 1)
  private val bitmapIndexBits = math.max(1, log2Ceil(bitmapBytesMax))
  private val rawIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val rawByteBits = math.max(1, log2Ceil(sampleBytes))
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))
  private val validateIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val validateBitIndexBits = math.max(1, log2Ceil(sampleBits))
  private val validateNumeratorBits = sampleBits + 34
  private val maximumValue = ((BigInt(1) << sampleBits) - 1).U(33.W)
  private val maximumError = (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  object State extends ChiselEnum {
    val idle, mode, length, bitWidth, bitmap, rawValues, payload,
      validatePayload, validateRange, finalizeBlock, waitOutput = Value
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
  val modeReg = RegInit(0.U(2.W))
  val lengthReg = RegInit(0.U(countBits.W))
  val bitWidthReg = RegInit(0.U(log2Ceil(sampleBits + 1).W))
  val bitmapReg = RegInit(0.U(maxBlockSize.W))
  val bitmapBytesReg = RegInit(0.U(log2Ceil(bitmapBytesMax + 1).W))
  val bitmapIndexReg = RegInit(0.U(bitmapIndexBits.W))
  val bitmapPopulationReg = RegInit(0.U(countBits.W))
  val valueCountReg = RegInit(0.U(countBits.W))
  val rawValuesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val rawIndexReg = RegInit(0.U(rawIndexBits.W))
  val rawByteReg = RegInit(0.U(rawByteBits.W))
  val rawAssembleReg = RegInit(0.U(sampleBits.W))
  val payloadReg = RegInit(0.U(maxPayloadBits.W))
  val payloadBitsReg = RegInit(0.U(log2Ceil(maxPayloadBits + 1).W))
  val payloadBytesReg = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  val payloadIndexReg = RegInit(0.U(payloadIndexBits.W))
  val validateIndexReg = RegInit(0.U(validateIndexBits.W))
  // Validation walks the payload a bit at a time. Keeping a separate shift
  // register avoids a data-dependent barrel shift across maxPayloadBits in
  // every validation cycle, while payloadReg still preserves the exact block.
  val validationPayloadShiftReg = RegInit(0.U(maxPayloadBits.W))
  val validationCodeBitIndexReg = RegInit(0.U(validateBitIndexBits.W))
  // The range numerator is accumulated from shifted quantization steps. This
  // is mathematically identical to code * (2E + 1), but replaces a long DSP
  // multiply/control path with one bounded registered add per payload bit.
  val validationNumeratorReg = RegInit(0.U(validateNumeratorBits.W))
  val validationWeightedStepReg = RegInit(0.U(validateNumeratorBits.W))
  val validationNonzeroReg = RegInit(false.B)
  val lastBlockReg = RegInit(false.B)
  val outReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val expectedLength = Mux(
    remainingReg > blockSizeReg, blockSizeReg, remainingReg(countBits - 1, 0)
  )
  val completedBitmap = bitmapReg |
    ((byte.asUInt << (bitmapIndexReg << 3))(maxBlockSize - 1, 0))
  val completedBitmapPopulation = bitmapPopulationReg +& PopCount(byte)
  val completedRaw = rawAssembleReg |
    ((byte.asUInt << (rawByteReg << 3))(sampleBits - 1, 0))
  val finalBitmapByte = bitmapIndexReg +& 1.U >= bitmapBytesReg
  val completedPayload = payloadReg |
    ((byte.asUInt << (payloadIndexReg << 3))(maxPayloadBits - 1, 0))
  val finalRawByte = rawByteReg === (sampleBytes - 1).U &&
    rawIndexReg +& 1.U >= lengthReg
  val finalPayloadByte = payloadIndexReg +& 1.U >= payloadBytesReg
  val widthPayloadBits = lengthReg * byte
  val widthPayloadBytes = (widthPayloadBits + 7.U) >> 3
  val denseEndsOnWidth = stateReg === State.bitWidth &&
    modeReg === QuantizedSparseMapMode.DenseQuantized.U &&
    widthPayloadBytes === 0.U
  val recordEnds = denseEndsOnWidth ||
    (stateReg === State.rawValues && finalRawByte) ||
    (stateReg === State.payload && finalPayloadByte)
  val expectedFrameEnd = recordEnds && remainingReg === lengthReg

  val invalidModeByte = byte =/= QuantizedSparseMapMode.Raw.U &&
    byte =/= QuantizedSparseMapMode.DenseQuantized.U &&
    byte =/= QuantizedSparseMapMode.SparseQuantized.U
  val invalidLengthByte = byte =/= expectedLength
  val invalidWidthByte = byte > sampleBits.U ||
    (modeReg === QuantizedSparseMapMode.SparseQuantized.U && byte === 0.U)
  val validFinalBitmapBits = lengthReg.pad(3)(2, 0)
  val invalidBitmapPadding = finalBitmapByte &&
    validFinalBitmapBits =/= 0.U && (byte >> validFinalBitmapBits).orR
  val validFinalPayloadBits = payloadBitsReg.pad(3)(2, 0)
  val invalidPayloadPadding = finalPayloadByte &&
    validFinalPayloadBits =/= 0.U && (byte >> validFinalPayloadBits).orR

  // Decode only the check owned by the active state. This preserves the
  // malformed-stream contract while preventing every byte-dependent check
  // from being ORed onto every parser register enable.
  val invalidStateByte = MuxCase(false.B, Seq(
    (stateReg === State.mode) -> invalidModeByte,
    (stateReg === State.length) -> invalidLengthByte,
    (stateReg === State.bitWidth) -> invalidWidthByte,
    (stateReg === State.bitmap) -> invalidBitmapPadding,
    (stateReg === State.payload) -> invalidPayloadPadding
  ))
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    io.in.bits.frameEnd =/= expectedFrameEnd || invalidStateByte
  val consuming = stateReg === State.mode || stateReg === State.length ||
    stateReg === State.bitWidth || stateReg === State.bitmap ||
    stateReg === State.rawValues || stateReg === State.payload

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
      "QSM1 parser: blockSize is outside the bounded implementation")
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "QSM1 parser: error bound is outside the unsigned domain")
    assert(io.cfg.bits.sourceItemCount >= 1.U,
      "QSM1 parser: empty frames end at the header and have no block config")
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
    val weightedAddend = Mux(
      payloadBit, validationWeightedStepReg, 0.U(validateNumeratorBits.W)
    )
    val nextNumerator = validationNumeratorReg +& weightedAddend
    val nextNonzero = validationNonzeroReg || payloadBit
    val finalCodeBit = validationCodeBitIndexReg +& 1.U >= bitWidthReg
    validationPayloadShiftReg := validationPayloadShiftReg >> 1
    when(finalCodeBit) {
      validationCodeBitIndexReg := 0.U
      validationNumeratorReg := nextNumerator
      validationNonzeroReg := nextNonzero
      stateReg := State.validateRange
    }.otherwise {
      validationCodeBitIndexReg := validationCodeBitIndexReg + 1.U
      validationNumeratorReg := nextNumerator
      validationWeightedStepReg := validationWeightedStepReg << 1
      validationNonzeroReg := nextNonzero
    }
  }

  // Range comparison has its own cycle so neither its decision nor the error
  // recovery fanout extends the shift/add accumulation path above.
  when(stateReg === State.validateRange) {
    val quantStep = (errorBoundReg << 1) + 1.U
    val legalMaximumNumerator = maximumValue +& errorBoundReg
    val legalIndex = validationNumeratorReg <= legalMaximumNumerator
    val illegalSparseZero = modeReg ===
      QuantizedSparseMapMode.SparseQuantized.U && !validationNonzeroReg
    when(!legalIndex || illegalSparseZero) {
      configuredReg := false.B
      stateReg := State.idle
      blockIndexReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
    }.elsewhen(validateIndexReg +& 1.U >= valueCountReg) {
      validateIndexReg := 0.U
      validationNumeratorReg := 0.U
      validationWeightedStepReg := quantStep
      validationNonzeroReg := false.B
      stateReg := State.finalizeBlock
    }.otherwise {
      validateIndexReg := validateIndexReg + 1.U
      validationNumeratorReg := 0.U
      validationWeightedStepReg := quantStep
      validationNonzeroReg := false.B
      stateReg := State.validatePayload
    }
  }

  when(stateReg === State.finalizeBlock) {
    outReg.tag.frameId := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount := lengthReg
    outReg.tag.lastBlock := lastBlockReg
    outReg.mode := modeReg
    outReg.bitWidth := Mux(
      modeReg === QuantizedSparseMapMode.Raw.U, 0.U, bitWidthReg
    )
    outReg.bitmap := Mux(
      modeReg === QuantizedSparseMapMode.SparseQuantized.U, bitmapReg, 0.U
    )
    outReg.valueCount := valueCountReg
    outReg.rawValues := rawValuesReg
    outReg.payload := Mux(
      modeReg === QuantizedSparseMapMode.Raw.U, 0.U, payloadReg
    )
    outValidReg := true.B
    stateReg := State.waitOutput
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      stateReg := State.idle
      blockIndexReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      switch(stateReg) {
        is(State.mode) {
          modeReg := byte(1, 0)
          lengthReg := 0.U
          bitWidthReg := 0.U
          bitmapReg := 0.U
          bitmapPopulationReg := 0.U
          valueCountReg := 0.U
          rawValuesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
          rawIndexReg := 0.U
          rawByteReg := 0.U
          rawAssembleReg := 0.U
          payloadReg := 0.U
          payloadBitsReg := 0.U
          payloadBytesReg := 0.U
          payloadIndexReg := 0.U
          validateIndexReg := 0.U
          validationPayloadShiftReg := 0.U
          validationCodeBitIndexReg := 0.U
          validationNumeratorReg := 0.U
          validationWeightedStepReg := 0.U
          validationNonzeroReg := false.B
          stateReg := State.length
        }
        is(State.length) {
          val boundedLength = byte(countBits - 1, 0)
          lengthReg := boundedLength
          when(modeReg === QuantizedSparseMapMode.Raw.U) {
            valueCountReg := boundedLength
            stateReg := State.rawValues
          }.otherwise {
            stateReg := State.bitWidth
          }
        }
        is(State.bitWidth) {
          val boundedWidth = byte(log2Ceil(sampleBits + 1) - 1, 0)
          bitWidthReg := boundedWidth
          when(modeReg === QuantizedSparseMapMode.DenseQuantized.U) {
            valueCountReg := lengthReg
            payloadBitsReg := widthPayloadBits
            payloadBytesReg := widthPayloadBytes
            when(widthPayloadBytes === 0.U) {
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeBlock
            }.otherwise {
              stateReg := State.payload
            }
          }.otherwise {
            bitmapBytesReg := (lengthReg + 7.U) >> 3
            bitmapIndexReg := 0.U
            stateReg := State.bitmap
          }
        }
        is(State.bitmap) {
          bitmapReg := completedBitmap
          bitmapPopulationReg := completedBitmapPopulation
          when(finalBitmapByte) {
            bitmapIndexReg := 0.U
            when(completedBitmapPopulation === 0.U) {
              configuredReg := false.B
              stateReg := State.idle
              blockIndexReg := 0.U
              errorValidReg := true.B
            }.otherwise {
              valueCountReg := completedBitmapPopulation
              payloadBitsReg := completedBitmapPopulation * bitWidthReg
              payloadBytesReg :=
                (completedBitmapPopulation * bitWidthReg + 7.U) >> 3
              payloadIndexReg := 0.U
              stateReg := State.payload
            }
          }.otherwise {
            bitmapIndexReg := bitmapIndexReg + 1.U
          }
        }
        is(State.rawValues) {
          rawAssembleReg := completedRaw
          when(rawByteReg === (sampleBytes - 1).U) {
            rawValuesReg(rawIndexReg) := completedRaw
            rawAssembleReg := 0.U
            rawByteReg := 0.U
            when(rawIndexReg +& 1.U >= lengthReg) {
              rawIndexReg := 0.U
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeBlock
            }.otherwise {
              rawIndexReg := rawIndexReg + 1.U
            }
          }.otherwise {
            rawByteReg := rawByteReg + 1.U
          }
        }
        is(State.payload) {
          payloadReg := completedPayload
          when(finalPayloadByte) {
            payloadIndexReg := 0.U
            lastBlockReg := io.in.bits.frameEnd
            validateIndexReg := 0.U
            validationPayloadShiftReg := completedPayload
            validationCodeBitIndexReg := 0.U
            validationNumeratorReg := 0.U
            validationWeightedStepReg := (errorBoundReg << 1) + 1.U
            validationNonzeroReg := false.B
            stateReg := State.validatePayload
          }.otherwise {
            payloadIndexReg := payloadIndexReg + 1.U
          }
        }
      }
    }
  }
}

object EmitQuantizedSparseMapBlockSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapBlockSerializer(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/qsm_block_serializer")
  )
}

object EmitQuantizedSparseMapBlockParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapBlockParser(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/qsm_block_parser")
  )
}
