/*
 * ReMoZ | spm | SparseMapBlockFormat
 *
 * Serializes raw-or-sparse records without retaining a frame-sized payload.
 * - Definitions: SparseMapBlockSerializer, SparseMapBlockParser,
 *   EmitSparseMapBlockSerializer.
 */

package modularhwcomp.formats.sparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes raw-or-sparse records without retaining a frame-sized payload.
  *
  * A record is `tag, itemCount, body`. Tag zero stores raw little-endian
  * values. Tag one stores `ceil(itemCount/8)` LSB-position bitmap bytes and
  * then the compact nonzero values. The last body byte carries frameEnd.
  */
class SparseMapBlockSerializer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val bitmapBytesMax = (maxBlockSize + 7) / 8
  private val bitmapIndexBits = math.max(1, log2Ceil(bitmapBytesMax))
  private val valueIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val valueByteBits = math.max(1, log2Ceil(sampleBytes))

  object State extends ChiselEnum {
    val idle, tag, length, bitmap, values = Value
  }

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SparseMapBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(State.idle)
  val blockReg = Reg(new SparseMapBlock(maxBlockSize, sampleBits))
  val bitmapIndexReg = RegInit(0.U(bitmapIndexBits.W))
  val valueIndexReg = RegInit(0.U(valueIndexBits.W))
  val valueByteIndexReg = RegInit(0.U(valueByteBits.W))

  val bitmapBytes = (blockReg.tag.itemCount + 7.U) >> 3
  val finalBitmapByte = bitmapIndexReg +& 1.U >= bitmapBytes
  val finalValueByte = valueByteIndexReg === (sampleBytes - 1).U &&
    valueIndexReg +& 1.U >= blockReg.valueCount

  val outputByte = WireDefault(0.U(8.W))
  val finalRecordByte = WireDefault(false.B)
  switch(stateReg) {
    is(State.tag) {
      outputByte := Mux(blockReg.raw, 0.U, 1.U)
    }
    is(State.length) {
      outputByte := blockReg.tag.itemCount
    }
    is(State.bitmap) {
      outputByte := (blockReg.bitmap >> (bitmapIndexReg << 3))(7, 0)
      finalRecordByte := finalBitmapByte && blockReg.valueCount === 0.U
    }
    is(State.values) {
      outputByte := (blockReg.values(valueIndexReg) >>
        (valueByteIndexReg << 3))(7, 0)
      finalRecordByte := finalValueByte
    }
  }

  io.in.ready := stateReg === State.idle
  io.out.valid := stateReg =/= State.idle
  io.out.bits.data := outputByte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    val bitmapPopulation = PopCount(io.in.bits.bitmap)
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SparseMapBlockSerializer: itemCount is outside the bounded block")
    assert((io.in.bits.bitmap >> io.in.bits.tag.itemCount) === 0.U,
      "SparseMapBlockSerializer: bitmap has bits above itemCount")
    when(io.in.bits.raw) {
      assert(io.in.bits.bitmap === 0.U &&
        io.in.bits.valueCount === io.in.bits.tag.itemCount,
        "SparseMapBlockSerializer: raw record metadata is inconsistent")
    }.otherwise {
      assert(io.in.bits.valueCount === bitmapPopulation,
        "SparseMapBlockSerializer: bitmap population differs from valueCount")
    }
    blockReg := io.in.bits
    bitmapIndexReg := 0.U
    valueIndexReg := 0.U
    valueByteIndexReg := 0.U
    stateReg := State.tag
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(State.tag) {
        stateReg := State.length
      }
      is(State.length) {
        when(blockReg.raw) {
          stateReg := State.values
        }.otherwise {
          stateReg := State.bitmap
        }
      }
      is(State.bitmap) {
        when(finalBitmapByte) {
          bitmapIndexReg := 0.U
          when(blockReg.valueCount === 0.U) {
            stateReg := State.idle
          }.otherwise {
            stateReg := State.values
          }
        }.otherwise {
          bitmapIndexReg := bitmapIndexReg + 1.U
        }
      }
      is(State.values) {
        when(valueByteIndexReg === (sampleBytes - 1).U) {
          valueByteIndexReg := 0.U
          when(valueIndexReg +& 1.U >= blockReg.valueCount) {
            valueIndexReg := 0.U
            stateReg := State.idle
          }.otherwise {
            valueIndexReg := valueIndexReg + 1.U
          }
        }.otherwise {
          valueByteIndexReg := valueByteIndexReg + 1.U
        }
      }
    }
  }
}

/** Validating inverse of [[SparseMapBlockSerializer]]. */
class SparseMapBlockParser(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val bitmapBytesMax = (maxBlockSize + 7) / 8
  private val bitmapIndexBits = math.max(1, log2Ceil(bitmapBytesMax))
  private val valueIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val valueByteBits = math.max(1, log2Ceil(sampleBytes))
  private val countBits = log2Ceil(maxBlockSize + 1)

  object State extends ChiselEnum {
    val idle, tag, length, bitmap, values, finalizeBlock, waitOutput = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseMapBlockParseConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SparseMapBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val blockSizeReg = RegInit(0.U(countBits.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val rawReg = RegInit(false.B)
  val lengthReg = RegInit(0.U(countBits.W))
  val bitmapReg = RegInit(0.U(maxBlockSize.W))
  val bitmapBytesReg = RegInit(0.U(log2Ceil(bitmapBytesMax + 1).W))
  val bitmapIndexReg = RegInit(0.U(bitmapIndexBits.W))
  val bitmapPopulationReg = RegInit(0.U(countBits.W))
  val valueCountReg = RegInit(0.U(countBits.W))
  val valueIndexReg = RegInit(0.U(valueIndexBits.W))
  val valueByteIndexReg = RegInit(0.U(valueByteBits.W))
  val valueAssembleReg = RegInit(0.U(sampleBits.W))
  val valuesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val lastBlockReg = RegInit(false.B)
  val outReg = Reg(new SparseMapBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedBitmap = bitmapReg |
    ((byte.asUInt << (bitmapIndexReg << 3))(maxBlockSize - 1, 0))
  val completedValue = valueAssembleReg |
    ((byte.asUInt << (valueByteIndexReg << 3))(sampleBits - 1, 0))
  val finalBitmapByte = bitmapIndexReg +& 1.U >= bitmapBytesReg
  val completedBitmapPopulation = bitmapPopulationReg +& PopCount(byte)
  val finalValueByte = valueByteIndexReg === (sampleBytes - 1).U &&
    valueIndexReg +& 1.U >= valueCountReg
  val recordEndsOnBitmap = stateReg === State.bitmap && finalBitmapByte &&
    completedBitmapPopulation === 0.U
  val recordEndsOnValue = stateReg === State.values && finalValueByte
  val recordEnds = recordEndsOnBitmap || recordEndsOnValue

  val badTag = stateReg === State.tag && byte =/= 0.U && byte =/= 1.U
  val badLength = stateReg === State.length &&
    (byte === 0.U || byte > blockSizeReg)
  val validFinalBitmapBits = lengthReg.pad(3)(2, 0)
  val badBitmapPadding = stateReg === State.bitmap && finalBitmapByte &&
    validFinalBitmapBits =/= 0.U &&
    (byte >> validFinalBitmapBits).orR
  val prematureEnd = io.in.bits.frameEnd && (
    stateReg === State.tag || stateReg === State.length ||
      (stateReg === State.bitmap && !recordEndsOnBitmap) ||
      (stateReg === State.values && !finalValueByte)
  )
  val wrongNonFinalLength = recordEnds && !io.in.bits.frameEnd &&
    lengthReg =/= blockSizeReg
  val malformed = io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
    badTag || badLength || badBitmapPadding || prematureEnd ||
    wrongNonFinalLength
  val consuming = stateReg === State.tag || stateReg === State.length ||
    stateReg === State.bitmap || stateReg === State.values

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
      "SparseMapBlockParser: blockSize is outside the bounded implementation")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    blockSizeReg := io.cfg.bits.blockSize
    blockIndexReg := 0.U
    stateReg := State.tag
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      blockIndexReg := 0.U
      stateReg := State.idle
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
      stateReg := State.tag
    }
  }

  when(stateReg === State.finalizeBlock) {
    outReg.tag.frameId := frameIdReg
    outReg.tag.blockIndex := blockIndexReg
    outReg.tag.itemCount := lengthReg
    outReg.tag.lastBlock := lastBlockReg
    outReg.raw := rawReg
    outReg.bitmap := Mux(rawReg, 0.U, bitmapReg)
    outReg.valueCount := valueCountReg
    outReg.values := valuesReg
    outValidReg := true.B
    stateReg := State.waitOutput
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      stateReg := State.idle
      blockIndexReg := 0.U
    }.otherwise {
      switch(stateReg) {
        is(State.tag) {
          rawReg := byte === 0.U
          bitmapReg := 0.U
          valueCountReg := 0.U
          bitmapPopulationReg := 0.U
          valueIndexReg := 0.U
          valueByteIndexReg := 0.U
          valueAssembleReg := 0.U
          valuesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
          stateReg := State.length
        }
        is(State.length) {
          val boundedLength = byte(countBits - 1, 0)
          lengthReg := boundedLength
          bitmapBytesReg := (boundedLength + 7.U) >> 3
          bitmapIndexReg := 0.U
          when(rawReg) {
            valueCountReg := boundedLength
            stateReg := State.values
          }.otherwise {
            stateReg := State.bitmap
          }
        }
        is(State.bitmap) {
          bitmapReg := completedBitmap
          bitmapPopulationReg := completedBitmapPopulation
          when(finalBitmapByte) {
            bitmapIndexReg := 0.U
            bitmapPopulationReg := 0.U
            valueCountReg := completedBitmapPopulation
            valueIndexReg := 0.U
            when(completedBitmapPopulation === 0.U) {
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeBlock
            }.otherwise {
              stateReg := State.values
            }
          }.otherwise {
            bitmapIndexReg := bitmapIndexReg + 1.U
          }
        }
        is(State.values) {
          valueAssembleReg := completedValue
          when(valueByteIndexReg === (sampleBytes - 1).U) {
            valuesReg(valueIndexReg) := completedValue
            valueAssembleReg := 0.U
            valueByteIndexReg := 0.U
            when(valueIndexReg +& 1.U >= valueCountReg) {
              valueIndexReg := 0.U
              lastBlockReg := io.in.bits.frameEnd
              stateReg := State.finalizeBlock
            }.otherwise {
              valueIndexReg := valueIndexReg + 1.U
            }
          }.otherwise {
            valueByteIndexReg := valueByteIndexReg + 1.U
          }
        }
      }
    }
  }
}

object EmitSparseMapBlockSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseMapBlockSerializer(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/sparsemap_block_serializer")
  )
}

object EmitSparseMapBlockParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseMapBlockParser(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/sparsemap_block_parser")
  )
}
