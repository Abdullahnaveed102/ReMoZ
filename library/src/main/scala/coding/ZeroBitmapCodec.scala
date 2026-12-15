/*
 * ReMoZ | coding | ZeroBitmapCompactor, ZeroBitmapJoiner, ZeroBitmapSplitter
 *
 * Separate nonzero values from their positions without changing their order.
 * - The compactor leaves the storage mode to the caller.
 * - The splitter chooses raw or bitmap storage; the joiner restores the block.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{SampleBlock, SparseMapBlock, ZeroCompactedBlock}

/**
  * Stably compacts the nonzero values of a retained block without choosing an
  * external encoding mode.
  *
  * One position is inspected per cycle. The bounded sequential implementation
  * avoids a wide prefix network and leaves raw/sparse/dense selection to the
  * consuming codec. Output state is held under backpressure and inactive value
  * lanes are canonical zero, which makes the record safe to compare in tests.
  */
class ZeroBitmapCompactor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 1)
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val indexBits = math.max(1, log2Ceil(maxBlockSize))
  private val countBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new ZeroCompactedBlock(maxBlockSize, sampleBits))
  })

  val busyReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val blockReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val scanIndexReg = RegInit(0.U(indexBits.W))
  val bitmapReg = RegInit(0.U(maxBlockSize.W))
  val valueCountReg = RegInit(0.U(countBits.W))
  val valuesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val outReg = Reg(new ZeroCompactedBlock(maxBlockSize, sampleBits))

  io.in.ready := !busyReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "ZeroBitmapCompactor: itemCount is outside the bounded block")
    blockReg := io.in.bits
    scanIndexReg := 0.U
    bitmapReg := 0.U
    valueCountReg := 0.U
    valuesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    busyReg := true.B
  }

  val currentValue = blockReg.samples(scanIndexReg)
  val currentNonZero = currentValue =/= 0.U
  val bitmapWithCurrent = bitmapReg |
    (currentNonZero.asUInt << scanIndexReg)(maxBlockSize - 1, 0)
  val countWithCurrent = valueCountReg + currentNonZero.asUInt
  val finalSample = scanIndexReg +& 1.U >= blockReg.tag.itemCount

  when(busyReg) {
    bitmapReg := bitmapWithCurrent
    valueCountReg := countWithCurrent
    when(currentNonZero) {
      valuesReg(valueCountReg) := currentValue
    }

    when(finalSample) {
      val completedValues = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
      completedValues := valuesReg
      when(currentNonZero) {
        completedValues(valueCountReg) := currentValue
      }
      outReg.tag := blockReg.tag
      outReg.bitmap := bitmapWithCurrent
      outReg.valueCount := countWithCurrent
      outReg.values := completedValues
      busyReg := false.B
      outValidReg := true.B
      scanIndexReg := 0.U
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }
}

/**
  * Converts a retained sample block into its smallest raw-or-zero-bitmap form.
  *
  * One sample is scanned per cycle. This bounded sequential schedule avoids a
  * 64-lane prefix compaction network and keeps the reusable primitive friendly
  * to the project's 300 MHz target. Sparse mode is selected only when bitmap
  * bytes plus exact nonzero values are strictly smaller than raw values; ties
  * deliberately remain raw.
  */
class ZeroBitmapSplitter(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 8 && sampleBits % 8 == 0)
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val indexBits = math.max(1, log2Ceil(maxBlockSize))
  private val countBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SparseMapBlock(maxBlockSize, sampleBits))
  })

  val busyReg = RegInit(false.B)
  val decideReg = RegInit(false.B)
  val finalizeReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val blockReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val scanIndexReg = RegInit(0.U(indexBits.W))
  val bitmapReg = RegInit(0.U(maxBlockSize.W))
  val nonZeroCountReg = RegInit(0.U(countBits.W))
  val compactValuesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val sparseChoiceReg = RegInit(false.B)
  val outReg = Reg(new SparseMapBlock(maxBlockSize, sampleBits))

  io.in.ready := !busyReg && !decideReg && !finalizeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "ZeroBitmapSplitter: itemCount is outside the bounded block")
    blockReg := io.in.bits
    scanIndexReg := 0.U
    bitmapReg := 0.U
    nonZeroCountReg := 0.U
    busyReg := true.B
  }

  val currentValue = blockReg.samples(scanIndexReg)
  val currentNonZero = currentValue =/= 0.U
  val nextBitmap = bitmapReg |
    (currentNonZero.asUInt << scanIndexReg)(maxBlockSize - 1, 0)
  val nextNonZeroCount = nonZeroCountReg + currentNonZero.asUInt

  val finalSample = scanIndexReg +& 1.U >= blockReg.tag.itemCount
  val bitmapBytes = (blockReg.tag.itemCount + 7.U) >> 3
  val sparsePayloadBytes = bitmapBytes + nonZeroCountReg * sampleBytes.U
  val rawPayloadBytes = blockReg.tag.itemCount * sampleBytes.U
  val useSparse = sparsePayloadBytes < rawPayloadBytes

  when(decideReg) {
    outReg.tag := blockReg.tag
    outReg.raw := !useSparse
    outReg.bitmap := Mux(useSparse, bitmapReg, 0.U)
    outReg.valueCount := Mux(
      useSparse,
      nonZeroCountReg,
      blockReg.tag.itemCount(countBits - 1, 0)
    )
    sparseChoiceReg := useSparse
    decideReg := false.B
    finalizeReg := true.B
  }

  when(finalizeReg) {
    // The registered decision/finalize boundaries remove the dynamic final
    // compaction write from the wide sparse/raw output-selection path. They
    // change latency only; the Decoupled contract and block bytes stay exact.
    outReg.values := Mux(sparseChoiceReg, compactValuesReg, blockReg.samples)
    finalizeReg := false.B
    outValidReg := true.B
  }

  when(busyReg) {
    bitmapReg := nextBitmap
    nonZeroCountReg := nextNonZeroCount
    when(currentNonZero) {
      compactValuesReg(nonZeroCountReg) := currentValue
    }

    when(finalSample) {
      busyReg := false.B
      decideReg := true.B
      scanIndexReg := 0.U
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }
}

/**
  * Reconstructs a complete sample block from a validated SparseMap record.
  *
  * Expansion also processes one source position per cycle, avoiding a dynamic
  * prefix-selection network. The result is held as one normal `SampleBlock`,
  * so existing block expanders and downstream transforms need no special case.
  */
class ZeroBitmapJoiner(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 8 && sampleBits % 8 == 0)
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val indexBits = math.max(1, log2Ceil(maxBlockSize))
  private val countBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SparseMapBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val busyReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val blockReg = Reg(new SparseMapBlock(maxBlockSize, sampleBits))
  val positionReg = RegInit(0.U(indexBits.W))
  val valueIndexReg = RegInit(0.U(countBits.W))
  val samplesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val outReg = Reg(new SampleBlock(maxBlockSize, sampleBits))

  io.in.ready := !busyReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val bitmapCount = PopCount(io.in.bits.bitmap)
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "ZeroBitmapJoiner: itemCount is outside the bounded block")
    assert((io.in.bits.bitmap >> io.in.bits.tag.itemCount) === 0.U,
      "ZeroBitmapJoiner: bitmap has set bits above itemCount")
    when(io.in.bits.raw) {
      assert(io.in.bits.bitmap === 0.U &&
        io.in.bits.valueCount === io.in.bits.tag.itemCount,
        "ZeroBitmapJoiner: raw metadata is inconsistent")
    }.otherwise {
      assert(io.in.bits.valueCount === bitmapCount,
        "ZeroBitmapJoiner: sparse value count differs from bitmap population")
    }
    blockReg := io.in.bits
    positionReg := 0.U
    valueIndexReg := 0.U
    busyReg := true.B
  }

  val positionPresent = blockReg.bitmap(positionReg)
  val reconstructed = Mux(
    blockReg.raw,
    blockReg.values(positionReg),
    Mux(positionPresent, blockReg.values(valueIndexReg), 0.U)
  )
  val samplesWithCurrent = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  samplesWithCurrent := samplesReg
  samplesWithCurrent(positionReg) := reconstructed
  val finalPosition = positionReg +& 1.U >= blockReg.tag.itemCount

  when(busyReg) {
    samplesReg(positionReg) := reconstructed
    when(!blockReg.raw && positionPresent) {
      valueIndexReg := valueIndexReg + 1.U
    }
    when(finalPosition) {
      outReg.tag := blockReg.tag
      outReg.samples := samplesWithCurrent
      busyReg := false.B
      outValidReg := true.B
      positionReg := 0.U
    }.otherwise {
      positionReg := positionReg + 1.U
    }
  }
}

object EmitZeroBitmapSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroBitmapSplitter(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/zero_bitmap_splitter")
  )
}

object EmitZeroBitmapCompactor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroBitmapCompactor(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/zero_bitmap_compactor")
  )
}

object EmitZeroBitmapJoiner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroBitmapJoiner(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/zero_bitmap_joiner")
  )
}
