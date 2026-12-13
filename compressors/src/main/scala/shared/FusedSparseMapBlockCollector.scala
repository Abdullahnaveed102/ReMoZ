/*
 * ReMoZ | experiments | FusedSparseMapBlockCollector
 *
 * - Input: in (BlockSample).
 * - Output: out (SparseMapBlock).
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockSample, SparseMapBlock}

/**
  * P3C direct-integration treatment for block collection and zero-map choice.
  *
  * Samples, their position bitmap, and the stable nonzero prefix are collected
  * in one pass. At block end the canonical SPM1 rule selects sparse only when
  * bitmap plus exact values is strictly smaller than raw; raw wins ties. The
  * output has the same meaning as `ZeroBitmapSplitter` and is held under
  * backpressure. This experiment is outside the public module catalog.
  */
class FusedSparseMapBlockCollector(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 8 && sampleBits % 8 == 0)
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val sampleBytes = sampleBits / 8
  private val countBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BlockSample(sampleBits)))
    val out = Decoupled(new SparseMapBlock(maxBlockSize, sampleBits))
  })

  val samplesReg = RegInit(VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W))))
  val compactValuesReg =
    RegInit(VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W))))
  val countReg = RegInit(0.U(countBits.W))
  val nonZeroCountReg = RegInit(0.U(countBits.W))
  val bitmapReg = RegInit(0.U(maxBlockSize.W))
  val frameIdReg = RegInit(0.U(16.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val outValidReg = RegInit(false.B)
  val outReg = Reg(new SparseMapBlock(maxBlockSize, sampleBits))

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  val firstSample = countReg === 0.U
  val currentNonZero = io.in.bits.sample =/= 0.U
  val nextCount = countReg + 1.U
  val nextNonZeroCount = nonZeroCountReg + currentNonZero.asUInt
  val nextBitmap = bitmapReg |
    (currentNonZero.asUInt << countReg)(maxBlockSize - 1, 0)

  val pushedSamples = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  val pushedCompactValues = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  pushedSamples := samplesReg
  pushedSamples(countReg) := io.in.bits.sample
  pushedCompactValues := compactValuesReg
  when(currentNonZero) {
    pushedCompactValues(nonZeroCountReg) := io.in.bits.sample
  }

  val bitmapBytes = (nextCount + 7.U) >> 3
  val sparsePayloadBytes = bitmapBytes + nextNonZeroCount * sampleBytes.U
  val rawPayloadBytes = nextCount * sampleBytes.U
  val useSparse = sparsePayloadBytes < rawPayloadBytes

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    assert(io.in.bits.blockStart === firstSample,
      "FusedSparseMapBlockCollector: blockStart disagrees with local count")
    assert(nextCount <= maxBlockSize.U,
      "FusedSparseMapBlockCollector: input block exceeds maxBlockSize")
    when(io.in.bits.frameEnd) {
      assert(io.in.bits.blockEnd,
        "FusedSparseMapBlockCollector: final sample must end its block")
    }

    when(firstSample) {
      frameIdReg := io.in.bits.frameId
      blockIndexReg := io.in.bits.blockIndex
    }.otherwise {
      assert(
        io.in.bits.frameId === frameIdReg &&
          io.in.bits.blockIndex === blockIndexReg,
        "FusedSparseMapBlockCollector: identity changed inside a block"
      )
    }

    samplesReg(countReg) := io.in.bits.sample
    when(currentNonZero) {
      compactValuesReg(nonZeroCountReg) := io.in.bits.sample
    }
    bitmapReg := nextBitmap
    nonZeroCountReg := nextNonZeroCount
    countReg := nextCount

    when(io.in.bits.blockEnd) {
      outReg.tag.frameId := Mux(firstSample, io.in.bits.frameId, frameIdReg)
      outReg.tag.blockIndex :=
        Mux(firstSample, io.in.bits.blockIndex, blockIndexReg)
      outReg.tag.itemCount := nextCount
      outReg.tag.lastBlock := io.in.bits.frameEnd
      outReg.raw := !useSparse
      outReg.bitmap := Mux(useSparse, nextBitmap, 0.U)
      outReg.valueCount := Mux(useSparse, nextNonZeroCount, nextCount)
      outReg.values := Mux(useSparse, pushedCompactValues, pushedSamples)
      outValidReg := true.B

      samplesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
      compactValuesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
      countReg := 0.U
      nonZeroCountReg := 0.U
      bitmapReg := 0.U
    }
  }
}
