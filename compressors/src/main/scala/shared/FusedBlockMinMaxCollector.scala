/*
 * ReMoZ | experiments | FusedBlockMinMaxCollector
 *
 * - Input: in (BlockSample).
 * - Output: out (MinMaxBlock).
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockSample, MinMaxBlock}

/**
  * P3B direct-integration treatment for block collection and exact min/max.
  *
  * It consumes the same canonical `BlockSample` sequence as `BlockCollector`
  * and emits the same `MinMaxBlock` meaning as `SequentialBlockMinMax`. The
  * minimum and maximum are accumulated while samples enter the block, avoiding
  * the standardized intermediate `SampleBlock` transfer and the later replay
  * scan. The completed record remains registered and stable under backpressure.
  * This experiment is deliberately outside the public module catalog.
  */
class FusedBlockMinMaxCollector(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val signedData: Boolean = true
) extends Module {
  require(sampleBits >= 1,
    "FusedBlockMinMaxCollector sampleBits must be positive")
  require(maxBlockSize >= 1,
    "FusedBlockMinMaxCollector maxBlockSize must be positive")

  private val countWidth = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BlockSample(sampleBits)))
    val out = Decoupled(new MinMaxBlock(maxBlockSize, sampleBits))
  })

  private def less(left: UInt, right: UInt): Bool =
    if (signedData) left.asSInt < right.asSInt else left < right

  private def greater(left: UInt, right: UInt): Bool =
    if (signedData) left.asSInt > right.asSInt else left > right

  val samplesReg = RegInit(VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W))))
  val countReg = RegInit(0.U(countWidth.W))
  val frameIdReg = RegInit(0.U(16.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val minimumReg = Reg(UInt(sampleBits.W))
  val maximumReg = Reg(UInt(sampleBits.W))
  val outValidReg = RegInit(false.B)
  val outReg = Reg(new MinMaxBlock(maxBlockSize, sampleBits))

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  val pushedSamples = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  for (index <- 0 until maxBlockSize) {
    pushedSamples(index) :=
      Mux(countReg === index.U, io.in.bits.sample, samplesReg(index))
  }

  val firstSample = countReg === 0.U
  val nextMinimum = Mux(
    firstSample || less(io.in.bits.sample, minimumReg),
    io.in.bits.sample,
    minimumReg
  )
  val nextMaximum = Mux(
    firstSample || greater(io.in.bits.sample, maximumReg),
    io.in.bits.sample,
    maximumReg
  )

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val nextCount = countReg + 1.U

    assert(io.in.bits.blockStart === firstSample,
      "FusedBlockMinMaxCollector: blockStart disagrees with local count")
    assert(nextCount <= maxBlockSize.U,
      "FusedBlockMinMaxCollector: input block exceeds maxBlockSize")
    when(io.in.bits.frameEnd) {
      assert(io.in.bits.blockEnd,
        "FusedBlockMinMaxCollector: final frame sample must end its block")
    }

    when(firstSample) {
      frameIdReg := io.in.bits.frameId
      blockIndexReg := io.in.bits.blockIndex
    }.otherwise {
      assert(
        io.in.bits.frameId === frameIdReg &&
          io.in.bits.blockIndex === blockIndexReg,
        "FusedBlockMinMaxCollector: identity changed inside a block"
      )
    }

    samplesReg(countReg) := io.in.bits.sample
    minimumReg := nextMinimum
    maximumReg := nextMaximum
    countReg := nextCount

    when(io.in.bits.blockEnd) {
      outReg.tag.frameId := Mux(firstSample, io.in.bits.frameId, frameIdReg)
      outReg.tag.blockIndex :=
        Mux(firstSample, io.in.bits.blockIndex, blockIndexReg)
      outReg.tag.itemCount := nextCount
      outReg.tag.lastBlock := io.in.bits.frameEnd
      outReg.samples := pushedSamples
      outReg.min := nextMinimum
      outReg.max := nextMaximum
      outValidReg := true.B

      samplesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
      countReg := 0.U
    }
  }
}
