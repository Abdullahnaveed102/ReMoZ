/*
 * ReMoZ | blocking | BlockCollector
 *
 * Group annotated samples into blocks, including a short final block.
 * - Input: in (BlockSample), with block and frame boundaries.
 * - Output: out (SampleBlock), with the actual sample count.
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockSample, SampleBlock}

/**
  * Collects an annotated scalar block into a bounded SampleBlock record.
  *
  * On blockEnd, pushedSamples includes the sample accepted on this cycle.
  * Reading samplesReg alone would omit it. The output register holds the
  * samples and their count together while the consumer stalls, so a short
  * final block never exposes its padding as valid data.
  */
class BlockCollector(val sampleBits: Int = 32, val maxBlockSize: Int = 64) extends Module {
  require(sampleBits >= 1, "BlockCollector sampleBits must be positive")
  require(maxBlockSize >= 1, "BlockCollector maxBlockSize must be positive")

  private val countWidth = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new BlockSample(sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val samplesReg    = RegInit(VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W))))
  val countReg      = RegInit(0.U(countWidth.W))
  val frameIdReg    = RegInit(0.U(16.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val outValidReg   = RegInit(false.B)
  val outReg        = Reg(new SampleBlock(maxBlockSize, sampleBits))

  io.in.ready  := !outValidReg
  io.out.valid := outValidReg
  io.out.bits  := outReg

  val pushedSamples = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  for (index <- 0 until maxBlockSize) {
    pushedSamples(index) := Mux(countReg === index.U, io.in.bits.sample, samplesReg(index))
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val nextCount = countReg + 1.U

    assert(io.in.bits.blockStart === (countReg === 0.U),
      "BlockCollector: blockStart disagrees with the local item count")
    assert(nextCount <= maxBlockSize.U,
      "BlockCollector: input block exceeds maxBlockSize")
    when(io.in.bits.frameEnd) {
      assert(io.in.bits.blockEnd,
        "BlockCollector: the final frame sample must also end its block")
    }

    when(countReg === 0.U) {
      frameIdReg    := io.in.bits.frameId
      blockIndexReg := io.in.bits.blockIndex
    }.otherwise {
      assert(io.in.bits.frameId === frameIdReg && io.in.bits.blockIndex === blockIndexReg,
        "BlockCollector: frame or block identity changed inside a block")
    }

    samplesReg(countReg) := io.in.bits.sample
    countReg := nextCount

    when(io.in.bits.blockEnd) {
      outReg.tag.frameId    := Mux(countReg === 0.U, io.in.bits.frameId, frameIdReg)
      outReg.tag.blockIndex := Mux(countReg === 0.U, io.in.bits.blockIndex, blockIndexReg)
      outReg.tag.itemCount  := nextCount
      outReg.tag.lastBlock  := io.in.bits.frameEnd
      outReg.samples        := pushedSamples
      outValidReg           := true.B

      samplesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
      countReg   := 0.U
    }
  }
}
