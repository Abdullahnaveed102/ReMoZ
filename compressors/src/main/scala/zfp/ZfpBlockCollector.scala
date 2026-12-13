/*
 * ReMoZ | zfp | ZfpBlockCollector
 *
 * - Input: in (BlockSample).
 * - Output: out (ZfpInt32SpatialBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockSample, ZfpInt32SpatialBlock}

/**
  * Collects the annotated scalar stream into zfp's fixed four-sample 1D block.
  *
  * A non-final block must contain exactly four samples.  The final partial block
  * uses the reference codec's symmetric padding:
  *
  *   [a]       -> [a, a, a, a]
  *   [a, b]    -> [a, b, b, a]
  *   [a, b, c] -> [a, b, c, a]
  *
  * The real count remains in the block tag so the inverse expander never emits
  * padding.  The completed block is retained unchanged under backpressure.
  */
class ZfpBlockCollector extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new BlockSample(32)))
    val out = Decoupled(new ZfpInt32SpatialBlock)
  })

  val valuesReg     = RegInit(VecInit(Seq.fill(4)(0.U(32.W))))
  val countReg      = RegInit(0.U(3.W))
  val frameIdReg    = RegInit(0.U(16.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val outReg        = Reg(new ZfpInt32SpatialBlock)
  val outValidReg   = RegInit(false.B)

  io.in.ready  := !outValidReg
  io.out.valid := outValidReg
  io.out.bits  := outReg

  val pushedValues = Wire(Vec(4, UInt(32.W)))
  for (lane <- 0 until 4) {
    pushedValues(lane) := Mux(countReg === lane.U, io.in.bits.sample, valuesReg(lane))
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val nextCount = countReg + 1.U

    assert(io.in.bits.blockStart === (countReg === 0.U),
      "ZfpBlockCollector: blockStart disagrees with the local lane count")
    assert(nextCount <= 4.U,
      "ZfpBlockCollector: a zfp 1D int32 block cannot exceed four samples")
    assert(!io.in.bits.frameEnd || io.in.bits.blockEnd,
      "ZfpBlockCollector: the final frame sample must end its block")
    assert(!io.in.bits.blockEnd || nextCount === 4.U || io.in.bits.frameEnd,
      "ZfpBlockCollector: only the final zfp block may be partial")
    assert(nextCount =/= 4.U || io.in.bits.blockEnd,
      "ZfpBlockCollector: every fourth sample must end the zfp block")

    when(countReg === 0.U) {
      frameIdReg    := io.in.bits.frameId
      blockIndexReg := io.in.bits.blockIndex
    }.otherwise {
      assert(io.in.bits.frameId === frameIdReg && io.in.bits.blockIndex === blockIndexReg,
        "ZfpBlockCollector: frame or block identity changed inside a block")
    }

    valuesReg(countReg) := io.in.bits.sample
    countReg := nextCount

    when(io.in.bits.blockEnd) {
      val first = pushedValues(0)

      outReg.tag.frameId    := Mux(countReg === 0.U, io.in.bits.frameId, frameIdReg)
      outReg.tag.blockIndex := Mux(countReg === 0.U, io.in.bits.blockIndex, blockIndexReg)
      outReg.tag.itemCount  := nextCount
      outReg.tag.lastBlock  := io.in.bits.frameEnd
      outReg.values(0)      := first
      outReg.values(1)      := Mux(nextCount >= 2.U, pushedValues(1), first)
      outReg.values(2)      := Mux(
        nextCount >= 3.U,
        pushedValues(2),
        Mux(nextCount === 2.U, pushedValues(1), first)
      )
      outReg.values(3)      := Mux(nextCount === 4.U, pushedValues(3), first)
      outValidReg           := true.B

      valuesReg := VecInit(Seq.fill(4)(0.U(32.W)))
      countReg  := 0.U
    }
  }
}

object EmitZfpBlockCollector extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpBlockCollector,
    Array("--target-dir", "build/zfp_block_collector")
  )
}
