/*
 * ReMoZ | szp | SzpMagnitudeBitWidthSequential
 *
 * - Input: in (SzpSignMagnitudeBlock).
 * - Output: out (SzpAnalyzedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Cycle-oriented exact maximum-magnitude width detector for SZp blocks.
  *
  * The correctness baseline folds all block lanes through one linear maximum
  * chain. This candidate captures the atomic block, examines one magnitude per
  * cycle, and retains only the largest six-bit width seen so far. The output
  * block and zero-to-32 result are identical, while the per-cycle cone is
  * independent of maxBlockSize.
  */
class SzpMagnitudeBitWidthSequential(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val itemIndexBits = math.max(1, log2Ceil(maxBlockSize))
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignMagnitudeBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
  })

  val sIdle :: sScan :: sOutput :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val blockReg = Reg(new SzpSignMagnitudeBlock(maxBlockSize))
  val itemIndexReg = RegInit(0.U(itemIndexBits.W))
  val maximumWidthReg = RegInit(0.U(6.W))

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sOutput
  io.out.bits.tag := blockReg.tag
  io.out.bits.bitWidth := maximumWidthReg
  for (index <- 0 until maxBlockSize) {
    val active = index.U < blockReg.tag.itemCount
    io.out.bits.signs(index) :=
      Mux(active, blockReg.signs(index), false.B)
    io.out.bits.magnitudes(index) :=
      Mux(active, blockReg.magnitudes(index), 0.U)
  }

  when(io.in.fire) {
    assert(
      io.in.bits.tag.itemCount >= 1.U &&
        io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpMagnitudeBitWidthSequential: itemCount is outside the bounded block"
    )
    blockReg := io.in.bits
    itemIndexReg := 0.U
    maximumWidthReg := 0.U
    stateReg := sScan
  }

  when(stateReg === sScan) {
    val magnitude = blockReg.magnitudes(itemIndexReg)
    val sign = blockReg.signs(itemIndexReg)
    val itemWidth = WireDefault(0.U(6.W))
    for (bit <- 0 until 32) {
      when(magnitude(bit)) {
        itemWidth := (bit + 1).U
      }
    }
    val nextMaximum =
      Mux(itemWidth > maximumWidthReg, itemWidth, maximumWidthReg)

    assert(
      !(sign && magnitude === 0.U),
      "SzpMagnitudeBitWidthSequential: negative zero is noncanonical"
    )
    maximumWidthReg := nextMaximum
    // Avoid power-of-two wrap in a log2(maxBlockSize)-bit index.
    when(itemIndexReg === blockReg.tag.itemCount - 1.U) {
      stateReg := sOutput
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/** Keeps baseline and sequential detectors behind one atomic block contract. */
class SzpMagnitudeBitWidthStage(
    val maxBlockSize: Int = 64,
    val useSequential: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignMagnitudeBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
  })

  if (useSequential) {
    val impl = Module(new SzpMagnitudeBitWidthSequential(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  } else {
    val impl = Module(new SzpMagnitudeBitWidth(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  }
}

object EmitSzpMagnitudeBitWidthSequential extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudeBitWidthSequential(64),
    Array("--target-dir", "build/szp_magnitude_bit_width_sequential")
  )
}
