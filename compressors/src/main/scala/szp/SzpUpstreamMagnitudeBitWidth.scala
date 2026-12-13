/*
 * ReMoZ | szp | SzpUpstreamMagnitudeBitWidth
 *
 * - Input: in (SzpSignMagnitudeBlock).
 * - Output: out (SzpAnalyzedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Route-friendly block width detector matching pinned upstream SZp `log2f`.
  *
  * Upstream converts the uint32 maximum magnitude to binary32 and evaluates
  * `(int)log2f(maximum)+1`. Near a large power of two, integer-to-binary32 RNE
  * rounds the maximum up and upstream emits one extra bit. This stage captures
  * that observable format behavior without instantiating a logarithm unit.
  * The selected defined domain limits adjacent magnitudes to signed-int32 max.
  */
class SzpUpstreamMagnitudeBitWidthSequential(
    val maxBlockSize: Int = 64
) extends Module {
  require(maxBlockSize >= 1)
  private val itemIndexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignMagnitudeBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
  })

  private val sIdle :: sScan :: sResult :: Nil = Enum(3)
  private val stateReg = RegInit(sIdle)
  private val blockReg = Reg(new SzpSignMagnitudeBlock(maxBlockSize))
  private val itemIndexReg = RegInit(0.U(itemIndexBits.W))
  private val maximumWidthReg = RegInit(0.U(6.W))

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sResult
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
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U)
    blockReg := io.in.bits
    itemIndexReg := 0.U
    maximumWidthReg := 0.U
    stateReg := sScan
  }

  when(stateReg === sScan) {
    val magnitude = blockReg.magnitudes(itemIndexReg)
    val sign = blockReg.signs(itemIndexReg)
    val mathematicalWidth = WireDefault(0.U(6.W))
    for (bit <- 0 until 32) {
      when(magnitude(bit)) { mathematicalWidth := (bit + 1).U }
    }
    val upstreamWidth = MuxLookup(
      mathematicalWidth,
      mathematicalWidth,
      Seq(
        25.U -> Mux(magnitude >= ((BigInt(1) << 25) - 1).U, 26.U, 25.U),
        26.U -> Mux(magnitude >= ((BigInt(1) << 26) - 2).U, 27.U, 26.U),
        27.U -> Mux(magnitude >= ((BigInt(1) << 27) - 4).U, 28.U, 27.U),
        28.U -> Mux(magnitude >= ((BigInt(1) << 28) - 8).U, 29.U, 28.U),
        29.U -> Mux(magnitude >= ((BigInt(1) << 29) - 16).U, 30.U, 29.U),
        30.U -> Mux(magnitude >= ((BigInt(1) << 30) - 32).U, 31.U, 30.U),
        31.U -> Mux(magnitude >= ((BigInt(1) << 31) - 64).U, 32.U, 31.U)))
    val nextMaximum = Mux(upstreamWidth > maximumWidthReg,
      upstreamWidth, maximumWidthReg)

    assert(!(sign && magnitude === 0.U),
      "upstream SZp forbids negative-zero sign/magnitude records")
    assert(magnitude <= Int.MaxValue.U,
      "selected upstream SZp domain excludes signed-delta overflow")
    maximumWidthReg := nextMaximum
    when(itemIndexReg === blockReg.tag.itemCount - 1.U) {
      stateReg := sResult
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
    }
  }

  when(io.out.fire) { stateReg := sIdle }
}

object EmitSzpUpstreamMagnitudeBitWidthSequential extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpUpstreamMagnitudeBitWidthSequential(64),
    Array("--target-dir", "build/szp_upstream_magnitude_bit_width"))
}
