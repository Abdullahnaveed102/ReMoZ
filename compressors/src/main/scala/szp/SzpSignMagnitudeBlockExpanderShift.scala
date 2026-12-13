/*
 * ReMoZ | szp | SzpSignMagnitudeBlockExpanderShift
 *
 * - Input: in (SzpAnalyzedBlock).
 * - Output: out (SzpSignMagnitudeBeat).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Route-friendly sign/magnitude block expander using chunked shift storage.
  *
  * The atomic block is captured once with item zero in the low bits. Magnitudes
  * are retained in eight-item chunks; the active 256-bit chunk shifts locally,
  * and a bounded chunk mux is used only every eighth accepted item. This
  * preserves one output item per cycle while avoiding a 2048-bit feedback
  * shift and its high-fanout enable path.
  */
class SzpSignMagnitudeBlockExpanderShift(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val remainingBits = log2Ceil(maxBlockSize + 1)
  private val chunkItems = 8
  private val chunkBits = chunkItems * SzpConstants.MagnitudeBits
  private val chunkCount = (maxBlockSize + chunkItems - 1) / chunkItems
  private val chunkIndexBits = math.max(1, log2Ceil(chunkCount))
  private val itemInChunkBits = log2Ceil(chunkItems)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpAnalyzedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignMagnitudeBeat)
  })

  val magnitudeChunksReg = Reg(Vec(chunkCount, UInt(chunkBits.W)))
  val currentMagnitudeChunkReg = RegInit(0.U(chunkBits.W))
  val chunkIndexReg = RegInit(0.U(chunkIndexBits.W))
  val itemInChunkReg = RegInit(0.U(itemInChunkBits.W))
  val signsShiftReg = RegInit(0.U(maxBlockSize.W))
  val remainingReg = RegInit(0.U(remainingBits.W))
  val lastBlockReg = RegInit(false.B)

  io.in.ready := remainingReg === 0.U
  io.out.valid := remainingReg =/= 0.U
  io.out.bits.sign := signsShiftReg(0)
  io.out.bits.magnitude :=
    currentMagnitudeChunkReg(SzpConstants.MagnitudeBits - 1, 0)
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd :=
    lastBlockReg && remainingReg === 1.U

  val paddedMagnitudes =
    Wire(UInt((chunkCount * chunkBits).W))
  paddedMagnitudes := io.in.bits.magnitudes.asUInt

  when(io.in.fire) {
    assert(
      io.in.bits.tag.itemCount >= 1.U &&
        io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpSignMagnitudeBlockExpanderShift: itemCount is outside the bounded block"
    )
    for (chunk <- 0 until chunkCount) {
      magnitudeChunksReg(chunk) :=
        paddedMagnitudes((chunk + 1) * chunkBits - 1, chunk * chunkBits)
    }
    currentMagnitudeChunkReg := paddedMagnitudes(chunkBits - 1, 0)
    chunkIndexReg := 0.U
    itemInChunkReg := 0.U
    signsShiftReg := io.in.bits.signs.asUInt
    remainingReg := io.in.bits.tag.itemCount
    lastBlockReg := io.in.bits.tag.lastBlock
  }

  when(io.out.fire) {
    when(remainingReg === 1.U) {
      remainingReg := 0.U
      lastBlockReg := false.B
    }.otherwise {
      when(itemInChunkReg === (chunkItems - 1).U) {
        val nextChunk = chunkIndexReg + 1.U
        currentMagnitudeChunkReg := magnitudeChunksReg(nextChunk)
        chunkIndexReg := nextChunk
        itemInChunkReg := 0.U
      }.otherwise {
        currentMagnitudeChunkReg :=
          currentMagnitudeChunkReg >> SzpConstants.MagnitudeBits
        itemInChunkReg := itemInChunkReg + 1.U
      }
      signsShiftReg := signsShiftReg >> 1
      remainingReg := remainingReg - 1.U
    }
  }
}

/** Selects indexed or shift-based expansion behind one streaming contract. */
class SzpSignMagnitudeBlockExpandStage(
    val maxBlockSize: Int = 64,
    val useShift: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpAnalyzedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignMagnitudeBeat)
  })

  if (useShift) {
    val impl =
      Module(new SzpSignMagnitudeBlockExpanderShift(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  } else {
    val impl = Module(new SzpSignMagnitudeBlockExpander(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  }
}
object EmitSzpSignMagnitudeBlockExpanderShift extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignMagnitudeBlockExpanderShift(64),
    Array(
      "--target-dir",
      "build/szp_sign_magnitude_block_expander_shift"
    )
  )
}
