/*
 * ReMoZ | storage | FramedStaticPermutation
 *
 * - Input: in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util.{Decoupled, Valid, log2Ceil}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/**
  * Reorders one fixed-size frame through an elaboration-time permutation.
  *
  * The permutation maps each output position to one input-frame address. The
  * primitive treats samples as stored bits and therefore applies no arithmetic,
  * signedness interpretation, or floating-point canonicalization. Input and
  * output use the canonical one-active-lane SampleBeat boundary; complete
  * frames are internally reserved and output remains stable under backpressure.
  */
class FramedStaticPermutation(
    val itemCount: Int,
    val sampleBits: Int,
    val outputToInputAddress: Seq[Int]) extends Module {
  require(itemCount >= 2,
    "FramedStaticPermutation needs at least two items")
  require(sampleBits >= 1,
    "FramedStaticPermutation sampleBits must be positive")
  require(outputToInputAddress.size == itemCount,
    "FramedStaticPermutation schedule must cover the complete frame")
  require(outputToInputAddress.sorted == outputToInputAddress.indices,
    "FramedStaticPermutation schedule must be a permutation")

  private val indexBits = math.max(1, log2Ceil(itemCount))
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val values = Reg(Vec(itemCount, UInt(sampleBits.W)))
  private val addresses =
    VecInit(outputToInputAddress.map(_.U(indexBits.W)))
  private val emittingReg = RegInit(false.B)
  private val inputIndexReg = RegInit(0.U(indexBits.W))
  private val outputIndexReg = RegInit(0.U(indexBits.W))
  private val finalIndex = (itemCount - 1).U(indexBits.W)

  private val inputShapeValid =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === (inputIndexReg === 0.U) &&
      io.in.bits.frameEnd === (inputIndexReg === finalIndex)

  io.in.ready := !emittingReg
  io.out.valid := emittingReg
  io.out.bits.samples(0) := values(addresses(outputIndexReg))
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === finalIndex
  io.error.valid := io.in.fire && !inputShapeValid
  io.error.bits := StreamStatus.ProtocolViolation

  when(io.in.fire) {
    when(inputShapeValid) {
      values(inputIndexReg) := io.in.bits.samples(0)
      when(inputIndexReg === finalIndex) {
        inputIndexReg := 0.U
        outputIndexReg := 0.U
        emittingReg := true.B
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }.otherwise {
      inputIndexReg := 0.U
    }
  }

  when(io.out.fire) {
    when(outputIndexReg === finalIndex) {
      outputIndexReg := 0.U
      emittingReg := false.B
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitFramedStaticPermutation64x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedStaticPermutation(64, 32, 0 until 64),
    Array("--target-dir", "build/framed_static_permutation_64x32"))
}
