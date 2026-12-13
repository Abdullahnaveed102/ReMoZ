/*
 * ReMoZ | szp | SzpSignedQuantizedDeltaCodec
 *
 * First-order delta encoder for the signed-int32 indices used by upstream SZp.
 * - Definitions: SzpSignedQuantizedDeltaEncoder, SzpSignedQuantizedDeltaDecoder,
 *   EmitSzpSignedQuantizedDeltaEncoder.
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, StreamStatus, SzpConstants}

/**
  * First-order delta encoder for the signed-int32 indices used by upstream SZp.
  *
  * Unlike the earlier UInt-only specialization, both the first absolute index
  * and every adjacent difference use a signed 33-bit transport, which covers
  * the complete defined difference range of two signed-int32 values.
  */
class SzpSignedQuantizedDeltaEncoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new CodeBeat(1, SzpConstants.QuantizedBits)))
    val out = Decoupled(new CodeBeat(1, SzpConstants.DeltaBits))
  })

  private val previousReg = RegInit(0.S(33.W))
  private val frameOpenReg = RegInit(false.B)
  private val current = Cat(io.in.bits.codes(0)(31),
    io.in.bits.codes(0)).asSInt
  private val delta = Mux(
    io.in.bits.frameStart, current, current - previousReg)

  io.out.valid := io.in.valid
  io.out.bits.codes(0) := delta.asUInt
  io.out.bits.nCodes := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := io.out.ready

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "upstream SZp signed delta encoder requires one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "upstream SZp signed delta encoder requires exact frameStart")
    previousReg := current
    frameOpenReg := !io.in.bits.frameEnd
  }
}

/** Checked reciprocal of [[SzpSignedQuantizedDeltaEncoder]]. */
class SzpSignedQuantizedDeltaDecoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new CodeBeat(1, SzpConstants.DeltaBits)))
    val out = Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits))
    val error = Valid(StreamStatus())
  })

  private val previousReg = RegInit(0.S(33.W))
  private val frameOpenReg = RegInit(false.B)
  private val delta = io.in.bits.codes(0).asSInt
  private val sum = previousReg.pad(34) + delta.pad(34)
  private val reconstructed = Mux(
    io.in.bits.frameStart, delta.pad(34), sum)
  private val fitsInt32 = reconstructed >= (-(BigInt(1) << 31)).S &&
    reconstructed <= ((BigInt(1) << 31) - 1).S

  io.out.valid := io.in.valid && fitsInt32
  io.out.bits.codes(0) := reconstructed.asUInt(31, 0)
  io.out.bits.nCodes := 1.U
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := Mux(fitsInt32, io.out.ready, true.B)
  io.error.valid := io.in.fire && !fitsInt32
  io.error.bits := StreamStatus.ArithmeticOverflow

  when(io.in.fire) {
    assert(io.in.bits.nCodes === 1.U,
      "upstream SZp signed delta decoder requires one code per beat")
    assert(io.in.bits.frameStart === !frameOpenReg,
      "upstream SZp signed delta decoder requires exact frameStart")
    when(fitsInt32) {
      previousReg := reconstructed.asSInt
      frameOpenReg := !io.in.bits.frameEnd
    }.otherwise {
      previousReg := 0.S
      frameOpenReg := false.B
    }
  }
}

object EmitSzpSignedQuantizedDeltaEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignedQuantizedDeltaEncoder,
    Array("--target-dir", "build/szp_signed_quantized_delta_encoder")
  )
}

object EmitSzpSignedQuantizedDeltaDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignedQuantizedDeltaDecoder,
    Array("--target-dir", "build/szp_signed_quantized_delta_decoder")
  )
}
