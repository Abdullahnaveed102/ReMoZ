/*
 * ReMoZ | adapters | FramedCodeToSampleAdapter, FramedSampleToCodeAdapter
 *
 * Exact one-lane envelope conversion from algorithmic codes to scalar bits.
 * - Definitions: FramedCodeToSampleAdapter, FramedSampleToCodeAdapter,
 *   EmitFramedCodeToSampleAdapterFp32.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{CodeBeat, SampleBeat, StreamStatus}

/**
  * Exact one-lane envelope conversion from algorithmic codes to scalar bits.
  *
  * No numeric conversion occurs: the code word, item count, and frame markers
  * are copied exactly. A one-entry reservation makes the output stable under
  * backpressure. The explicit adapter keeps a CodeBeat/SampleBeat semantic
  * transition visible in composition graphs instead of hiding it in wiring.
  */
class FramedCodeToSampleAdapter(val scalarBits: Int) extends Module {
  require(scalarBits >= 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CodeBeat(1, scalarBits)))
    val out = Decoupled(new SampleBeat(1, scalarBits))
    val error = Valid(StreamStatus())
  })

  private val outReg = Reg(new SampleBeat(1, scalarBits))
  private val outValidReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val errorReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorReg := false.B

  private val malformed =
    io.in.bits.nCodes =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg

  when(io.in.fire) {
    when(malformed) {
      outValidReg := false.B
      frameOpenReg := false.B
      errorReg := true.B
    }.otherwise {
      outReg.samples(0) := io.in.bits.codes(0)
      outReg.nSamples := 1.U
      outReg.frameStart := io.in.bits.frameStart
      outReg.frameEnd := io.in.bits.frameEnd
      outValidReg := true.B
      frameOpenReg := !io.in.bits.frameEnd
    }
  }
  when(io.out.fire) {
    outValidReg := false.B
  }
}

/** Exact reciprocal envelope conversion from scalar bits to algorithmic codes. */
class FramedSampleToCodeAdapter(val scalarBits: Int) extends Module {
  require(scalarBits >= 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, scalarBits)))
    val out = Decoupled(new CodeBeat(1, scalarBits))
    val error = Valid(StreamStatus())
  })

  private val outReg = Reg(new CodeBeat(1, scalarBits))
  private val outValidReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val errorReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorReg := false.B

  private val malformed =
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg

  when(io.in.fire) {
    when(malformed) {
      outValidReg := false.B
      frameOpenReg := false.B
      errorReg := true.B
    }.otherwise {
      outReg.codes(0) := io.in.bits.samples(0)
      outReg.nCodes := 1.U
      outReg.frameStart := io.in.bits.frameStart
      outReg.frameEnd := io.in.bits.frameEnd
      outValidReg := true.B
      frameOpenReg := !io.in.bits.frameEnd
    }
  }
  when(io.out.fire) {
    outValidReg := false.B
  }
}

object EmitFramedCodeToSampleAdapterFp32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedCodeToSampleAdapter(32),
    Array("--target-dir", "build/framed_code_to_sample_adapter_fp32"))
}

object EmitFramedSampleToCodeAdapterFp32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedSampleToCodeAdapter(32),
    Array("--target-dir", "build/framed_sample_to_code_adapter_fp32"))
}
