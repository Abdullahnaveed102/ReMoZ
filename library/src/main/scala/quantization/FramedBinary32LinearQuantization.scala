/*
 * ReMoZ | quantization | FramedBinary32LinearDequantizerRne,
 *   FramedBinary32LinearQuantizerRna
 *
 * Positive binary32 quantum held for one fixed-size coefficient frame.
 * - Definitions: Binary32LinearFrameCommand, FramedBinary32LinearQuantizerRna,
 *   FramedBinary32LinearDequantizerRne.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Decoupled, Valid, log2Ceil}
import modularhwcomp.protocol.{CodeBeat, SampleBeat, StreamStatus}

/** Positive binary32 quantum held for one fixed-size coefficient frame. */
final class Binary32LinearFrameCommand extends Bundle {
  val quantumBits = UInt(32.W)
}

/**
  * Applies the reusable binary32 linear quantizer to one complete frame.
  *
  * This controller turns the beat-level arithmetic service into a strict
  * SampleBeat-to-CodeBeat frame transform. It holds one positive finite quantum
  * for the frame, accepts exactly one finite coefficient per beat, preserves
  * markers, and reserves each result until the downstream consumer accepts it.
  */
class FramedBinary32LinearQuantizerRna(val itemCount: Int) extends Module {
  require(itemCount >= 1, "framed linear quantizer needs a positive item count")
  private val indexBits = math.max(1, log2Ceil(itemCount))

  private object State extends ChiselEnum {
    val AwaitCommand, AcceptInput, WaitResult, Output = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Binary32LinearFrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new CodeBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitCommand)
  private val quantumReg = Reg(UInt(32.W))
  private val itemIndexReg = RegInit(0.U(indexBits.W))
  private val resultReg = Reg(UInt(64.W))
  private val quantizer = Module(new Binary32LinearQuantizerRna)
  private val finalIndex = (itemCount - 1).U(indexBits.W)

  private val cfgExponent = io.cfg.bits.quantumBits(30, 23)
  private val cfgValid = !io.cfg.bits.quantumBits(31) &&
    cfgExponent =/= 255.U && io.cfg.bits.quantumBits(30, 0).orR
  private val inputShapeValid = io.in.bits.nSamples === 1.U &&
    io.in.bits.frameStart === (itemIndexReg === 0.U) &&
    io.in.bits.frameEnd === (itemIndexReg === finalIndex)
  private val coefficientFinite =
    io.in.bits.samples(0)(30, 23) =/= 255.U
  private val inputAccepted = inputShapeValid && coefficientFinite

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === AcceptInput &&
    Mux(inputAccepted, quantizer.io.in.ready, true.B)
  io.out.valid := stateReg === Output
  io.out.bits.codes(0) := resultReg
  io.out.bits.nCodes := 1.U
  io.out.bits.frameStart := itemIndexReg === 0.U
  io.out.bits.frameEnd := itemIndexReg === finalIndex

  quantizer.io.in.valid := stateReg === AcceptInput &&
    io.in.valid && inputAccepted
  quantizer.io.in.bits.coefficientBits := io.in.bits.samples(0)
  quantizer.io.in.bits.quantumBits := quantumReg
  quantizer.io.out.ready := stateReg === WaitResult

  private val cfgError = io.cfg.fire && !cfgValid
  private val inputError = io.in.fire && !inputAccepted
  private val resultError = quantizer.io.out.fire &&
    !quantizer.io.out.bits.isValid
  io.error.valid := cfgError || inputError || resultError
  io.error.bits := Mux(
    resultError,
    StreamStatus.ArithmeticOverflow,
    Mux(
      inputError && !inputShapeValid,
      StreamStatus.ProtocolViolation,
      StreamStatus.UnsupportedConfig))

  when(io.cfg.fire) {
    when(cfgValid) {
      quantumReg := io.cfg.bits.quantumBits
      itemIndexReg := 0.U
      stateReg := AcceptInput
    }
  }
  when(io.in.fire) {
    when(inputAccepted) {
      stateReg := WaitResult
    }.otherwise {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }
  }
  when(quantizer.io.out.fire) {
    when(quantizer.io.out.bits.isValid) {
      resultReg := quantizer.io.out.bits.indexBits
      stateReg := Output
    }.otherwise {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }
  }
  when(io.out.fire) {
    when(itemIndexReg === finalIndex) {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
      stateReg := AcceptInput
    }
  }
}

/**
  * Reciprocal framed controller around the signed-int64 linear dequantizer.
  *
  * The fixed frame quantum and the exact CodeBeat markers are explicit. A
  * conversion or multiplication overflow aborts the active frame with typed
  * status rather than silently emitting a nonconforming coefficient.
  */
class FramedBinary32LinearDequantizerRne(val itemCount: Int) extends Module {
  require(itemCount >= 1,
    "framed linear dequantizer needs a positive item count")
  private val indexBits = math.max(1, log2Ceil(itemCount))

  private object State extends ChiselEnum {
    val AwaitCommand, AcceptInput, WaitResult, Output = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Binary32LinearFrameCommand))
    val in = Flipped(Decoupled(new CodeBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitCommand)
  private val quantumReg = Reg(UInt(32.W))
  private val itemIndexReg = RegInit(0.U(indexBits.W))
  private val resultReg = Reg(UInt(32.W))
  private val dequantizer = Module(new Binary32LinearDequantizerRne)
  private val finalIndex = (itemCount - 1).U(indexBits.W)

  private val cfgExponent = io.cfg.bits.quantumBits(30, 23)
  private val cfgValid = !io.cfg.bits.quantumBits(31) &&
    cfgExponent =/= 255.U && io.cfg.bits.quantumBits(30, 0).orR
  private val inputShapeValid = io.in.bits.nCodes === 1.U &&
    io.in.bits.frameStart === (itemIndexReg === 0.U) &&
    io.in.bits.frameEnd === (itemIndexReg === finalIndex)

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === AcceptInput &&
    Mux(inputShapeValid, dequantizer.io.in.ready, true.B)
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := resultReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := itemIndexReg === 0.U
  io.out.bits.frameEnd := itemIndexReg === finalIndex

  dequantizer.io.in.valid := stateReg === AcceptInput &&
    io.in.valid && inputShapeValid
  dequantizer.io.in.bits.indexBits := io.in.bits.codes(0)
  dequantizer.io.in.bits.quantumBits := quantumReg
  dequantizer.io.out.ready := stateReg === WaitResult

  private val cfgError = io.cfg.fire && !cfgValid
  private val inputError = io.in.fire && !inputShapeValid
  private val resultError = dequantizer.io.out.fire &&
    !dequantizer.io.out.bits.isValid
  io.error.valid := cfgError || inputError || resultError
  io.error.bits := Mux(
    resultError,
    StreamStatus.ArithmeticOverflow,
    Mux(inputError, StreamStatus.ProtocolViolation,
      StreamStatus.UnsupportedConfig))

  when(io.cfg.fire) {
    when(cfgValid) {
      quantumReg := io.cfg.bits.quantumBits
      itemIndexReg := 0.U
      stateReg := AcceptInput
    }
  }
  when(io.in.fire) {
    when(inputShapeValid) {
      stateReg := WaitResult
    }.otherwise {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }
  }
  when(dequantizer.io.out.fire) {
    when(dequantizer.io.out.bits.isValid) {
      resultReg := dequantizer.io.out.bits.coefficientBits
      stateReg := Output
    }.otherwise {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }
  }
  when(io.out.fire) {
    when(itemIndexReg === finalIndex) {
      itemIndexReg := 0.U
      stateReg := AwaitCommand
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
      stateReg := AcceptInput
    }
  }
}

object EmitFramedBinary32LinearQuantizerRna64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedBinary32LinearQuantizerRna(64),
    Array("--target-dir", "build/framed_binary32_linear_quantizer_rna64"))
}

object EmitFramedBinary32LinearDequantizerRne64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedBinary32LinearDequantizerRne(64),
    Array("--target-dir", "build/framed_binary32_linear_dequantizer_rne64"))
}
