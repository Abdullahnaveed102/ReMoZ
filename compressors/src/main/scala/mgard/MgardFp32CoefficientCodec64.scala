/*
 * ReMoZ | mgard | MgardFp32CoefficientCodec64
 *
 * MGARD 1.6.0 L-infinity coefficient quantizer for the selected 64-value frame.
 * - Definitions: MgardFp32CoefficientQuantizer64, MgardFp32CoefficientDequantizer64,
 *   EmitMgardFp32CoefficientQuantizer64.
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.protocol.{CodeBeat, SampleBeat, StreamStatus}
import modularhwcomp.quantization.{
  FramedBinary32LinearDequantizerRne,
  FramedBinary32LinearQuantizerRna
}

/**
  * MGARD 1.6.0 L-infinity coefficient quantizer for the selected 64-value frame.
  *
  * The only family-specific operation is conversion of absolute tolerance to
  * MGARD's profile quantum. Complete frame handling and coefficient arithmetic
  * are delegated to the reusable framed binary32 linear quantizer.
  */
class MgardFp32CoefficientQuantizer64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, DeriveQuantum, ConfigureChild, Transfer = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new CodeBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitCommand)
  private val quantumReg = Reg(UInt(32.W))
  private val quantum = Module(new MgardFp32LinfQuantum64)
  private val framed = Module(new FramedBinary32LinearQuantizerRna(64))

  io.cfg.ready := stateReg === AwaitCommand && quantum.io.in.ready
  quantum.io.in.valid := stateReg === AwaitCommand && io.cfg.valid
  quantum.io.in.bits := io.cfg.bits
  quantum.io.out.ready := stateReg === DeriveQuantum

  framed.io.cfg.valid := stateReg === ConfigureChild
  framed.io.cfg.bits.quantumBits := quantumReg
  io.in.ready := stateReg === Transfer && framed.io.in.ready
  framed.io.in.valid := stateReg === Transfer && io.in.valid
  framed.io.in.bits := io.in.bits
  io.out.valid := stateReg === Transfer && framed.io.out.valid
  io.out.bits := framed.io.out.bits
  framed.io.out.ready := stateReg === Transfer && io.out.ready

  private val quantumError = quantum.io.out.fire &&
    !quantum.io.out.bits.isValid
  io.error.valid := quantumError || framed.io.error.valid
  io.error.bits := Mux(
    framed.io.error.valid, framed.io.error.bits,
    StreamStatus.UnsupportedConfig)

  when(io.cfg.fire) {
    stateReg := DeriveQuantum
  }
  when(quantum.io.out.fire) {
    when(quantum.io.out.bits.isValid) {
      quantumReg := quantum.io.out.bits.quantumBits
      stateReg := ConfigureChild
    }.otherwise {
      stateReg := AwaitCommand
    }
  }
  when(stateReg === ConfigureChild && framed.io.cfg.fire) {
    stateReg := Transfer
  }
  when(framed.io.error.valid) {
    stateReg := AwaitCommand
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    stateReg := AwaitCommand
  }
}

/**
  * Reciprocal MGARD coefficient dequantizer using the same runtime tolerance.
  *
  * The wrapper derives the identical family quantum and delegates the complete
  * signed-int64-to-binary32 frame conversion to the generic reciprocal module.
  */
class MgardFp32CoefficientDequantizer64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, DeriveQuantum, ConfigureChild, Transfer = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val in = Flipped(Decoupled(new CodeBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitCommand)
  private val quantumReg = Reg(UInt(32.W))
  private val quantum = Module(new MgardFp32LinfQuantum64)
  private val framed = Module(new FramedBinary32LinearDequantizerRne(64))

  io.cfg.ready := stateReg === AwaitCommand && quantum.io.in.ready
  quantum.io.in.valid := stateReg === AwaitCommand && io.cfg.valid
  quantum.io.in.bits := io.cfg.bits
  quantum.io.out.ready := stateReg === DeriveQuantum

  framed.io.cfg.valid := stateReg === ConfigureChild
  framed.io.cfg.bits.quantumBits := quantumReg
  io.in.ready := stateReg === Transfer && framed.io.in.ready
  framed.io.in.valid := stateReg === Transfer && io.in.valid
  framed.io.in.bits := io.in.bits
  io.out.valid := stateReg === Transfer && framed.io.out.valid
  io.out.bits := framed.io.out.bits
  framed.io.out.ready := stateReg === Transfer && io.out.ready

  private val quantumError = quantum.io.out.fire &&
    !quantum.io.out.bits.isValid
  io.error.valid := quantumError || framed.io.error.valid
  io.error.bits := Mux(
    framed.io.error.valid, framed.io.error.bits,
    StreamStatus.UnsupportedConfig)

  when(io.cfg.fire) {
    stateReg := DeriveQuantum
  }
  when(quantum.io.out.fire) {
    when(quantum.io.out.bits.isValid) {
      quantumReg := quantum.io.out.bits.quantumBits
      stateReg := ConfigureChild
    }.otherwise {
      stateReg := AwaitCommand
    }
  }
  when(stateReg === ConfigureChild && framed.io.cfg.fire) {
    stateReg := Transfer
  }
  when(framed.io.error.valid) {
    stateReg := AwaitCommand
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    stateReg := AwaitCommand
  }
}

object EmitMgardFp32CoefficientQuantizer64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32CoefficientQuantizer64,
    Array("--target-dir", "build/mgard_fp32_coefficient_quantizer64"))
}

object EmitMgardFp32CoefficientDequantizer64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32CoefficientDequantizer64,
    Array("--target-dir", "build/mgard_fp32_coefficient_dequantizer64"))
}
