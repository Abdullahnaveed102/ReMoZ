/*
 * ReMoZ | mgard | MgardFp32Transform64
 *
 * Shared storage/sequencing shell for a fixed 64-word MGARD hierarchy.
 * - Definitions: MgardFp32HierarchyTransform64, MgardFp32Decompose64,
 *   MgardFp32Recompose64.
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/** Shared storage/sequencing shell for a fixed 64-word MGARD hierarchy. */
abstract class MgardFp32HierarchyTransform64(
    initialLevel: Int,
    finalLevel: Int,
    stepUp: Boolean) extends Module {
  require(initialLevel >= 1 && initialLevel <= 6)
  require(finalLevel >= 1 && finalLevel <= 6)

  protected val ioPort = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private object State extends ChiselEnum {
    val Load, Configure, Send, Receive, Output = Value
  }
  import State._

  private val stateReg = RegInit(Load)
  private val values = Reg(Vec(64, UInt(32.W)))
  private val inputIndexReg = RegInit(0.U(6.W))
  private val streamIndexReg = RegInit(0.U(6.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val levelReg = RegInit(initialLevel.U(3.W))
  private val forward = if (!stepUp)
    Some(Module(new MgardFp32DecomposeLevel64)) else None
  private val inverse = if (stepUp)
    Some(Module(new MgardFp32RecomposeLevel64)) else None

  private def childCfgReady: Bool =
    forward.map(_.io.cfg.ready).getOrElse(inverse.get.io.cfg.ready)
  private def childInReady: Bool =
    forward.map(_.io.in.ready).getOrElse(inverse.get.io.in.ready)
  private def childOutValid: Bool =
    forward.map(_.io.out.valid).getOrElse(inverse.get.io.out.valid)
  private def childOutBits: SampleBeat =
    forward.map(_.io.out.bits).getOrElse(inverse.get.io.out.bits)
  private def childErrorValid: Bool =
    forward.map(_.io.error.valid).getOrElse(inverse.get.io.error.valid)
  private def childErrorBits: StreamStatus.Type =
    forward.map(_.io.error.bits).getOrElse(inverse.get.io.error.bits)
  // A registered family boundary prevents child validation logic from
  // becoming a multilevel combinational parent-controller path.
  private val childErrorValidReg = RegNext(childErrorValid, false.B)
  private val childErrorBitsReg = Reg(StreamStatus())
  when(childErrorValid) {
    childErrorBitsReg := childErrorBits
  }

  private val inputShapeValid = ioPort.in.bits.nSamples === 1.U &&
    ioPort.in.bits.frameStart === (inputIndexReg === 0.U) &&
    ioPort.in.bits.frameEnd === (inputIndexReg === 63.U) &&
    ioPort.in.bits.samples(0)(30, 23) =/= 255.U
  private val frameError = ioPort.in.fire && !inputShapeValid

  ioPort.in.ready := stateReg === Load
  ioPort.out.valid := stateReg === Output
  ioPort.out.bits.samples(0) := values(outputIndexReg)
  ioPort.out.bits.nSamples := 1.U
  ioPort.out.bits.frameStart := outputIndexReg === 0.U
  ioPort.out.bits.frameEnd := outputIndexReg === 63.U
  ioPort.error.valid := frameError || childErrorValidReg
  ioPort.error.bits := Mux(
    childErrorValidReg, childErrorBitsReg, StreamStatus.ProtocolViolation)

  forward.foreach { child =>
    child.io.cfg.valid := stateReg === Configure
    child.io.cfg.bits.level := levelReg
    child.io.in.valid := stateReg === Send
    child.io.in.bits.samples(0) := values(streamIndexReg)
    child.io.in.bits.nSamples := 1.U
    child.io.in.bits.frameStart := streamIndexReg === 0.U
    child.io.in.bits.frameEnd := streamIndexReg === 63.U
    child.io.out.ready := stateReg === Receive
  }
  inverse.foreach { child =>
    child.io.cfg.valid := stateReg === Configure
    child.io.cfg.bits.level := levelReg
    child.io.in.valid := stateReg === Send
    child.io.in.bits.samples(0) := values(streamIndexReg)
    child.io.in.bits.nSamples := 1.U
    child.io.in.bits.frameStart := streamIndexReg === 0.U
    child.io.in.bits.frameEnd := streamIndexReg === 63.U
    child.io.out.ready := stateReg === Receive
  }

  when(ioPort.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
    }.otherwise {
      values(inputIndexReg) := ioPort.in.bits.samples(0)
      when(inputIndexReg === 63.U) {
        inputIndexReg := 0.U
        levelReg := initialLevel.U
        stateReg := Configure
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }
  when(stateReg === Configure && childCfgReady) {
    streamIndexReg := 0.U
    stateReg := Send
  }
  when(stateReg === Send && childInReady) {
    when(streamIndexReg === 63.U) {
      streamIndexReg := 0.U
      stateReg := Receive
    }.otherwise {
      streamIndexReg := streamIndexReg + 1.U
    }
  }
  when(stateReg === Receive && childOutValid) {
    values(streamIndexReg) := childOutBits.samples(0)
    when(streamIndexReg === 63.U) {
      streamIndexReg := 0.U
      when(levelReg === finalLevel.U) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        levelReg := Mux(stepUp.B, levelReg + 1.U, levelReg - 1.U)
        stateReg := Configure
      }
    }.otherwise {
      streamIndexReg := streamIndexReg + 1.U
    }
  }
  when(childErrorValidReg) {
    inputIndexReg := 0.U
    stateReg := Load
  }
  when(ioPort.out.fire) {
    when(outputIndexReg === 63.U) {
      outputIndexReg := 0.U
      stateReg := Load
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

/** Exact six-level forward transform over MGARD-shuffled FP32 words. */
class MgardFp32Decompose64
    extends MgardFp32HierarchyTransform64(6, 1, stepUp = false) {
  val io = ioPort
}

/** Exact reciprocal six-level transform over MGARD-shuffled FP32 words. */
class MgardFp32Recompose64
    extends MgardFp32HierarchyTransform64(1, 6, stepUp = true) {
  val io = ioPort
}

object EmitMgardFp32Decompose64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32Decompose64,
    Array("--target-dir", "build/mgard_fp32_decompose64"))
}

object EmitMgardFp32Recompose64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32Recompose64,
    Array("--target-dir", "build/mgard_fp32_recompose64"))
}
