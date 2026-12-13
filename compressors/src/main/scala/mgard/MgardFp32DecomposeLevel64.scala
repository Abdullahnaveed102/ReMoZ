/*
 * ReMoZ | mgard | MgardFp32DecomposeLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.Binary32AddSubRneIterative

/**
  * One exact MGARD 1.6.0 forward decomposition level.
  *
  * In shuffled hierarchy order, the controller copies the old-node prefix into
  * a zero frame, composes the family prolongation operator, subtracts the
  * prediction from newly introduced nodes, composes the complete MGARD
  * correction operator, and adds that correction to the old coefficients.
  * The family block owns only sequencing and address ranges; all binary32
  * addition/subtraction and the nested row/scatter/solve arithmetic use strict
  * reusable services.
  */
class MgardFp32DecomposeLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, ConfigureProlongation, ConfigureCorrection, Load,
        SendProlongation, ReceiveProlongation, WaitResidual,
        SendCorrection, ReceiveCorrection, WaitOldUpdate, Output = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MgardFp32LevelCommand64))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
  })

  private val stateReg = RegInit(AwaitCommand)
  private val levelReg = Reg(UInt(3.W))
  private val oldCountReg = Reg(UInt(7.W))
  private val levelCountReg = Reg(UInt(7.W))
  private val values = Reg(Vec(64, UInt(32.W)))
  private val buffer = Reg(Vec(64, UInt(32.W)))
  private val inputIndexReg = RegInit(0.U(6.W))
  private val sendIndexReg = RegInit(0.U(6.W))
  private val receiveIndexReg = RegInit(0.U(6.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val prolongation = Module(new MgardFp32ProlongationLevel64)
  private val correction = Module(new MgardFp32CorrectionLevel64)
  private val addSub = Module(new Binary32AddSubRneIterative)

  private val oldCounts = VecInit(
    Seq(0, 2, 3, 5, 9, 17, 33).map(_.U(7.W)))
  private val levelCounts = VecInit(
    MgardFp32ProlongationSchedule64.Shapes.map(_.U(7.W)))
  private val commandValid = io.cfg.bits.level >= 1.U &&
    io.cfg.bits.level <= 6.U
  private val inputShapeValid = io.in.bits.nSamples === 1.U &&
    io.in.bits.frameStart === (inputIndexReg === 0.U) &&
    io.in.bits.frameEnd === (inputIndexReg === 63.U) &&
    io.in.bits.samples(0)(30, 23) =/= 255.U
  private val activeNewNode = receiveIndexReg >= oldCountReg &&
    receiveIndexReg < levelCountReg
  private def arithmeticGood(word: UInt, flags: UInt): Bool =
    word(30, 23) =/= 255.U && !flags(4, 2).orR
  private val arithmeticError = addSub.io.out.valid &&
    (stateReg === WaitResidual || stateReg === WaitOldUpdate) &&
    !arithmeticGood(addSub.io.out.bits.storedBits,
      addSub.io.out.bits.exceptionFlags)
  private val childError = prolongation.io.error.valid || correction.io.error.valid

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(outputIndexReg)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 63.U

  prolongation.io.cfg.valid := stateReg === ConfigureProlongation
  prolongation.io.cfg.bits.level := levelReg
  correction.io.cfg.valid := stateReg === ConfigureCorrection
  correction.io.cfg.bits.level := levelReg

  prolongation.io.in.valid := stateReg === SendProlongation
  prolongation.io.in.bits.samples(0) := buffer(sendIndexReg)
  prolongation.io.in.bits.nSamples := 1.U
  prolongation.io.in.bits.frameStart := sendIndexReg === 0.U
  prolongation.io.in.bits.frameEnd := sendIndexReg === 63.U
  prolongation.io.out.ready := stateReg === ReceiveProlongation &&
    Mux(activeNewNode, addSub.io.in.ready, true.B)

  correction.io.in.valid := stateReg === SendCorrection
  correction.io.in.bits.samples(0) := buffer(sendIndexReg)
  correction.io.in.bits.nSamples := 1.U
  correction.io.in.bits.frameStart := sendIndexReg === 0.U
  correction.io.in.bits.frameEnd := sendIndexReg === 63.U
  correction.io.out.ready := stateReg === ReceiveCorrection &&
    Mux(receiveIndexReg < oldCountReg, addSub.io.in.ready, true.B)

  private val submitResidual = stateReg === ReceiveProlongation &&
    prolongation.io.out.valid && activeNewNode
  private val submitOldUpdate = stateReg === ReceiveCorrection &&
    correction.io.out.valid && receiveIndexReg < oldCountReg
  addSub.io.in.valid := submitResidual || submitOldUpdate
  addSub.io.in.bits.lhsBits := values(receiveIndexReg)
  addSub.io.in.bits.rhsBits := Mux(
    submitResidual,
    prolongation.io.out.bits.samples(0),
    correction.io.out.bits.samples(0))
  addSub.io.in.bits.subtract := submitResidual
  addSub.io.out.ready := stateReg === WaitResidual ||
    stateReg === WaitOldUpdate

  private val commandError = io.cfg.fire && !commandValid
  private val frameError = io.in.fire && !inputShapeValid
  io.error.valid := commandError || frameError || childError || arithmeticError
  io.error.bits := Mux(
    arithmeticError, StreamStatus.ArithmeticOverflow,
    Mux(prolongation.io.error.valid, prolongation.io.error.bits,
      Mux(correction.io.error.valid, correction.io.error.bits,
        Mux(commandError, StreamStatus.UnsupportedConfig,
          StreamStatus.ProtocolViolation))))

  when(io.cfg.fire && commandValid) {
    levelReg := io.cfg.bits.level
    oldCountReg := oldCounts(io.cfg.bits.level)
    levelCountReg := levelCounts(io.cfg.bits.level)
    stateReg := ConfigureProlongation
  }
  when(stateReg === ConfigureProlongation && prolongation.io.cfg.fire) {
    stateReg := ConfigureCorrection
  }
  when(stateReg === ConfigureCorrection && correction.io.cfg.fire) {
    inputIndexReg := 0.U
    stateReg := Load
  }
  when(io.in.fire) {
    when(!inputShapeValid) {
      stateReg := AwaitCommand
    }.otherwise {
      values(inputIndexReg) := io.in.bits.samples(0)
      buffer(inputIndexReg) := Mux(
        inputIndexReg < oldCountReg, io.in.bits.samples(0), 0.U)
      when(inputIndexReg === 63.U) {
        sendIndexReg := 0.U
        stateReg := SendProlongation
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }
  when(stateReg === SendProlongation && prolongation.io.in.fire) {
    when(sendIndexReg === 63.U) {
      receiveIndexReg := 0.U
      stateReg := ReceiveProlongation
    }.otherwise {
      sendIndexReg := sendIndexReg + 1.U
    }
  }
  when(stateReg === ReceiveProlongation && prolongation.io.out.fire) {
    when(activeNewNode) {
      stateReg := WaitResidual
    }.otherwise {
      buffer(receiveIndexReg) := 0.U
      when(receiveIndexReg === 63.U) {
        sendIndexReg := 0.U
        stateReg := SendCorrection
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
      }
    }
  }
  when(stateReg === WaitResidual && addSub.io.out.fire) {
    when(arithmeticError) {
      stateReg := AwaitCommand
    }.otherwise {
      values(receiveIndexReg) := addSub.io.out.bits.storedBits
      buffer(receiveIndexReg) := addSub.io.out.bits.storedBits
      when(receiveIndexReg === 63.U) {
        sendIndexReg := 0.U
        stateReg := SendCorrection
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
        stateReg := ReceiveProlongation
      }
    }
  }
  when(stateReg === SendCorrection && correction.io.in.fire) {
    when(sendIndexReg === 63.U) {
      receiveIndexReg := 0.U
      stateReg := ReceiveCorrection
    }.otherwise {
      sendIndexReg := sendIndexReg + 1.U
    }
  }
  when(stateReg === ReceiveCorrection && correction.io.out.fire) {
    when(receiveIndexReg < oldCountReg) {
      stateReg := WaitOldUpdate
    }.otherwise {
      when(receiveIndexReg === 63.U) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
      }
    }
  }
  when(stateReg === WaitOldUpdate && addSub.io.out.fire) {
    when(arithmeticError) {
      stateReg := AwaitCommand
    }.otherwise {
      values(receiveIndexReg) := addSub.io.out.bits.storedBits
      receiveIndexReg := receiveIndexReg + 1.U
      stateReg := ReceiveCorrection
    }
  }
  when(childError) {
    stateReg := AwaitCommand
  }
  when(io.out.fire) {
    when(outputIndexReg === 63.U) {
      stateReg := AwaitCommand
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitMgardFp32DecomposeLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32DecomposeLevel64,
    Array("--target-dir", "build/mgard_fp32_decompose_level64"))
}
