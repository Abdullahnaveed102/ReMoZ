/*
 * ReMoZ | mgard | MgardFp32RecomposeLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Cat, Decoupled, Valid}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import modularhwcomp.quantization.Binary32AddSubRneIterative

/**
  * One exact MGARD 1.6.0 inverse-recomposition level.
  *
  * The controller builds a frame from the selected level's new coefficients,
  * applies the shared correction, subtracts the old coefficients, clears the
  * new-node prefix, prolongates, and updates old/new output coefficients in the
  * exact upstream order. Binary32 arithmetic remains in reusable services;
  * family logic is limited to hierarchy ranges, streaming, and sign negation.
  */
class MgardFp32RecomposeLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, ConfigureCorrection, ConfigureProlongation, Load,
        SendCorrection, ReceiveCorrection, WaitOldDifference,
        SendProlongation, ReceiveProlongation, WaitNewUpdate, Output = Value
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
  private val correction = Module(new MgardFp32CorrectionLevel64)
  private val prolongation = Module(new MgardFp32ProlongationLevel64)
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
    (stateReg === WaitOldDifference || stateReg === WaitNewUpdate) &&
    !arithmeticGood(addSub.io.out.bits.storedBits,
      addSub.io.out.bits.exceptionFlags)
  private val childError = correction.io.error.valid || prolongation.io.error.valid

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.samples(0) := values(outputIndexReg)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 63.U

  correction.io.cfg.valid := stateReg === ConfigureCorrection
  correction.io.cfg.bits.level := levelReg
  prolongation.io.cfg.valid := stateReg === ConfigureProlongation
  prolongation.io.cfg.bits.level := levelReg

  correction.io.in.valid := stateReg === SendCorrection
  correction.io.in.bits.samples(0) := buffer(sendIndexReg)
  correction.io.in.bits.nSamples := 1.U
  correction.io.in.bits.frameStart := sendIndexReg === 0.U
  correction.io.in.bits.frameEnd := sendIndexReg === 63.U
  correction.io.out.ready := stateReg === ReceiveCorrection &&
    Mux(receiveIndexReg < oldCountReg, addSub.io.in.ready, true.B)

  prolongation.io.in.valid := stateReg === SendProlongation
  prolongation.io.in.bits.samples(0) := buffer(sendIndexReg)
  prolongation.io.in.bits.nSamples := 1.U
  prolongation.io.in.bits.frameStart := sendIndexReg === 0.U
  prolongation.io.in.bits.frameEnd := sendIndexReg === 63.U
  prolongation.io.out.ready := stateReg === ReceiveProlongation &&
    Mux(activeNewNode, addSub.io.in.ready, true.B)

  private val submitOldDifference = stateReg === ReceiveCorrection &&
    correction.io.out.valid && receiveIndexReg < oldCountReg
  private val submitNewUpdate = stateReg === ReceiveProlongation &&
    prolongation.io.out.valid && activeNewNode
  addSub.io.in.valid := submitOldDifference || submitNewUpdate
  addSub.io.in.bits.lhsBits := Mux(
    submitOldDifference,
    correction.io.out.bits.samples(0),
    values(receiveIndexReg))
  addSub.io.in.bits.rhsBits := Mux(
    submitOldDifference,
    values(receiveIndexReg),
    prolongation.io.out.bits.samples(0))
  addSub.io.in.bits.subtract := true.B
  addSub.io.out.ready := stateReg === WaitOldDifference ||
    stateReg === WaitNewUpdate

  private val commandError = io.cfg.fire && !commandValid
  private val frameError = io.in.fire && !inputShapeValid
  io.error.valid := commandError || frameError || childError || arithmeticError
  io.error.bits := Mux(
    arithmeticError, StreamStatus.ArithmeticOverflow,
    Mux(correction.io.error.valid, correction.io.error.bits,
      Mux(prolongation.io.error.valid, prolongation.io.error.bits,
        Mux(commandError, StreamStatus.UnsupportedConfig,
          StreamStatus.ProtocolViolation))))

  when(io.cfg.fire && commandValid) {
    levelReg := io.cfg.bits.level
    oldCountReg := oldCounts(io.cfg.bits.level)
    levelCountReg := levelCounts(io.cfg.bits.level)
    stateReg := ConfigureCorrection
  }
  when(stateReg === ConfigureCorrection && correction.io.cfg.fire) {
    stateReg := ConfigureProlongation
  }
  when(stateReg === ConfigureProlongation && prolongation.io.cfg.fire) {
    inputIndexReg := 0.U
    stateReg := Load
  }
  when(io.in.fire) {
    when(!inputShapeValid) {
      stateReg := AwaitCommand
    }.otherwise {
      values(inputIndexReg) := io.in.bits.samples(0)
      buffer(inputIndexReg) := Mux(
        inputIndexReg >= oldCountReg && inputIndexReg < levelCountReg,
        io.in.bits.samples(0), 0.U)
      when(inputIndexReg === 63.U) {
        sendIndexReg := 0.U
        stateReg := SendCorrection
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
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
      stateReg := WaitOldDifference
    }.otherwise {
      buffer(receiveIndexReg) := 0.U
      when(receiveIndexReg === 63.U) {
        sendIndexReg := 0.U
        stateReg := SendProlongation
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
      }
    }
  }
  when(stateReg === WaitOldDifference && addSub.io.out.fire) {
    when(arithmeticError) {
      stateReg := AwaitCommand
    }.otherwise {
      buffer(receiveIndexReg) := addSub.io.out.bits.storedBits
      receiveIndexReg := receiveIndexReg + 1.U
      stateReg := ReceiveCorrection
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
    when(receiveIndexReg < oldCountReg) {
      values(receiveIndexReg) := Cat(
        ~prolongation.io.out.bits.samples(0)(31),
        prolongation.io.out.bits.samples(0)(30, 0))
    }.elsewhen(activeNewNode) {
      stateReg := WaitNewUpdate
    }
    when(!activeNewNode) {
      when(receiveIndexReg === 63.U) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
      }
    }
  }
  when(stateReg === WaitNewUpdate && addSub.io.out.fire) {
    when(arithmeticError) {
      stateReg := AwaitCommand
    }.otherwise {
      values(receiveIndexReg) := addSub.io.out.bits.storedBits
      when(receiveIndexReg === 63.U) {
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        receiveIndexReg := receiveIndexReg + 1.U
        stateReg := ReceiveProlongation
      }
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

object EmitMgardFp32RecomposeLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32RecomposeLevel64,
    Array("--target-dir", "build/mgard_fp32_recompose_level64"))
}
