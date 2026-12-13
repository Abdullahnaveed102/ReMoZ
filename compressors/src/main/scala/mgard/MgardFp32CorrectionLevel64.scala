/*
 * ReMoZ | mgard | MgardFp32CorrectionLevel64
 *
 * - Inputs: cfg (MgardFp32LevelCommand64), in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Valid}
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/**
  * Complete MGARD one-level correction operator: mass, restriction, M^-1.
  *
  * The wrapper contributes no floating-point arithmetic. It sends the same
  * hierarchy command to `MgardFp32MassRestrictionLevel64` and
  * `MgardFp32MassInverseLevel64`, then streams the former into the latter.
  * Consequently the externally visible frame obeys one strict family contract
  * while all row, scatter, and Thomas arithmetic remains in reusable services.
  */
class MgardFp32CorrectionLevel64 extends Module {
  private object State extends ChiselEnum {
    val AwaitCommand, ConfigureMassRestriction, ConfigureMassInverse,
        Process = Value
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
  private val massRestriction = Module(new MgardFp32MassRestrictionLevel64)
  private val massInverse = Module(new MgardFp32MassInverseLevel64)

  io.cfg.ready := stateReg === AwaitCommand
  io.in.ready := stateReg === Process && massRestriction.io.in.ready
  io.out.valid := stateReg === Process && massInverse.io.out.valid
  io.out.bits := massInverse.io.out.bits

  massRestriction.io.cfg.valid := stateReg === ConfigureMassRestriction
  massRestriction.io.cfg.bits.level := levelReg
  massInverse.io.cfg.valid := stateReg === ConfigureMassInverse
  massInverse.io.cfg.bits.level := levelReg

  massRestriction.io.in.valid := stateReg === Process && io.in.valid
  massRestriction.io.in.bits := io.in.bits
  massRestriction.io.out.ready := stateReg === Process &&
    massInverse.io.in.ready
  massInverse.io.in.valid := stateReg === Process &&
    massRestriction.io.out.valid
  massInverse.io.in.bits := massRestriction.io.out.bits
  massInverse.io.out.ready := stateReg === Process && io.out.ready

  private val childError = massRestriction.io.error.valid ||
    massInverse.io.error.valid
  io.error.valid := childError
  io.error.bits := Mux(
    massRestriction.io.error.valid,
    massRestriction.io.error.bits,
    massInverse.io.error.bits)

  when(io.cfg.fire) {
    levelReg := io.cfg.bits.level
    stateReg := ConfigureMassRestriction
  }
  when(stateReg === ConfigureMassRestriction &&
      massRestriction.io.cfg.fire) {
    stateReg := ConfigureMassInverse
  }
  when(stateReg === ConfigureMassInverse && massInverse.io.cfg.fire) {
    stateReg := Process
  }
  when(childError) {
    stateReg := AwaitCommand
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    stateReg := AwaitCommand
  }
}

object EmitMgardFp32CorrectionLevel64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32CorrectionLevel64,
    Array("--target-dir", "build/mgard_fp32_correction_level64"))
}
