/*
 * ReMoZ | storage | DecoupledFork2
 *
 * Send each input transaction to two consumers.
 * - Input: in supplies a single payload for both branches.
 * - Outputs: first and second may accept it on different cycles.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.DenseSideAtom

/**
  * Atomically broadcasts one decoupled transaction to two independent sinks.
  *
  * A one-entry reservation holds the payload until both branches accept it.
  * Either branch may stall without duplicating a transfer on the other branch,
  * and the input cannot advance until ownership has closed on both outputs.
  * The register also prevents either sink's ready path from reaching upstream.
  */
class DecoupledFork2[T <: Data](gen: T) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(gen))
    val first = Decoupled(gen)
    val second = Decoupled(gen)
  })

  private val payloadReg = Reg(gen)
  private val occupiedReg = RegInit(false.B)
  private val firstPendingReg = RegInit(false.B)
  private val secondPendingReg = RegInit(false.B)

  io.in.ready := !occupiedReg
  io.first.valid := occupiedReg && firstPendingReg
  io.first.bits := payloadReg
  io.second.valid := occupiedReg && secondPendingReg
  io.second.bits := payloadReg

  when(io.in.fire) {
    payloadReg := io.in.bits
    occupiedReg := true.B
    firstPendingReg := true.B
    secondPendingReg := true.B
  }

  when(io.first.fire) { firstPendingReg := false.B }
  when(io.second.fire) { secondPendingReg := false.B }

  private val firstCompletes = !firstPendingReg || io.first.fire
  private val secondCompletes = !secondPendingReg || io.second.fire
  when(occupiedReg && firstCompletes && secondCompletes) {
    occupiedReg := false.B
    firstPendingReg := false.B
    secondPendingReg := false.B
  }
}

/**
  * Emits the exact payload width selected by the PEH1 mapped-store/histogram
  * fork. The generic class remains datatype-polymorphic; this production-width
  * instance supplies standalone timing and resource evidence.
  */
object EmitDecoupledFork2DenseSideAtom7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DecoupledFork2(new DenseSideAtom(7, 16)),
    Array(
      "--target-dir",
      "build/decoupled_fork2_dense_side_atom_7x16"
    )
  )
}
