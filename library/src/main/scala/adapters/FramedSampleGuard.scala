/*
 * ReMoZ | adapters | FramedSampleGuard
 *
 * - Inputs: cfg (FramedSampleGuardCommand), clear (Bool), in (SampleBeat).
 * - Outputs: out (SampleBeat), done (FramedSampleCompletion), error (StreamStatus).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._

/** Command that arms one exact-length framed-sample guard. */
class FramedSampleGuardCommand extends Bundle {
  val expectedSamples = UInt(64.W)
}

/**
  * Cfg-armed exact-length guard for one framed stream of scalar samples.
  *
  * Once armed, legal beats see no storage or additional scheduling: input ready
  * follows output ready, every field is preserved, and `done` accompanies the
  * final downstream transfer. Before configuration and after completion, the
  * data path remains closed.
  *
  * Wrong lane counts, start/end markers, early or late length, and excess
  * samples are never acknowledged or forwarded. They emit a recoverable
  * `ProtocolViolation` and close the guard until `clear`, preventing malformed
  * public traffic from reaching assertion-protected children. Clearing returns
  * the guard to a clean, unarmed frame boundary.
  */
class FramedSampleGuard(
    val scalarFormat: ScalarFormat,
    val lanes: Int = 1
) extends Module {
  require(scalarFormat != null, "scalarFormat cannot be null")
  require(lanes >= 1, "FramedSampleGuard lanes must be positive")

  private val sampleBits = scalarFormat.storageBits

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FramedSampleGuardCommand))
    val clear = Input(Bool())
    val in = Flipped(Decoupled(new SampleBeat(lanes, sampleBits)))
    val out = Decoupled(new SampleBeat(lanes, sampleBits))
    val done = Valid(new FramedSampleCompletion)
    val error = Valid(StreamStatus())
  })

  private val armedReg = RegInit(false.B)
  private val completedReg = RegInit(false.B)
  private val expectedSamplesReg = RegInit(0.U(64.W))
  private val acceptedSamplesReg = RegInit(0.U(64.W))

  io.cfg.ready := !armedReg && !completedReg && !io.clear

  private val laneCountValid =
    io.in.bits.nSamples >= 1.U && io.in.bits.nSamples <= lanes.U
  private val nextSamples = acceptedSamplesReg + io.in.bits.nSamples
  private val markerValid =
    io.in.bits.frameStart === (acceptedSamplesReg === 0.U) &&
      io.in.bits.frameEnd === (nextSamples === expectedSamplesReg)
  private val lengthValid =
    expectedSamplesReg =/= 0.U && nextSamples <= expectedSamplesReg
  private val malformed = !laneCountValid || !markerValid || !lengthValid

  // Invalid traffic is observed but not acknowledged. The lifecycle
  // controller sees the error in the same cycle and closes both public ports.
  io.out.valid := armedReg && io.in.valid && !malformed && !io.clear
  io.out.bits := io.in.bits
  io.in.ready := armedReg && !malformed && !io.clear && io.out.ready

  io.done.valid := io.out.fire && io.out.bits.frameEnd
  io.done.bits.acceptedSamples := nextSamples

  io.error.valid := io.in.valid && !io.clear &&
    ((armedReg && malformed) || completedReg)
  io.error.bits := StreamStatus.ProtocolViolation

  when(io.clear) {
    armedReg := false.B
    completedReg := false.B
    expectedSamplesReg := 0.U
    acceptedSamplesReg := 0.U
  }.elsewhen(io.cfg.fire) {
    armedReg := true.B
    completedReg := false.B
    expectedSamplesReg := io.cfg.bits.expectedSamples
    acceptedSamplesReg := 0.U
  }.elsewhen(io.error.valid) {
    armedReg := false.B
    completedReg := true.B
    acceptedSamplesReg := 0.U
  }.elsewhen(io.out.fire) {
    acceptedSamplesReg := nextSamples
    when(io.out.bits.frameEnd) {
      armedReg := false.B
      completedReg := true.B
    }
  }
}
