/*
 * ReMoZ | quantization | Binary32MultiplyChoice
 *
 * Elaboration-time choice.
 * - Method: bind.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.DecoupledIO

/** Elaboration-time choice. No run-time mux, buffering, or format adaptation.
  * A client advances on handshakes, not a fixed number of cycles.
  */
sealed trait Binary32MultiplyChoice
object Binary32MultiplyChoice {
  case object Iterative extends Binary32MultiplyChoice
  case object Pipelined extends Binary32MultiplyChoice

  /** Scala-only handle for the selected existing child; adds no hardware. */
  final class Bound private[quantization] (
      val in: DecoupledIO[Binary32MulRneRequest],
      val out: DecoupledIO[Binary32MulRneResult]) {
    def io: Bound = this
  }
  def bind(choice: Binary32MultiplyChoice, name: String): Bound = choice match {
    case Iterative =>
      val m = Module(new Binary32MulRneIterative).suggestName(name)
      new Bound(m.io.in, m.io.out)
    case Pipelined =>
      val m = Module(new Binary32MulRne).suggestName(name)
      new Bound(m.io.in, m.io.out)
  }
}
