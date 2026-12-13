/*
 * ReMoZ | szp | SzpFp32StrictBoundSpec
 *
 * Check the reconstructed error against the configured bound.
 * - Reject invalid results and verify recovery under backpressure.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Errors are frame aborts, not successful upstream payloads with excess error.
  * Exercise both the compact test converter and the production converter.
  */
class SzpFp32StrictBoundSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "strict upstream SZp FP32 frame boundary"

  for (production <- Seq(false, true)) {
    it should s"reject invalid reconstructions and recover under stalls (production=$production)" in {
      test(new SzpFp32Compressor(128, 1,
        useSingleStageQuantizerConverter = production))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.result.ready.poke(false.B)
        dut.clock.step()

        def run(samples: Vector[BigInt], bound: BigInt,
                expected: StreamStatus.Type, accepted: Int,
                stallPrefix: Boolean = false): Unit = {
          dut.io.cfg.bits.frame.contractVersion.poke(1.U)
          dut.io.cfg.bits.frame.frameId.poke(81.U)
          dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
          dut.io.cfg.bits.frame.inputItemCount.poke(samples.length.U)
          dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
          dut.io.cfg.bits.frame.sourceItemCount.poke(samples.length.U)
          dut.io.cfg.bits.frame.elementBits.poke(32.U)
          dut.io.cfg.bits.frame.signedData.poke(false.B)
          dut.io.cfg.bits.frame.flags.poke(0.U)
          dut.io.cfg.bits.errorBoundBits.poke(bound.U)
          dut.io.cfg.valid.poke(true.B)
          var wait = 0
          while (!dut.io.cfg.ready.peek().litToBoolean && wait < 20) {
            dut.clock.step(); wait += 1
          }
          assert(wait < 20, "failed frame did not release configuration")
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
          var sent = 0
          var bytes = 0
          var ends = 0
          var cycles = 0
          var held: Option[(BigInt, BigInt, Boolean, Boolean)] = None
          // Holding the first prefix until after the arithmetic failure forces
          // abort to retire a stalled valid beat without withdrawing it.
          while (!dut.io.result.valid.peek().litToBoolean && cycles < 60000) {
            val ready = (!stallPrefix || cycles > 1500) && cycles % 13 > 3
            dut.io.out.ready.poke(ready.B)
            dut.io.in.valid.poke((sent < samples.length).B)
            if (sent < samples.length) {
              dut.io.in.bits.samples(0).poke(samples(sent).U)
              dut.io.in.bits.nSamples.poke(1.U)
              dut.io.in.bits.frameStart.poke((sent == 0).B)
              dut.io.in.bits.frameEnd.poke((sent + 1 == samples.length).B)
            }
            val valid = dut.io.out.valid.peek().litToBoolean
            val offered = (
              dut.io.out.bits.data.peek().litValue,
              dut.io.out.bits.nBytes.peek().litValue,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean)
            held.foreach { previous =>
              assert(valid, "abort withdrew a stalled valid output")
              assert(previous == offered, "output changed while stalled")
            }
            held = if (valid && !ready) Some(offered) else None
            if (valid && ready) {
              bytes += offered._2.toInt
              if (offered._4) ends += 1
            }
            if (sent < samples.length && dut.io.in.ready.peek().litToBoolean) sent += 1
            dut.clock.step(); cycles += 1
          }
          assert(cycles < 60000, "frame result timed out")
          dut.io.in.valid.poke(false.B)
          dut.io.result.bits.status.expect(expected)
          dut.io.result.bits.inputItems.expect(accepted.U)
          dut.io.result.bits.outputBytes(0).expect(bytes.U)
          dut.io.result.bits.outputItems(0).expect(bytes.U)
          assert(sent == accepted)
          if (expected == StreamStatus.Success) assert(ends == 1)
          else assert(ends == 0, "failed frame advertised a completed payload")
          if (accepted == 1 && expected != StreamStatus.Success) assert(bytes == 0)
          dut.io.out.ready.poke(true.B)
          for (_ <- 0 until 8) {
            dut.io.result.valid.expect(true.B)
            dut.io.result.bits.status.expect(expected)
            dut.io.out.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.result.ready.poke(true.B)
          dut.clock.step()
          dut.io.result.ready.poke(false.B)
        }

        val e = BigInt("3a83126f", 16)
        val tinyViolation = BigInt("3be56042", 16) // f32(.007), exact excess 2^-33
        val largeViolation = BigInt(java.lang.Float.floatToRawIntBits(740487.875f) & 0xffffffffL)
        run(Vector(largeViolation), e, StreamStatus.ErrorBoundViolation, 1)
        run(Vector(tinyViolation, BigInt(0)), e, StreamStatus.ErrorBoundViolation, 1)
        run(Vector(BigInt(0), tinyViolation, BigInt(0)), e,
          StreamStatus.ErrorBoundViolation, 2, stallPrefix = true)
        run(Vector.fill(65)(BigInt(0)) :+ tinyViolation, e,
          StreamStatus.ErrorBoundViolation, 66)
        // Each q is legal and reconstructs exactly; the adjacent signed C
        // subtraction / magnitude does not. This is not a wider-delta codec.
        run(Vector(BigInt("ce800000", 16), BigInt("4e800000", 16)),
          BigInt("3f800000", 16), StreamStatus.ArithmeticOverflow, 2)
        run(Vector(BigInt(0), BigInt("cf000000", 16)),
          BigInt("3f800000", 16), StreamStatus.ArithmeticOverflow, 2)
        // No external reset: inclusive equality and a full valid frame after
        // multiple aborts demonstrate preserved markers and child reset.
        run(Vector(e, e | (BigInt(1) << 31), BigInt(0)), e,
          StreamStatus.Success, 3)
      }
    }
  }
}
