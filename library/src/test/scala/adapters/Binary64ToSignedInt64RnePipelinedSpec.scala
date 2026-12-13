/*
 * ReMoZ | adapters | Binary64ToSignedInt64RnePipelinedSpec
 *
 * - Match nearest-even and canonical rejection on directed edges.
 * - Accept one request per cycle and remain exact under backpressure.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.Queue
import scala.util.Random
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

/** Exact contract and elastic-service checks for the throughput candidate. */
class Binary64ToSignedInt64RnePipelinedSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val Mask64 = (BigInt(1) << 64) - 1
  private def bits(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) & Mask64
  private def signedBits(value: Long): BigInt = BigInt(value) & Mask64

  private final case class Expected(value: BigInt, valid: Boolean, inexact: Boolean)
  private def accepted(value: Double): Expected = {
    val rounded = Math.rint(value)
    Expected(signedBits(rounded.toLong), valid = true,
      inexact = value != rounded)
  }
  private val rejected = Expected(BigInt(0), valid = false, inexact = false)

  behavior of "Binary64ToSignedInt64RnePipelined"

  it should "match nearest-even and canonical rejection on directed edges" in {
    val cases = Seq(
      0.0 -> accepted(0.0),
      -0.0 -> accepted(-0.0),
      0.5 -> accepted(0.5),
      1.5 -> accepted(1.5),
      2.5 -> accepted(2.5),
      -1.5 -> accepted(-1.5),
      -2.5 -> accepted(-2.5),
      (Math.scalb(1.0, 62) - 512.0) ->
        Expected(signedBits((1L << 62) - 512L), valid = true, inexact = false),
      -Math.scalb(1.0, 63) ->
        Expected(signedBits(Long.MinValue), valid = true, inexact = false),
      Math.scalb(1.0, 63) -> rejected,
      Double.PositiveInfinity -> rejected,
      Double.NegativeInfinity -> rejected,
      Double.NaN -> rejected)

    test(new Binary64ToSignedInt64RnePipelined) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cases.foreach { case (operand, expected) =>
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.storedBits.poke(bits(operand).U)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
        dut.io.out.bits.valueBits.expect(expected.value.U)
        dut.io.out.bits.isValid.expect(expected.valid.B)
        dut.io.out.bits.inexact.expect(expected.inexact.B)
        dut.clock.step()
      }
    }
  }

  it should "accept one request per cycle and remain exact under backpressure" in {
    val random = new Random(0x4250363450495045L)
    val operands = Vector.tabulate(1024) { index =>
      val whole = random.nextInt(2000000) - 1000000
      val fraction = index % 4 match {
        case 0 => 0.0
        case 1 => 0.5
        case 2 => -0.5
        case _ => 0.25
      }
      whole.toDouble + fraction
    }
    val expected = operands.map(accepted)

    test(new Binary64ToSignedInt64RnePipelined) { dut =>
      val pending = Queue.empty[Expected]
      var sent = 0
      var received = 0
      var cycles = 0
      var consecutiveAccepts = 0
      var maximumConsecutiveAccepts = 0
      while (received < operands.size && cycles < 10000) {
        val ready = (cycles % 11) != 6 && (cycles % 11) != 7
        dut.io.out.ready.poke(ready.B)
        dut.io.in.valid.poke((sent < operands.size).B)
        if (sent < operands.size)
          dut.io.in.bits.storedBits.poke(bits(operands(sent)).U)

        val inFire = sent < operands.size && dut.io.in.ready.peekBoolean()
        val outFire = ready && dut.io.out.valid.peekBoolean()
        if (outFire) {
          val next = pending.dequeue()
          dut.io.out.bits.valueBits.expect(next.value.U)
          dut.io.out.bits.isValid.expect(next.valid.B)
          dut.io.out.bits.inexact.expect(next.inexact.B)
          received += 1
        }
        if (inFire) {
          pending.enqueue(expected(sent))
          sent += 1
          consecutiveAccepts += 1
          maximumConsecutiveAccepts = maximumConsecutiveAccepts.max(consecutiveAccepts)
        } else {
          consecutiveAccepts = 0
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sent == operands.size && received == operands.size)
      assert(pending.isEmpty)
      assert(maximumConsecutiveAccepts >= 4,
        s"pipeline never demonstrated consecutive acceptance: $maximumConsecutiveAccepts")
    }
  }

  it should "deliver 64 exact values in 67 cycles with first output at cycle 4" in {
    test(new Binary64ToSignedInt64RnePipelined) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0
      var received = 0
      var cycles = 0
      var first = 0
      while (received < 64 && cycles < 100) {
        dut.io.in.valid.poke((sent < 64).B)
        if (sent < 64) dut.io.in.bits.storedBits.poke(bits((sent + 1).toDouble).U)
        val inFire = sent < 64 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.valueBits.expect((received + 1).U)
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.inexact.expect(false.B)
          received += 1
        }
        dut.clock.step()
        cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == 64 && received == 64)
      assert(cycles == 67 && first == 4, s"cycles=$cycles first=$first")
      val output = Paths.get(
        "../evaluation/results/step2_binary64_rne_converter_architecture_study_20260929/standalone_candidate_cycles.csv")
        .toAbsolutePath.normalize()
      Files.createDirectories(output.getParent)
      Files.write(output, (
        "architecture,work_items,total_cycles,first_output_cycles,work_items_per_cycle\n" +
        f"three-stage-pipelined,64,$cycles,$first,${64.0 / cycles}%.12f\n")
        .getBytes(StandardCharsets.UTF_8))
    }
  }
}
