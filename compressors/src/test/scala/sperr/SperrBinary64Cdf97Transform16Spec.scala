/*
 * ReMoZ | sperr | SperrBinary64Cdf97Transform16Spec
 *
 * - Match the pinned official one-level 16-point forward transform.
 * - Match the pinned official reciprocal synthesis and scatter.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact official-oracle, reciprocal, stall, marker, and reject checks. */
class SperrBinary64Cdf97Transform16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SperrBinary64Cdf97Transform16"

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val evidence = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906")

  private def words(path: Path, limit: Int = Int.MaxValue): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(math.min(buffer.remaining() / 8, limit))(
      BigInt(buffer.getLong()) & ((BigInt(1) << 64) - 1))
  }

  private def exercise(
      dut: SperrBinary64Cdf97Transform16,
      input: Vector[BigInt],
      expected: Vector[BigInt]): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
    input.zipWithIndex.foreach { case (word, index) =>
      dut.io.in.bits.samples(0).poke(word.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 15).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
    val observed = ArrayBuffer.empty[BigInt]
    var cycles = 0
    while (observed.size < 16 && cycles < 20000) {
      val ready = cycles % 9 != 3 && cycles % 9 != 4
      dut.io.out.ready.poke(ready.B)
      if (dut.io.out.valid.peek().litToBoolean && ready) {
        val index = observed.size
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == 15).B)
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000, "CDF9/7 transform timed out")
    assert(observed.toVector == expected)
  }

  it should "match the pinned official one-level 16-point forward transform" in {
    test(new SperrBinary64Cdf97Transform16(inverse = false)) { dut =>
      exercise(
        dut,
        words(evidence.resolve("official_16x16_conditioned.f64"), 16),
        words(evidence.resolve("official_first_row_cdf97.f64")))
    }
  }

  it should "match the pinned official reciprocal synthesis and scatter" in {
    test(new SperrBinary64Cdf97Transform16(inverse = true)) { dut =>
      exercise(
        dut,
        words(evidence.resolve("official_first_row_cdf97.f64")),
        words(evidence.resolve("official_first_row_cdf97_inverse.f64")))
    }
  }

  it should "consume and report malformed or non-finite first beats" in {
    test(new SperrBinary64Cdf97Transform16()) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.samples(0).poke(BigInt("7ff8000000000000", 16).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
