/*
 * ReMoZ | characterization | Step2ArithmeticServiceSpec
 *
 * - Measure thirteen exact arithmetic services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.quantization._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Representative exact latency points for reusable scalar arithmetic. */
class Step2ArithmeticServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 arithmetic service characterization"

  private final case class Result(
      caseName: String,
      sourceType: String,
      totalCycles: Int,
      serviceRateClass: String,
      workload: String
  )

  private def bits32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)
  private def bits64(value: Double): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value)) &
      ((BigInt(1) << 64) - 1)

  /** Cycle one accepts the request; the returned cycle accepts the result. */
  private def waitAndAccept(
      valid: Bool,
      clock: Clock,
      limit: Int = 4096
  )(check: => Unit): Int = {
    var cycles = 1
    while (!valid.peekBoolean() && cycles < limit) {
      clock.step()
      cycles += 1
    }
    assert(cycles < limit, "arithmetic service timed out")
    check
    clock.step()
    cycles + 1
  }

  it should "measure thirteen exact arithmetic services" in {
    val results = ArrayBuffer.empty[Result]

    test(new Binary32AddSubRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits32(1.5f).U)
      dut.io.in.bits.rhsBits.poke(bits32(2.25f).U)
      dut.io.in.bits.subtract.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits32(3.75f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary32_add_sub_rne_step2", "Binary32AddSubRne",
        cycles, "single-request-elastic-two-stage", "1.5 + 2.25")
    }

    test(new Binary32AddSubRneIterative) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits32(1.5f).U)
      dut.io.in.bits.rhsBits.poke(bits32(2.25f).U)
      dut.io.in.bits.subtract.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits32(3.75f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary32_add_sub_iterative_step2",
        "Binary32AddSubRneIterative", cycles,
        "single-request-iterative-normalize-round", "1.5 + 2.25")
    }

    test(new Binary32MulRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits32(1.5f).U)
      dut.io.in.bits.rhsBits.poke(bits32(2.0f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits32(3.0f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary32_mul_rne_step2", "Binary32MulRne", cycles,
        "single-request-elastic-four-stage", "1.5 * 2.0")
    }

    test(new Binary32MulRneIterative) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits32(1.5f).U)
      dut.io.in.bits.rhsBits.poke(bits32(2.0f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits32(3.0f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary32_mul_iterative_step2",
        "Binary32MulRneIterative", cycles,
        "single-request-iterative-significand-product", "1.5 * 2.0")
    }

    test(new Binary32DivRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.numeratorBits.poke(bits32(6.0f).U)
      dut.io.in.bits.denominatorBits.poke(bits32(2.0f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits32(3.0f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary32_div_rne_step2", "Binary32DivRne", cycles,
        "single-request-hardfloat-iterative-divide", "6.0 / 2.0")
    }

    test(new Binary64AddSubRneIterative) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits64(1.5).U)
      dut.io.in.bits.rhsBits.poke(bits64(2.25).U)
      dut.io.in.bits.subtract.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits64(3.75).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary64_add_sub_iterative_step2",
        "Binary64AddSubRneIterative", cycles,
        "single-request-iterative-normalize-round", "1.5 + 2.25")
    }

    test(new Binary64MulRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.lhsBits.poke(bits64(1.5).U)
      dut.io.in.bits.rhsBits.poke(bits64(2.0).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits64(3.0).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary64_mul_rne_step2", "Binary64MulRne", cycles,
        "single-request-partial-product-pipeline", "1.5 * 2.0")
    }

    test(new Binary64DivRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.numeratorBits.poke(bits64(6.0).U)
      dut.io.in.bits.denominatorBits.poke(bits64(2.0).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits64(3.0).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary64_div_rne_step2", "Binary64DivRne", cycles,
        "single-request-hardfloat-iterative-divide", "6.0 / 2.0")
    }

    test(new Binary32SignedCoefficientScaleAddRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.predictionBits.poke(bits32(1.0f).U)
      dut.io.in.bits.coefficient.poke(2.S)
      dut.io.in.bits.scaleBits.poke(bits64(0.5).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.reconstructedBits.expect(bits32(2.0f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
        dut.io.out.bits.isValid.expect(true.B)
      }
      results += Result("binary32_signed_scale_add_step2",
        "Binary32SignedCoefficientScaleAddRne", cycles,
        "single-request-mixed-precision-composition", "1.0 + 2 * 0.5")
    }

    test(new Binary64SymmetricLiftingUpdate) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.centerBits.poke(bits64(10.0).U)
      dut.io.in.bits.leftBits.poke(bits64(2.0).U)
      dut.io.in.bits.rightBits.poke(bits64(4.0).U)
      dut.io.in.bits.coefficientBits.poke(bits64(0.5).U)
      dut.io.in.bits.subtractProduct.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.storedBits.expect(bits64(13.0).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
      }
      results += Result("binary64_symmetric_lifting_update_step2",
        "Binary64SymmetricLiftingUpdate", cycles,
        "single-request-three-operation-lifting-composition",
        "10.0 + 0.5 * (2.0 + 4.0)")
    }

    test(new Binary32NonnegativeFloor(17)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.valueBits.poke(bits32(3.75f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.value.expect(3.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.io.out.bits.inexact.expect(true.B)
      }
      results += Result("binary32_nonnegative_floor_step2",
        "Binary32NonnegativeFloor", cycles,
        "single-request-elastic-combinational-conversion", "floor(3.75)")
    }

    test(new Binary32LinearDequantizerRne) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.indexBits.poke(2.U)
      dut.io.in.bits.quantumBits.poke(bits32(0.5f).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.coefficientBits.expect(bits32(1.0f).U)
        dut.io.out.bits.exceptionFlags.expect(0.U)
        dut.io.out.bits.isValid.expect(true.B)
      }
      results += Result("binary32_linear_dequantizer_step2",
        "Binary32LinearDequantizerRne", cycles,
        "single-request-convert-then-iterative-multiply", "2 * 0.5")
    }

    test(new PipelinedUnsignedMultiplier32) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.operandA.poke(7.U)
      dut.io.in.bits.operandB.poke(9.U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      val cycles = waitAndAccept(dut.io.out.valid, dut.clock) {
        dut.io.out.bits.expect(63.U)
      }
      results += Result("pipelined_unsigned_multiplier32_step2",
        "PipelinedUnsignedMultiplier32", cycles,
        "single-request-three-stage-partial-product", "7 * 9")
    }

    assert(results.size == 13)
    val header = Seq(
      "case_name", "source_type", "work_items", "total_cycles",
      "first_output_cycles", "input_span_cycles", "output_span_cycles",
      "service_rate_class", "workload", "work_items_per_cycle"
    ).mkString(",")
    val lines = results.map { result =>
      Seq(
        result.caseName, result.sourceType, 1, result.totalCycles,
        result.totalCycles, 1, 1, result.serviceRateClass, result.workload,
        f"${1.0 / result.totalCycles}%.12f"
      ).mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_arithmetic_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
