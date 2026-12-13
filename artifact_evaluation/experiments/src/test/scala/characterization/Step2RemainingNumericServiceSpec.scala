/*
 * ReMoZ | characterization | Step2RemainingNumericServiceSpec
 *
 * - Measure eleven exact numeric and prediction services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.prediction._
import modularhwcomp.quantization._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact representative services for the remaining public numeric modules. */
class Step2RemainingNumericServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 remaining numeric service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  private val Items = 8
  private def fp32(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  it should "measure eleven exact numeric and prediction services" in {
    val results = ArrayBuffer.empty[Result]

    test(new Binary32LinearCombinationRne(6)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 10000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.nTerms.poke(1.U)
          (0 until 6).foreach { index =>
            dut.io.in.bits.valueBits(index).poke(
              (if (index == 0) fp32(2.0F) else BigInt(0)).U)
            dut.io.in.bits.coefficientBits(index).poke(
              (if (index == 0) fp32(3.0F) else BigInt(0)).U)
          }
          dut.io.in.bits.finalScaleBits.poke(fp32(0.5F).U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp32(3.0F).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32LinearCombinationRne", Items, cycles, first,
        Items, Items, "iterative-binary32-linear-combination-service",
        "8 one-term binary32 combinations using exact 2 times 3 times one-half")
    }

    test(new Binary32RestrictionPairAddRne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 10000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.middleBits.poke(fp32(2.0F).U)
          dut.io.in.bits.leftAccumulatorBits.poke(fp32(1.0F).U)
          dut.io.in.bits.rightAccumulatorBits.poke(fp32(3.0F).U)
          dut.io.in.bits.leftWeightBits.poke(fp32(0.5F).U)
          dut.io.in.bits.rightWeightBits.poke(fp32(0.5F).U)
          dut.io.in.bits.reciprocalWidthBits.poke(fp32(1.0F).U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.leftBits.expect(fp32(2.0F).U)
          dut.io.out.bits.rightBits.expect(fp32(4.0F).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32RestrictionPairAddRne", Items, cycles, first,
        Items, Items, "iterative-binary32-restriction-pair-service",
        "8 exact symmetric pair restrictions with one shared arithmetic path")
    }

    test(new Binary32TridiagonalRowApplyRne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 10000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.lowerValueBits.poke(fp32(0.0F).U)
          dut.io.in.bits.centerValueBits.poke(fp32(2.0F).U)
          dut.io.in.bits.upperValueBits.poke(fp32(0.0F).U)
          dut.io.in.bits.lowerCoefficientBits.poke(fp32(0.0F).U)
          dut.io.in.bits.diagonalCoefficientBits.poke(fp32(0.5F).U)
          dut.io.in.bits.upperCoefficientBits.poke(fp32(0.0F).U)
          dut.io.in.bits.hasLower.poke(false.B)
          dut.io.in.bits.hasUpper.poke(false.B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp32(1.0F).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32TridiagonalRowApplyRne", Items, cycles, first,
        Items, Items, "iterative-binary32-tridiagonal-row-service",
        "8 exact center-only tridiagonal rows using a one-half diagonal")
    }

    test(new Binary32WeightedInterpolationAddRne) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 10000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.targetBits.poke(fp32(1.0F).U)
          dut.io.in.bits.leftBits.poke(fp32(2.0F).U)
          dut.io.in.bits.rightBits.poke(fp32(4.0F).U)
          dut.io.in.bits.leftWeightBits.poke(fp32(0.5F).U)
          dut.io.in.bits.rightWeightBits.poke(fp32(0.5F).U)
          dut.io.in.bits.reciprocalWidthBits.poke(fp32(1.0F).U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.storedBits.expect(fp32(4.0F).U)
          dut.io.out.bits.isValid.expect(true.B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32WeightedInterpolationAddRne", Items,
        cycles, first, Items, Items,
        "iterative-binary32-weighted-interpolation-service",
        "8 exact target-plus-two-neighbor weighted interpolation updates")
    }

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.coefficient.poke(1.S)
          dut.io.in.bits.binaryExponent.poke(0.S)
          dut.io.in.bits.blockScale.poke(0.S)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.metadataValid.expect(true.B)
          dut.io.out.bits.capacityAvailable.expect(true.B)
          dut.io.out.bits.radius.expect(1.U)
          dut.io.out.bits.step.expect(3.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Binary32OddLatticeRadiusDeriver", Items, cycles, first,
        Items, Items, "one-entry-elastic-lattice-radius-service",
        "8 exact unit-coefficient equal-scale odd-lattice derivations")
    }

    val FrameItems = 64
    test(new FramedBinary32LinearDequantizerRne(FrameItems)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.quantumBits.poke(fp32(2.0F).U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      while (received < FrameItems && cycles < 10000) {
        dut.io.in.valid.poke((sent < FrameItems).B)
        if (sent < FrameItems) {
          dut.io.in.bits.codes(0).poke(sent.U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == FrameItems - 1).B)
        }
        val inFire = sent < FrameItems && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.samples(0).expect(fp32((received * 2).toFloat).U)
          dut.io.out.bits.nSamples.expect(1.U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == FrameItems && received == FrameItems)
      results += Result("FramedBinary32LinearDequantizerRne", FrameItems,
        cycles, first, FrameItems, FrameItems,
        "framed-iterative-binary32-dequantization-service",
        "64 signed indices dequantized with exact binary32 quantum two")
    }

    test(new IterativeUnsignedDivider(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.dividend.poke((1000 + sent).U)
          dut.io.in.bits.divisor.poke(7.U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.quotient.expect(((1000 + received) / 7).U)
          dut.io.out.bits.remainder.expect(((1000 + received) % 7).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("IterativeUnsignedDivider", Items, cycles, first,
        Items, Items, "fixed-32-iteration-unsigned-division-service",
        "8 UInt32 dividends divided exactly by seven")
    }

    test(new IterativeAsymmetricUnsignedDivider(64, 32, 1)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.dividend.poke((1000000L + sent).U)
          dut.io.in.bits.divisor.poke(37.U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.quotient.expect(((1000000L + received) / 37).U)
          dut.io.out.bits.remainder.expect(((1000000L + received) % 37).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("IterativeAsymmetricUnsignedDivider", Items,
        cycles, first, Items, Items,
        "fixed-64-iteration-asymmetric-division-service",
        "8 UInt64 dividends divided exactly by one UInt32 divisor")
    }

    test(new IterativeCheckedOddLatticeQuantizer) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.value.poke((10 + sent * 3).S)
          dut.io.in.bits.base.poke(0.S)
          dut.io.in.bits.radius.poke(1.U)
          dut.io.in.bits.step.poke(3.U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val value = 10 + received * 3
          val code = value / 3
          val rounded = if (value % 3 > 1) code + 1 else code
          dut.io.out.bits.success.expect(true.B)
          dut.io.out.bits.code.expect(rounded.U)
          dut.io.out.bits.reconstructed.expect((rounded * 3).S)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("IterativeCheckedOddLatticeQuantizer", Items,
        cycles, first, Items, Items,
        "checked-64-iteration-odd-lattice-service",
        "8 exact radius-one step-three nearest-lattice requests")
    }

    test(new IterativeCheckedUnsignedProductToSigned64) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 2000) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.base.poke((-5).S)
          dut.io.in.bits.code.poke((7 + sent).U)
          dut.io.in.bits.step.poke(3.U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.success.expect(true.B)
          dut.io.out.bits.value.expect((-5 + (7 + received) * 3).S)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("IterativeCheckedUnsignedProductToSigned64", Items,
        cycles, first, Items, Items,
        "fixed-64-iteration-checked-product-service",
        "8 exact checked base plus code-times-step reconstructions")
    }

    test(new EarlyTerminatingCheckedUnsignedProductToSigned64) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 512) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.base.poke((-5).S)
          dut.io.in.bits.code.poke((7 + sent).U)
          dut.io.in.bits.step.poke(3.U)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.success.expect(true.B)
          dut.io.out.bits.value.expect((-5 + (7 + received) * 3).S)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("EarlyTerminatingCheckedUnsignedProductToSigned64",
        Items, cycles, first, Items, Items,
        "data-dependent-checked-product-service",
        "8 small-code exact checked reconstructions with early termination")
    }

    assert(results.size == 11)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("remaining_numeric_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_remaining_numeric_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
