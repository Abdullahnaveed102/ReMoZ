/*
 * ReMoZ | mgard | MgardFp32CoefficientCodec64Spec
 *
 * - Derive the quantum and match every official signed index.
 * - Derive the same quantum and match every official coefficient.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** Full official coefficient/index vectors through MGARD tolerance wrappers. */
class MgardFp32CoefficientCodec64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val tolerance = BigInt(
    java.lang.Float.floatToRawIntBits(0.001F) & 0xffffffffL)

  private def words32(fileName: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(
      Mgard64Reference.bytes(fileName)).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }
  private def words64(fileName: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(
      Mgard64Reference.bytes(fileName)).order(ByteOrder.LITTLE_ENDIAN)
    val mask = (BigInt(1) << 64) - 1
    (0 until 64).map(_ => BigInt(bytes.getLong()) & mask)
  }

  behavior of "MGARD FP32 coefficient codec"

  it should "derive the quantum and match every official signed index" in {
    val input = words32("multilevel_coefficients_fp32.bin")
    val expected = words64("quantized_i64.bin")
    test(new MgardFp32CoefficientQuantizer64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.cfg.bits.toleranceBits.poke(tolerance.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        input.indices.foreach { index =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.samples(0).poke(input(index).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 63).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
          dut.io.out.bits.codes(0).expect(expected(index).U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 63).B)
          dut.clock.step()
        }
      }
  }

  it should "derive the same quantum and match every official coefficient" in {
    val input = words64("quantized_i64.bin")
    val expected = words32("dequantized_coefficients_fp32.bin")
    test(new MgardFp32CoefficientDequantizer64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.cfg.bits.toleranceBits.poke(tolerance.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        input.indices.foreach { index =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.codes(0).poke(input(index).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 63).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
          dut.io.out.bits.samples(0).expect(expected(index).U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 63).B)
          dut.clock.step()
        }
      }
  }
}
