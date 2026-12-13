/*
 * ReMoZ | quantization | Binary32LinearQuantizationSpec
 *
 * - Match all 64 official MGARD signed indices exactly.
 * - Reject zero negative nonfinite quantum and nonfinite coefficient.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference

/** Exact MGARD-oracle and malformed-domain tests for reusable linear coding. */
class Binary32LinearQuantizationSpec extends AnyFlatSpec
    with ChiselScalatestTester {

  private def fp32Bits(name: String): Seq[BigInt] = {
    val bytes = Mgard64Reference.bytes(name)
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Seq.fill(bytes.length / 4)(BigInt(buffer.getInt() & 0xffffffffL))
  }

  private def int64Bits(name: String): Seq[BigInt] = {
    val bytes = Mgard64Reference.bytes(name)
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    val mask = (BigInt(1) << 64) - 1
    Seq.fill(bytes.length / 8)(BigInt(buffer.getLong()) & mask)
  }

  private val quantumBits = BigInt(
    java.lang.Float.floatToRawIntBits(0.001F / 14.0F) & 0xffffffffL)

  behavior of "Binary32LinearQuantizerRna"

  it should "match all 64 official MGARD signed indices exactly" in {
    val coefficients = fp32Bits("multilevel_coefficients_fp32.bin")
    val expected = int64Bits("quantized_i64.bin")
    assert(coefficients.size == 64 && expected.size == 64)
    test(new Binary32LinearQuantizerRna) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      coefficients.zip(expected).foreach { case (coefficient, index) =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.coefficientBits.poke(coefficient.U)
        dut.io.in.bits.quantumBits.poke(quantumBits.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 256) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 256, "linear quantizer timed out")
        dut.io.out.bits.indexBits.expect(index.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "reject zero negative nonfinite quantum and nonfinite coefficient" in {
    val one = BigInt("3f800000", 16)
    val invalid = Seq(
      (one, BigInt(0)),
      (one, BigInt("bf800000", 16)),
      (one, BigInt("7f800000", 16)),
      (BigInt("7fc12345", 16), quantumBits))
    test(new Binary32LinearQuantizerRna) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      invalid.foreach { case (coefficient, quantum) =>
        dut.io.in.bits.coefficientBits.poke(coefficient.U)
        dut.io.in.bits.quantumBits.poke(quantum.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.indexBits.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  behavior of "Binary32LinearDequantizerRne"

  it should "match all 64 official MGARD dequantized coefficients exactly" in {
    val indices = int64Bits("quantized_i64.bin")
    val expected = fp32Bits("dequantized_coefficients_fp32.bin")
    assert(indices.size == 64 && expected.size == 64)
    test(new Binary32LinearDequantizerRne) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      indices.zip(expected).foreach { case (index, coefficient) =>
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.in.bits.indexBits.poke(index.U)
        dut.io.in.bits.quantumBits.poke(quantumBits.U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        var wait = 0
        while (!dut.io.out.valid.peek().litToBoolean && wait < 64) {
          dut.clock.step()
          wait += 1
        }
        assert(wait < 64, "linear dequantizer timed out")
        dut.io.out.bits.coefficientBits.expect(coefficient.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }
}
