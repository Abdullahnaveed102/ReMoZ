/*
 * ReMoZ | mgard | MgardFp32RawIndexCodec64Spec
 *
 * - Emit the exact official 512-byte signed-index frame.
 * - Recover the exact official reconstructed FP32 frame.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** End-to-end checks against the retained official MGARD oracle artifacts. */
class MgardFp32RawIndexCodec64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val tolerance = BigInt(
    java.lang.Float.floatToRawIntBits(0.001F) & 0xffffffffL)

  private def words32(name: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(
      Mgard64Reference.bytes(name)).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  behavior of "MGARD FP32 raw-index byte codec"

  it should "emit the exact official 512-byte signed-index frame" in {
    val input = words32("input_fp32.bin")
    val expected = Mgard64Reference.bytes("quantized_i64.bin")
      .map(_ & 0xff).toIndexedSeq
    assert(expected.size == 512)

    test(new MgardFp32RawIndexCompressor64)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(250000)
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
        }

        expected.indices.foreach { index =>
          while (!dut.io.out.valid.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.out.bits.data.expect(expected(index).U)
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 511).B)
          dut.clock.step()
        }
      }
  }

  it should "recover the exact official reconstructed FP32 frame" in {
    val input = Mgard64Reference.bytes("quantized_i64.bin")
      .map(_ & 0xff).toIndexedSeq
    val expected = words32("reconstructed_fp32.bin")

    test(new MgardFp32RawIndexDecompressor64)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(250000)
        dut.io.cfg.bits.toleranceBits.poke(tolerance.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        input.indices.foreach { index =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.data.poke(input(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 511).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
        }

        expected.indices.foreach { index =>
          while (!dut.io.out.valid.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.out.bits.samples(0).expect(expected(index).U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 63).B)
          dut.clock.step()
        }
      }
  }
}
