/*
 * ReMoZ | mgard | MgardFp32RawZstdCodec64Spec
 *
 * - Emit the exact legal 528-byte frame for the official MGARD vector.
 * - Recover the official bounded reconstruction from that frame.
 */

package modularhwcomp.pipelines.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** End-to-end byte and inverse checks for the bounded raw-Zstd correction. */
class MgardFp32RawZstdCodec64Spec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val tolerance = BigInt(
    java.lang.Float.floatToRawIntBits(0.001F) & 0xffffffffL)

  private def words32(name: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(Mgard64Reference.bytes(name))
      .order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def rawFrame(payload: IndexedSeq[Int]): IndexedSeq[Int] = {
    val count = payload.size.toLong
    val block = (count << 3) | 1L
    (Seq(0x28, 0xb5, 0x2f, 0xfd, 0xe0) ++
      (0 until 8).map(index => ((count >> (8 * index)) & 0xff).toInt) ++
      (0 until 3).map(index => ((block >> (8 * index)) & 0xff).toInt) ++
      payload).toIndexedSeq
  }

  behavior of "MGARD FP32 bounded raw-Zstd codec"

  it should "emit the exact legal 528-byte frame for the official MGARD vector" in {
    val input = words32("input_fp32.bin")
    val indices = Mgard64Reference.bytes("quantized_i64.bin")
      .map(_ & 0xff).toIndexedSeq
    val expected = rawFrame(indices)
    assert(expected.size == 528)

    test(new MgardFp32RawZstdCompressor64)
      .withAnnotations(Seq(VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(300000)
        dut.io.cfg.bits.toleranceBits.poke(tolerance.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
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

        dut.io.out.ready.poke(true.B)

        expected.indices.foreach { index =>
          while (!dut.io.out.valid.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.out.bits.data.expect(expected(index).U)
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 527).B)
          dut.clock.step()
        }
        dut.io.error.valid.expect(false.B)
      }
  }

  it should "recover the official bounded reconstruction from that frame" in {
    val indices = Mgard64Reference.bytes("quantized_i64.bin")
      .map(_ & 0xff).toIndexedSeq
    val input = rawFrame(indices)
    val expected = words32("reconstructed_fp32.bin")

    test(new MgardFp32RawZstdDecompressor64)
      .withAnnotations(Seq(VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(300000)
        dut.io.cfg.bits.toleranceBits.poke(tolerance.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        input.indices.foreach { index =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.data.poke(input(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 527).B)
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
        dut.io.error.valid.expect(false.B)
      }
  }
}
