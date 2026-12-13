/*
 * ReMoZ | sperr | SperrFp32PweCodec256Spec
 *
 * - Produce the exact official v0.8.5 byte stream.
 * - Reconstruct the exact official FP32 output under stalls.
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** End-to-end official-oracle checks for the selected complete SPERR profile. */
class SperrFp32PweCodec256Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "complete SPERR FP32 16x16 PWE codec"

  private val verilatorAnnotations = Seq(VerilatorBackendAnnotation)

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val evidence = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906")
  private val sourcePath = root.resolve(
    "compressors/00_original/SPERR/test_data/16x16.float")

  private def words32(path: java.nio.file.Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 4)(
      BigInt(buffer.getInt()) & 0xffffffffL)
  }

  private val source = words32(sourcePath)
  private val expectedStream = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01.sperr")).map(_ & 0xff).toVector
  private val expectedReconstruction = words32(evidence.resolve(
    "official_16x16_pwe_0p01.reconstructed.f32"))
  private val pweBits = BigInt(
    java.lang.Double.doubleToRawLongBits(0.01)) & ((BigInt(1) << 64) - 1)

  it should "produce the exact official v0.8.5 byte stream" in {
    test(new SperrFp32PweCompressor256).withAnnotations(verilatorAnnotations) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(117.U)
      dut.io.cfg.bits.pweBits.poke(pweBits.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.samples(0).poke(source.head.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(17.U)
      dut.io.cfg.bits.pweBits.poke(pweBits.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      source.zipWithIndex.foreach { case (word, index) =>
        dut.io.in.bits.samples(0).poke(word.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 255).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < expectedStream.size && cycles < 2000000) {
        val ready = cycles % 11 != 3 && cycles % 11 != 4
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          val index = observed.size
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect(
            (index == expectedStream.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000000, "complete compressor timed out")
      assert(observed.toVector == expectedStream)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.frameId.expect(17.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(256.U)
      dut.io.result.bits.outputBytes(0).expect(expectedStream.size.U)
    }
  }

  it should "reconstruct the exact official FP32 output under stalls" in {
    test(new SperrFp32PweDecompressor256).withAnnotations(verilatorAnnotations) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(123.U)
      dut.io.cfg.bits.inputBytes.poke(expectedStream.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.data.poke(expectedStream.head.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(23.U)
      dut.io.cfg.bits.inputBytes.poke(expectedStream.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      expectedStream.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == expectedStream.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val observed = ArrayBuffer.empty[BigInt]
      var cycles = 0
      while (observed.size < 256 && cycles < 1500000) {
        val ready = cycles % 7 != 2
        dut.io.out.ready.poke(ready.B)
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          val index = observed.size
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 255).B)
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1500000, "complete decompressor timed out")
      assert(observed.toVector == expectedReconstruction)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.frameId.expect(23.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(expectedStream.size.U)
      dut.io.result.bits.outputItems(0).expect(256.U)
      dut.io.result.bits.outputBytes(0).expect(1024.U)
    }
  }

  it should "retain a child parser error across the registered boundary" in {
    test(new SperrFp32PweDecompressor256)
        .withAnnotations(verilatorAnnotations) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.inputBytes.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 10) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 10, "registered parser error was not reported")
      dut.io.result.bits.frameId.expect(31.U)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.inputItems.expect(1.U)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }
}
