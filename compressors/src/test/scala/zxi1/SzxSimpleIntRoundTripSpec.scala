/*
 * ReMoZ | zxi1 | SzxSimpleIntRoundTripSpec
 *
 * - Round-trip unsigned full-range values with partial blocks and stalls.
 * - Clear all format and block state across frames with different sizes and steps.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, pokeSzxConfig}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only graph proving the reference-compatible forward and inverse tops compose. */
class SzxSimpleIntRoundTripHarness(
    sampleBits: Int = 16,
    maxBlockSize: Int = 8,
    busBytes: Int = 4
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg   = Flipped(Decoupled(new SzxCodecConfig(maxBlockSize)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in               = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out              = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult   = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new SzxSimpleIntCompressor(sampleBits, maxBlockSize, busBytes))
  val decompressor = Module(new SzxSimpleIntDecompressor(sampleBits, maxBlockSize, busBytes))

  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** Stresses the complete hardware pair without relying on the software decoder. */
class SzxSimpleIntRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SZx simple integer hardware composition"

  it should "round-trip unsigned full-range values with partial blocks and stalls" in {
    test(new SzxSimpleIntRoundTripHarness(sampleBits = 16, maxBlockSize = 8, busBytes = 4)) { dut =>
      val random = new Random(0x525a58)
      val samples = Seq[BigInt](
        65535, 0, 32768,
        9, 9, 9,
        40000, 39999, 40001,
        1, 2
      )
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      pokeSzxConfig(dut.io.compressorCfg.bits, 61, samples.size, 16, blockSize = 3)
      pokeCommand(dut.io.decompressorCfg.bits, 61, 0, samples.size,
        elementBits = 16, signed = false)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)

      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 20000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) observed += dut.io.out.bits.samples(0).peek().litValue

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(sendIndex == samples.size)
      assert(observed.toSeq == samples)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.compressorResult.bits.blockCount.expect(4.U)
      dut.io.decompressorResult.bits.blockCount.expect(4.U)
    }
  }

  it should "clear all format and block state across frames with different sizes and steps" in {
    test(new SzxSimpleIntRoundTripHarness(sampleBits = 16, maxBlockSize = 8, busBytes = 4)) { dut =>
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      def runFrame(
          frameId: Int,
          blockSize: Int,
          quantStep: BigInt,
          samples: Seq[BigInt]
      ): Unit = {
        while (!dut.io.compressorCfg.ready.peek().litToBoolean ||
               !dut.io.decompressorCfg.ready.peek().litToBoolean) {
          dut.clock.step()
        }

        pokeSzxConfig(dut.io.compressorCfg.bits, frameId, samples.size, 16,
          blockSize, quantStep)
        pokeCommand(dut.io.decompressorCfg.bits, frameId, 0, samples.size,
          elementBits = 16, signed = false)
        dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
        dut.io.compressorCfg.valid.poke(true.B)
        dut.io.decompressorCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var sendIndex = 0
        var cycles = 0
        while (observed.size < samples.size && cycles < 10000) {
          if (sendIndex < samples.size) {
            pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
              start = sendIndex == 0, end = sendIndex == samples.size - 1)
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }

          val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean) {
            observed += dut.io.out.bits.samples(0).peek().litValue
          }
          dut.clock.step()
          if (inFire) sendIndex += 1
          cycles += 1
        }

        val expected = modularhwcomp.testutil.SzxSimpleIntGolden.reconstruct(
          samples, elementBits = 16, blockSize = blockSize, quantStep = quantStep
        )
        assert(cycles < 10000)
        assert(observed.toSeq == expected)
        dut.io.in.valid.poke(false.B)
        while (!dut.io.compressorResult.valid.peek().litToBoolean ||
               !dut.io.decompressorResult.valid.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
        dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
        val expectedBlocks = (samples.size + blockSize - 1) / blockSize
        dut.io.compressorResult.bits.blockCount.expect(expectedBlocks.U)
        dut.io.decompressorResult.bits.blockCount.expect(expectedBlocks.U)

        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)
        dut.clock.step()
        dut.io.compressorResult.ready.poke(false.B)
        dut.io.decompressorResult.ready.poke(false.B)
      }

      runFrame(71, blockSize = 4, quantStep = 1, samples = Seq[BigInt](1, 1, 1, 1, 2))
      runFrame(72, blockSize = 3, quantStep = 9,
        samples = Seq[BigInt](65535, 65534, 0, 42))
      runFrame(73, blockSize = 2, quantStep = BigInt("ffffffff", 16),
        samples = Seq[BigInt](10, 11, 65535))
    }
  }
  it should "compose lossily within the configured error bound" in {
    test(new SzxSimpleIntRoundTripHarness(sampleBits = 16, maxBlockSize = 8, busBytes = 4)) { dut =>
      val samples = Seq[BigInt](10, 11, 12, 17, 65534, 65535, 77, 77, 1000)
      val step = 7
      val expected = modularhwcomp.testutil.SzxSimpleIntGolden.reconstruct(
        samples, elementBits = 16, blockSize = 4, quantStep = step
      )
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x1055)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      pokeSzxConfig(dut.io.compressorCfg.bits, 62, samples.size, 16,
        blockSize = 4, quantStep = step)
      pokeCommand(dut.io.decompressorCfg.bits, 62, 0, samples.size,
        elementBits = 16, signed = false)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < samples.size && cycles < 20000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(dut.io.in.bits, samples(sendIndex),
            start = sendIndex == 0, end = sendIndex == samples.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(observed.toSeq == expected)
      samples.zip(observed).foreach { case (source, decoded) =>
        assert((source - decoded).abs <= step / 2)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.compressorResult.bits.blockCount.expect(3.U)
      dut.io.decompressorResult.bits.blockCount.expect(3.U)
    }
  }

}
