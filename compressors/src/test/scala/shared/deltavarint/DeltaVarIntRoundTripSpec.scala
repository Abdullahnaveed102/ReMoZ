/*
 * ReMoZ | shared / deltavarint | DeltaVarIntRoundTripSpec
 *
 * - Round-trip several frames worth of difficult values under end-to-end stalls.
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition proving that the two hardware pipelines interoperate. */
class DeltaVarIntRoundTripHarness(sampleBits: Int = 32, busBytes: Int = 4) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(new FrameCommand))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new DeltaVarIntCompressor(sampleBits, busBytes))
  val decompressor = Module(new DeltaVarIntDecompressor(sampleBits, busBytes))

  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** Drives the forward and inverse hardware together with end-to-end stalls. */
class DeltaVarIntRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaVarInt compressor/decompressor composition"

  it should "round-trip several frames worth of difficult values under end-to-end stalls" in {
    test(new DeltaVarIntRoundTripHarness(sampleBits = 32, busBytes = 4)) { dut =>
      val samples = Seq[BigInt](
        BigInt(Int.MinValue), BigInt(Int.MaxValue), BigInt(Int.MinValue),
        -500000, -1, 0, 1, 500000, 500001, 42
      )
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0x71c0de)

      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)

      pokeCommand(dut.io.compressorCfg.bits, 21, samples.size, samples.size,
        elementBits = 32, signed = true)
      pokeCommand(dut.io.decompressorCfg.bits, 21, 0, samples.size,
        elementBits = 32, signed = true)
      dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)

      dut.io.compressorCfg.valid.poke(true.B)
      dut.io.decompressorCfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0

      while (observed.size < samples.size && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true

        if (holding) {
          pokeSampleBeat(
            dut.io.in.bits,
            signedBits(samples(sendIndex), 32),
            start = sendIndex == 0,
            end = sendIndex == samples.size - 1
          )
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

      assert(sendIndex == samples.size)
      assert(observed.toSeq == samples.map(signedBits(_, 32)))

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.compressorResult.valid.peek().litToBoolean ||
             !dut.io.decompressorResult.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
      dut.io.decompressorResult.bits.outputItems(0).expect(samples.size.U)
    }
  }
}
