/*
 * ReMoZ | shared / deltavarint | DeltaVarIntCompressorSpec
 *
 * - Match the independent byte model through a stalled wide output.
 * - Complete an empty configured frame without emitting a beat.
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.DeltaVarIntGolden
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks the composed compressor byte-for-byte against an independent model. */
class DeltaVarIntCompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaVarIntCompressor"

  it should "match the independent byte model through a stalled wide output" in {
    test(new DeltaVarIntCompressor(sampleBits = 32, outBytes = 4, moduleId = 100)) { dut =>
      val samples = Seq[BigInt](0, 1, -1, 127, -128, 100000, -100000,
        BigInt(Int.MaxValue), BigInt(Int.MinValue), 42)
      val expectedBytes = DeltaVarIntGolden.compress(samples)
      val observedBytes = ArrayBuffer.empty[Int]
      val observedMarkers = ArrayBuffer.empty[(Boolean, Boolean)]
      val random = new Random(0xc0dec)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(
        dut.io.cfg.bits,
        frameId = 11,
        inputItems = samples.size,
        sourceItems = samples.size,
        elementBits = 32,
        signed = true
      )
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0

      while (observedBytes.size < expectedBytes.size && cycles < 5000) {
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

        if (outFire) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          for (lane <- 0 until count) observedBytes += ((data >> (8 * lane)) & 0xff).toInt
          observedMarkers += ((
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(sendIndex == samples.size)
      assert(observedBytes.toSeq == expectedBytes)
      assert(observedMarkers.head._1)
      assert(observedMarkers.last._2)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.frameId.expect(11.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(samples.size.U)
      dut.io.result.bits.outputItems(0).expect(expectedBytes.size.U)
      dut.io.result.bits.outputBytes(0).expect(expectedBytes.size.U)
    }
  }

  it should "complete an empty configured frame without emitting a beat" in {
    test(new DeltaVarIntCompressor(sampleBits = 32, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, 2, 0, 0, elementBits = 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }

  it should "reject a configuration that declares unsigned source samples" in {
    test(new DeltaVarIntCompressor(sampleBits = 32, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, 4, 1, 1, elementBits = 32, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
    }
  }
}
