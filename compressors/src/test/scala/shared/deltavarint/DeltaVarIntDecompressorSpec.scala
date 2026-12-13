/*
 * ReMoZ | shared / deltavarint | DeltaVarIntDecompressorSpec
 *
 * - Reconstruct the original signed frame through randomized stalls.
 * - Return MalformedStream for an unterminated final ULEB128 code.
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.DeltaVarIntGolden
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact reconstruction and top-level malformed-stream completion. */
class DeltaVarIntDecompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DeltaVarIntDecompressor"

  it should "reconstruct the original signed frame through randomized stalls" in {
    test(new DeltaVarIntDecompressor(sampleBits = 32, inBytes = 4, moduleId = 101)) { dut =>
      val samples = Seq[BigInt](0, 1, -1, 127, -128, 100000, -100000,
        BigInt(Int.MaxValue), BigInt(Int.MinValue), 42)
      val compressed = DeltaVarIntGolden.compress(samples)
      val inputBeats = DeltaVarIntGolden.pack(compressed, busBytes = 4)
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0xdecaf)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(
        dut.io.cfg.bits,
        frameId = 12,
        inputItems = compressed.size,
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

      while (observed.size < samples.size && cycles < 5000) {
        if (!holding && sendIndex < inputBeats.size && random.nextBoolean()) holding = true

        if (holding) {
          val (data, count, start, end) = inputBeats(sendIndex)
          pokeByteBeat(dut.io.in.bits, data, count, start, end)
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

      assert(sendIndex == inputBeats.size)
      assert(observed.toSeq == samples.map(signedBits(_, 32)))

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.result.valid.peek().litToBoolean) dut.clock.step()
      dut.io.result.bits.frameId.expect(12.U)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(compressed.size.U)
      dut.io.result.bits.outputItems(0).expect(samples.size.U)
      dut.io.result.bits.outputBytes(0).expect(0.U)
    }
  }

  it should "return MalformedStream for an unterminated final ULEB128 code" in {
    test(new DeltaVarIntDecompressor(sampleBits = 32, inBytes = 4, moduleId = 101)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      pokeCommand(dut.io.cfg.bits, 13, 1, 1, elementBits = 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      pokeByteBeat(dut.io.in.bits, data = 0x80, nBytes = 1, start = true, end = true)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 50) {
        dut.clock.step()
        cycles += 1
      }

      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.result.bits.inputItems.expect(1.U)
    }
  }
}
