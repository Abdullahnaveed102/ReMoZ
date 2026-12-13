/*
 * ReMoZ | adapters | BFloat16LittleEndianTransportSpec
 *
 * - Preserve special encodings and NaN payloads under backpressure.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.SampleBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private class BFloat16LittleEndianRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, 16)))
    val out = Decoupled(new SampleBeat(1, 16))
    val error = Output(Bool())
  })

  private val serializer = Module(
    new ScalarFormatLittleEndianSerializer(ScalarFormat.BFloat16)
  )
  private val parser = Module(
    new ScalarFormatLittleEndianParser(ScalarFormat.BFloat16)
  )
  serializer.io.in <> io.in
  parser.io.in <> serializer.io.out
  io.out <> parser.io.out
  io.error := serializer.io.error.valid || parser.io.error.valid
}

/** Exact stored-bit coverage for bfloat16; no floating-point arithmetic occurs. */
class BFloat16LittleEndianTransportSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "bfloat16 little-endian transport"

  it should "preserve special encodings and NaN payloads under backpressure" in {
    val patterns = Seq(
      0x0000, // +0
      0x8000, // -0
      0x0001, // smallest positive subnormal
      0x8001, // smallest negative subnormal
      0x3f80, // +1.0
      0xc000, // -2.0
      0x7f80, // +infinity
      0xff80, // -infinity
      0x7fc0, // quiet NaN
      0x7f81, // signaling NaN payload
      0xffc5, // signed quiet NaN payload
      0x7fff  // largest positive NaN payload
    ).map(BigInt(_))

    test(new BFloat16LittleEndianRoundTripHarness) { dut =>
      val random = new Random(0xbf16L)
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      var inputIndex = 0
      var sourceHolding = false
      var stalled: Option[(BigInt, Boolean, Boolean)] = None
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < patterns.size && cycles < 3000) {
        if (!sourceHolding && inputIndex < patterns.size && random.nextBoolean())
          sourceHolding = true

        dut.io.in.valid.poke(sourceHolding.B)
        if (inputIndex < patterns.size) {
          dut.io.in.bits.samples(0).poke(patterns(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex == patterns.size - 1).B)
        }

        val sinkReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(sinkReady.B)
        val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outputValid = dut.io.out.valid.peek().litToBoolean

        stalled.foreach { expected =>
          assert(outputValid, "bfloat16 transport withdrew valid while stalled")
          assert((
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ) == expected, "bfloat16 transport changed a reserved sample")
        }

        if (outputValid) {
          dut.io.out.bits.nSamples.expect(1.U)
          val current = (
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
          if (sinkReady) {
            observed += current
            stalled = None
          } else stalled = Some(current)
        }

        dut.io.error.expect(false.B)
        dut.clock.step()
        if (inputFire) {
          inputIndex += 1
          sourceHolding = false
        }
        cycles += 1
      }

      assert(cycles < 3000, "bfloat16 transport timed out")
      assert(inputIndex == patterns.size)
      assert(observed.map(_._1).toSeq == patterns)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == observed.size - 1)
      })
    }
  }
}
