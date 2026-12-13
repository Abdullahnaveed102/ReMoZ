/*
 * ReMoZ | adapters | ScalarFormatLittleEndianSpec
 *
 * - Retain exact binary16 and binary32 bytes under randomized backpressure.
 * - Round-trip every IEEE special pattern without numeric interpretation.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{SampleBeat, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of the two exact scalar transport boundaries. */
private class ScalarFormatLittleEndianRoundTripHarness(
    format: ScalarFormat
) extends Module {
  private val sampleBits = ScalarFormatLittleEndian.requireSupported(format)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Output(Bool())
  })

  private val serializer = Module(new ScalarFormatLittleEndianSerializer(format))
  private val parser = Module(new ScalarFormatLittleEndianParser(format))

  serializer.io.in <> io.in
  parser.io.in <> serializer.io.out
  io.out <> parser.io.out
  io.error := serializer.io.error.valid || parser.io.error.valid
}

/**
  * Proves exact IEEE binary16/binary32 transport, not floating-point numeric
  * computation. Every expected value below is compared as a stored bit pattern.
  */
class ScalarFormatLittleEndianSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ScalarFormatLittleEndian transport"

  private val binary16Patterns = Seq(
    0x0000, // +0
    0x8000, // -0
    0x0001, // smallest positive subnormal
    0x8001, // smallest negative subnormal
    0x3c00, // +1.0, normal
    0xc000, // -2.0, normal
    0x7c00, // +infinity
    0xfc00, // -infinity
    0x7e00, // quiet NaN, canonical payload
    0x7c01, // signaling NaN payload 1
    0xfe55, // negative quiet NaN with payload
    0x7fff  // largest positive NaN payload
  ).map(BigInt(_))

  private val binary32Patterns = Seq(
    BigInt("00000000", 16), // +0
    BigInt("80000000", 16), // -0
    BigInt("00000001", 16), // smallest positive subnormal
    BigInt("80000001", 16), // smallest negative subnormal
    BigInt("3f800000", 16), // +1.0, normal
    BigInt("c0200000", 16), // -2.5, normal
    BigInt("7f800000", 16), // +infinity
    BigInt("ff800000", 16), // -infinity
    BigInt("7fc00000", 16), // quiet NaN, canonical payload
    BigInt("7f800001", 16), // signaling NaN payload 1
    BigInt("ffc12345", 16), // negative quiet NaN with payload
    BigInt("7fffffff", 16)  // largest positive NaN payload
  )

  private def checkSerializedBytes(
      format: ScalarFormat,
      values: Seq[BigInt],
      seed: Long
  ): Unit = {
    test(new ScalarFormatLittleEndianSerializer(format)) { dut =>
      val random = new Random(seed)
      val sampleBytes = format.storageBits / 8
      val expected = values.flatMap(value =>
        (0 until sampleBytes).map(index => ((value >> (index * 8)) & 0xff).toInt)
      )
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var inputIndex = 0
      var sourceHolding = false
      var stalledOutput: Option[(Int, Boolean, Boolean)] = None
      var cycles = 0

      while (observed.size < expected.size && cycles < 4000) {
        if (!sourceHolding && inputIndex < values.size && random.nextInt(3) != 0)
          sourceHolding = true

        dut.io.in.valid.poke(sourceHolding.B)
        if (inputIndex < values.size) {
          dut.io.in.bits.samples(0).poke(values(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex == values.size - 1).B)
        }

        val sinkReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(sinkReady.B)
        val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outputValid = dut.io.out.valid.peek().litToBoolean

        stalledOutput.foreach { held =>
          assert(outputValid, "serializer withdrew valid while stalled")
          val current = (
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
          assert(current == held, "serializer changed a reserved byte while stalled")
        }

        if (outputValid) {
          dut.io.out.bits.nBytes.expect(1.U)
          val current = (
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
          if (sinkReady) {
            observed += current
            stalledOutput = None
          } else stalledOutput = Some(current)
        }

        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inputFire) {
          inputIndex += 1
          sourceHolding = false
        }
        cycles += 1
      }

      assert(cycles < 4000, "serializer transport test timed out")
      assert(inputIndex == values.size)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == observed.size - 1)
      })
    }
  }

  private def checkRoundTrip(
      format: ScalarFormat,
      values: Seq[BigInt],
      seed: Long
  ): Unit = {
    test(new ScalarFormatLittleEndianRoundTripHarness(format)) { dut =>
      val random = new Random(seed)
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var inputIndex = 0
      var sourceHolding = false
      var stalledOutput: Option[(BigInt, Boolean, Boolean)] = None
      var cycles = 0

      while (observed.size < values.size && cycles < 4000) {
        if (!sourceHolding && inputIndex < values.size && random.nextBoolean())
          sourceHolding = true

        dut.io.in.valid.poke(sourceHolding.B)
        if (inputIndex < values.size) {
          dut.io.in.bits.samples(0).poke(values(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex == values.size - 1).B)
        }

        val sinkReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(sinkReady.B)
        val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outputValid = dut.io.out.valid.peek().litToBoolean

        stalledOutput.foreach { held =>
          assert(outputValid, "round-trip transport withdrew valid while stalled")
          val current = (
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )
          assert(current == held, "round-trip transport changed a sample while stalled")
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
            stalledOutput = None
          } else stalledOutput = Some(current)
        }

        dut.io.error.expect(false.B)
        dut.clock.step()
        if (inputFire) {
          inputIndex += 1
          sourceHolding = false
        }
        cycles += 1
      }

      assert(cycles < 4000, "round-trip transport test timed out")
      assert(inputIndex == values.size)
      assert(observed.map(_._1).toSeq == values)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == observed.size - 1)
      })
    }
  }

  it should "retain exact binary16 and binary32 bytes under randomized backpressure" in {
    checkSerializedBytes(ScalarFormat.binary16, binary16Patterns, seed = 0x16L)
    checkSerializedBytes(ScalarFormat.binary32, binary32Patterns, seed = 0x32L)
  }

  it should "round-trip every IEEE special pattern without numeric interpretation" in {
    checkRoundTrip(ScalarFormat.binary16, binary16Patterns, seed = 0x1600L)
    checkRoundTrip(ScalarFormat.binary32, binary32Patterns, seed = 0x3200L)
  }
}
