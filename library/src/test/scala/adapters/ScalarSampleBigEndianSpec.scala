/*
 * ReMoZ | adapters | ScalarSampleBigEndianSpec
 *
 * - Round-trip all supported widths in exact big-endian order.
 * - Reject partial-pattern termination and recover cleanly.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Direct big-endian serializer/parser harness with an observable byte edge. */
class ScalarSampleBigEndianRoundTripHarness(val sampleBits: Int)
    extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val byteTransfer = Valid(new ByteBeat(1))
    val serializerError = Valid(StreamStatus())
    val parserError = Valid(StreamStatus())
  })

  private val serializer =
    Module(new ScalarSampleBigEndianSerializer(sampleBits))
  private val parser =
    Module(new ScalarSampleBigEndianParser(sampleBits))
  serializer.io.in <> io.in
  parser.io.in <> serializer.io.out
  io.out <> parser.io.out
  io.byteTransfer.valid := serializer.io.out.valid && serializer.io.out.ready
  io.byteTransfer.bits := serializer.io.out.bits
  io.serializerError := serializer.io.error
  io.parserError := parser.io.error
}

/** Exact byte order, reciprocity, stalls, errors, and constructor checks. */
class ScalarSampleBigEndianSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ScalarSampleBigEndianSerializer and parser"

  private def expectedBytes(
      values: Seq[BigInt],
      sampleBits: Int
  ): Vector[Int] = {
    val sampleBytes = sampleBits / 8
    values.flatMap { value =>
      (0 until sampleBytes).map { index =>
        val shift = 8 * (sampleBytes - index - 1)
        ((value >> shift) & 0xff).toInt
      }
    }.toVector
  }

  private def checkWidth(
      sampleBits: Int,
      values: Vector[BigInt],
      seed: Long
  ): Unit = {
    test(new ScalarSampleBigEndianRoundTripHarness(sampleBits)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val observedBytes = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val observedValues = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      val random = new Random(seed)
      var sent = 0
      var holding = false
      var heldOutput = Option.empty[(BigInt, Boolean, Boolean)]
      var cycles = 0

      while ((sent < values.size || observedValues.size < values.size) &&
          cycles < 5000) {
        if (!holding && sent < values.size && random.nextInt(4) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        if (holding) {
          dut.io.in.bits.samples(0).poke(values(sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        }
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.serializerError.valid.expect(false.B)
        dut.io.parserError.valid.expect(false.B)

        val inputFire = holding && dut.io.in.ready.peek().litToBoolean
        if (dut.io.byteTransfer.valid.peek().litToBoolean) {
          observedBytes += ((
            dut.io.byteTransfer.bits.data.peek().litValue.toInt,
            dut.io.byteTransfer.bits.frameStart.peek().litToBoolean,
            dut.io.byteTransfer.bits.frameEnd.peek().litToBoolean
          ))
          dut.io.byteTransfer.bits.nBytes.expect(1.U)
        }

        val outputValid = dut.io.out.valid.peek().litToBoolean
        val current = if (outputValid) Some((
          dut.io.out.bits.samples(0).peek().litValue,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )) else None
        heldOutput.foreach(expected => assert(current.contains(expected)))
        if (outputValid && ready) observedValues += current.get
        heldOutput = if (outputValid && !ready) current else None

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 5000)
      assert(observedBytes.map(_._1).toVector ==
        expectedBytes(values, sampleBits))
      assert(observedBytes.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == observedBytes.size - 1)
      })
      assert(observedValues.map(_._1).toVector == values)
      assert(observedValues.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == values.size - 1)
      })
    }
  }

  it should "round-trip all supported widths in exact big-endian order" in {
    checkWidth(8, Vector(BigInt(0x12), BigInt(0xff)), 8L)
    checkWidth(16, Vector(BigInt(0x1234), BigInt(0xabcd)), 16L)
    checkWidth(
      32,
      Vector(BigInt("3f800000", 16), BigInt("c0200000", 16)),
      32L
    )
    checkWidth(
      64,
      Vector(
        BigInt("0000000000000020", 16),
        BigInt("fedcba9876543210", 16)
      ),
      64L
    )
    assert(expectedBytes(Vector(BigInt("3f800000", 16)), 32) ==
      Vector(0x3f, 0x80, 0x00, 0x00))
    assert(expectedBytes(Vector(BigInt(32)), 64) ==
      Vector(0, 0, 0, 0, 0, 0, 0, 0x20))
  }

  it should "reject partial-pattern termination and recover cleanly" in {
    test(new ScalarSampleBigEndianParser(32)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.data.poke(0x3f.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)

      val bytes = Vector(0x3f, 0x80, 0x00, 0x00)
      bytes.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 3).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect("h3f800000".U)
      dut.io.out.bits.nSamples.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }

  it should "reject unsupported widths" in {
    assertThrows[IllegalArgumentException] {
      test(new ScalarSampleBigEndianSerializer(24)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new ScalarSampleBigEndianParser(24)) { _ => () }
    }
  }
}
