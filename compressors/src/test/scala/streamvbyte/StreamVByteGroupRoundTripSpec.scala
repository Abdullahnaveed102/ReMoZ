/*
 * ReMoZ | streamvbyte | StreamVByteGroupRoundTripSpec
 *
 * - Round-trip every 32-bit width class across repeated frames.
 * - Round-trip full and partial 16-bit groups across frame boundaries.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only composition across the complete StreamVByte group arithmetic.
  *
  * The encoded group is split directly into control and data records here. A
  * production codec must replace this adapter with the format layout writer and
  * reader, since a real frame stores all keys before its data byte region.
  */
class StreamVByteGroupRoundTripHarness(valueBits: Int = 32) extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new SampleBeat(4, valueBits)))
    val out   = Decoupled(new SampleBeat(4, valueBits))
    val error = Valid(StreamStatus())
  })

  val classifier = Module(new StreamVByteWidthClassifier(valueBits))
  val packer = Module(new StreamVByteControlKeyPacker(valueBits))
  val emitter = Module(new StreamVByteDataGroupEmitter(valueBits))
  val parser = Module(new StreamVByteControlKeyParser(valueBits))
  val assembler = Module(new StreamVByteValueAssembler(valueBits))

  classifier.io.in <> io.in
  packer.io.in <> classifier.io.out
  emitter.io.in <> packer.io.out

  parser.io.in.valid           := emitter.io.out.valid
  parser.io.in.bits.key        := emitter.io.out.bits.key
  parser.io.in.bits.nValues    := emitter.io.out.bits.nValues
  parser.io.in.bits.frameStart := emitter.io.out.bits.frameStart
  parser.io.in.bits.frameEnd   := emitter.io.out.bits.frameEnd

  assembler.io.data.valid           := emitter.io.out.valid
  assembler.io.data.bits.payload    := emitter.io.out.bits.payload
  assembler.io.data.bits.nBytes     := emitter.io.out.bits.nBytes
  assembler.io.data.bits.nValues    := emitter.io.out.bits.nValues
  assembler.io.data.bits.frameStart := emitter.io.out.bits.frameStart
  assembler.io.data.bits.frameEnd   := emitter.io.out.bits.frameEnd
  assembler.io.control <> parser.io.out

  // Parser and data handoff retire the same encoded record atomically.
  emitter.io.out.ready := parser.io.in.ready && assembler.io.data.ready
  io.out <> assembler.io.out

  io.error.valid := parser.io.error.valid || assembler.io.error.valid
  io.error.bits := Mux(parser.io.error.valid,
    parser.io.error.bits, assembler.io.error.bits)
}

/** Stresses exact group recovery over repeated frames, gaps, and backpressure. */
class StreamVByteGroupRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByte complete group composition"

  private case class Group(
      values: Seq[BigInt],
      start: Boolean,
      end: Boolean
  )

  private def exercise(
      dut: StreamVByteGroupRoundTripHarness,
      groups: Seq[Group],
      seed: Long
  ): Unit = {
    val observed = ArrayBuffer.empty[Group]
    val random = new Random(seed)

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    var sendIndex = 0
    var holding = false
    var cycles = 0

    while (observed.size < groups.size && cycles < 3000) {
      if (!holding && sendIndex < groups.size && random.nextBoolean()) holding = true
      if (holding) {
        val group = groups(sendIndex)
        dut.io.in.bits.nSamples.poke(group.values.size.U)
        dut.io.in.bits.frameStart.poke(group.start.B)
        dut.io.in.bits.frameEnd.poke(group.end.B)
        for (index <- 0 until 4) {
          // Invalid input lanes are intentionally dirty; the classifier must
          // canonicalize them before they reach the encoded group.
          val value = if (index < group.values.size) group.values(index)
            else BigInt("a5a5", 16)
          dut.io.in.bits.samples(index).poke(value.U)
        }
        dut.io.in.valid.poke(true.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }

      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.error.valid.expect(false.B)
      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val outFire = dut.io.out.valid.peek().litToBoolean &&
        dut.io.out.ready.peek().litToBoolean
      if (outFire) {
        val count = dut.io.out.bits.nSamples.peek().litValue.toInt
        val values = (0 until count).map { index =>
          dut.io.out.bits.samples(index).peek().litValue
        }
        for (index <- count until 4) dut.io.out.bits.samples(index).expect(0.U)
        observed += Group(
          values,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }

      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 3000)
    assert(sendIndex == groups.size)
    assert(observed == groups)
  }

  it should "round-trip every 32-bit width class across repeated frames" in {
    test(new StreamVByteGroupRoundTripHarness(valueBits = 32)) { dut =>
      exercise(dut, Seq(
        Group(Seq[BigInt](0, 255, 256, 65535), start = true, end = false),
        Group(Seq[BigInt](65536), start = false, end = true),
        Group(Seq[BigInt](BigInt("ffffffff", 16), 16777216, 65536, 256),
          start = true, end = true),
        Group(Seq.fill(4)(BigInt("ffffffff", 16)), start = true, end = false),
        Group(Seq[BigInt](1, 16777215, 16777216), start = false, end = true)
      ), seed = 0x47524f55L)
    }
  }

  it should "round-trip full and partial 16-bit groups across frame boundaries" in {
    test(new StreamVByteGroupRoundTripHarness(valueBits = 16)) { dut =>
      exercise(dut, Seq(
        Group(Seq[BigInt](0, 255, 256, 65535), start = true, end = false),
        Group(Seq[BigInt](1, 0x1234), start = false, end = true),
        Group(Seq.fill(4)(BigInt("ffff", 16)), start = true, end = true)
      ), seed = 0x31364249L)
    }
  }
}
