/*
 * ReMoZ | streamvbyte | StreamVByteControlRoundTripSpec
 *
 * - Preserve classifications across partial and repeated frames under stalls.
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Observable result of the test-only forward/control-inverse composition. */
class StreamVByteControlRoundTripResult extends Bundle {
  val key        = UInt(8.W)
  val codes      = Vec(StreamVByteConstants.ValuesPerGroup, UInt(2.W))
  val nValues    = UInt(3.W)
  val dataBytes  = UInt(5.W)
  val frameStart = Bool()
  val frameEnd   = Bool()
}

/** Test-only graph that removes no stalls between the three production modules. */
class StreamVByteControlRoundTripHarness(valueBits: Int = 32) extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new SampleBeat(4, valueBits)))
    val out   = Decoupled(new StreamVByteControlRoundTripResult)
    val error = Valid(StreamStatus())
  })

  val classifier = Module(new StreamVByteWidthClassifier(valueBits))
  val packer = Module(new StreamVByteControlKeyPacker(valueBits))
  val parser = Module(new StreamVByteControlKeyParser(valueBits))

  classifier.io.in <> io.in
  packer.io.in <> classifier.io.out

  parser.io.in.valid           := packer.io.out.valid
  parser.io.in.bits.key        := packer.io.out.bits.key
  parser.io.in.bits.nValues    := packer.io.out.bits.nValues
  parser.io.in.bits.frameStart := packer.io.out.bits.frameStart
  parser.io.in.bits.frameEnd   := packer.io.out.bits.frameEnd
  packer.io.out.ready          := parser.io.in.ready

  io.out.valid           := parser.io.out.valid
  io.out.bits.key        := packer.io.out.bits.key
  io.out.bits.codes      := parser.io.out.bits.codes
  io.out.bits.nValues    := parser.io.out.bits.nValues
  io.out.bits.dataBytes  := parser.io.out.bits.dataBytes
  io.out.bits.frameStart := parser.io.out.bits.frameStart
  io.out.bits.frameEnd   := parser.io.out.bits.frameEnd
  parser.io.out.ready    := io.out.ready
  io.error               := parser.io.error
}

/** Stresses canonical keys, exact reservations, framing, and end-to-end stalls. */
class StreamVByteControlRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByte control-path composition"

  it should "preserve classifications across partial and repeated frames under stalls" in {
    test(new StreamVByteControlRoundTripHarness(valueBits = 32)) { dut =>
      case class Group(values: Seq[BigInt], key: Int, codes: Seq[Int],
          dataBytes: Int, start: Boolean, end: Boolean)

      val groups = Seq(
        Group(Seq[BigInt](0, 255, 256, 65535), 0x50, Seq(0, 0, 1, 1),
          6, start = true, end = false),
        Group(Seq[BigInt](65536), 0x02, Seq(2), 3,
          start = false, end = true),
        Group(Seq[BigInt](BigInt("ffffffff", 16), 16777216, 65536, 256),
          0x6f, Seq(3, 3, 2, 1), 13, start = true, end = true),
        Group(Seq.fill(4)(BigInt("ffffffff", 16)), 0xff, Seq(3, 3, 3, 3),
          16, start = true, end = false),
        Group(Seq[BigInt](1, 16777215, 16777216), 0x38, Seq(0, 2, 3),
          8, start = false, end = true)
      )
      val observed = ArrayBuffer.empty[(Int, Seq[Int], Int, Boolean, Boolean)]
      val random = new Random(0x57b17e)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var sendIndex = 0
      var holding = false
      var cycles = 0

      while (observed.size < groups.size && cycles < 2000) {
        if (!holding && sendIndex < groups.size && random.nextBoolean()) holding = true
        if (holding) {
          val group = groups(sendIndex)
          dut.io.in.bits.nSamples.poke(group.values.size.U)
          dut.io.in.bits.frameStart.poke(group.start.B)
          dut.io.in.bits.frameEnd.poke(group.end.B)
          for (index <- 0 until 4) {
            dut.io.in.bits.samples(index).poke(
              if (index < group.values.size) group.values(index).U
              else BigInt("deadbeef", 16).U
            )
          }
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val count = dut.io.out.bits.nValues.peek().litValue.toInt
          observed += ((
            dut.io.out.bits.key.peek().litValue.toInt,
            (0 until count).map(index => dut.io.out.bits.codes(index).peek().litValue.toInt),
            dut.io.out.bits.dataBytes.peek().litValue.toInt,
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

      assert(cycles < 2000)
      assert(sendIndex == groups.size)
      assert(observed.size == groups.size)
      groups.zip(observed).foreach { case (expected, actual) =>
        assert(actual._1 == expected.key)
        assert(actual._2 == expected.codes)
        assert(actual._3 == expected.dataBytes)
        assert(actual._4 == expected.start)
        assert(actual._5 == expected.end)
      }
    }
  }
}
