/*
 * ReMoZ | streamvbyte | StreamVByteLayoutWriterSpec
 *
 * - Emit exact 32-bit key and data regions through independent stalls.
 * - Emit an exact partial 16-bit final group.
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.StreamVByteGolden
import modularhwcomp.testutil.StreamVByteGolden.Group
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies canonical key-before-data ordering, bounds, and group consistency. */
class StreamVByteLayoutWriterSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByteLayoutWriter"

  private def configure(dut: StreamVByteLayoutWriter, count: Int): Unit = {
    dut.io.cfg.bits.sourceItemCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pokeGroup(dut: StreamVByteLayoutWriter, group: Group): Unit = {
    dut.io.in.bits.key.poke(group.key.U)
    dut.io.in.bits.payload.poke(group.payload.U)
    dut.io.in.bits.nBytes.poke(group.nBytes.U)
    dut.io.in.bits.nValues.poke(group.nValues.U)
    dut.io.in.bits.frameStart.poke(group.frameStart.B)
    dut.io.in.bits.frameEnd.poke(group.frameEnd.B)
  }

  private def exercise(
      dut: StreamVByteLayoutWriter,
      values: Seq[BigInt],
      valueBits: Int,
      seed: Long
  ): Unit = {
    val groups = StreamVByteGolden.groups(values, valueBits)
    val expected = StreamVByteGolden.body(values, valueBits)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    val random = new Random(seed)

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    configure(dut, values.size)

    var sendIndex = 0
    var holding = false
    var cycles = 0
    while (observed.size < expected.size && cycles < 4000) {
      if (!holding && sendIndex < groups.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeGroup(dut, groups(sendIndex))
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
        observed += ((dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 4000)
    assert(sendIndex == groups.size)
    assert(observed.map(_._1) == expected)
    assert(observed.forall(!_._2))
    assert(observed.dropRight(1).forall(!_._3) && observed.last._3)
  }

  it should "emit exact 32-bit key and data regions through independent stalls" in {
    test(new StreamVByteLayoutWriter(maxValuesPerFrame = 16)) { dut =>
      exercise(dut, Seq[BigInt](
        0, 255, 256, 65535, 65536, 16777215, 16777216,
        BigInt("ffffffff", 16), 7
      ), valueBits = 32, seed = 0x4c41594fL)
    }
  }

  it should "emit an exact partial 16-bit final group" in {
    test(new StreamVByteLayoutWriter(maxValuesPerFrame = 8)) { dut =>
      exercise(dut, Seq[BigInt](1, 255, 256, 65535, 0x1234),
        valueBits = 16, seed = 0x57524954L)
    }
  }

  it should "report capacity and inconsistent group metadata" in {
    test(new StreamVByteLayoutWriter(maxValuesPerFrame = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      configure(dut, count = 9)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()

      configure(dut, count = 3)
      val valid = StreamVByteGolden.groups(Seq[BigInt](1, 2, 3), 32).head
      pokeGroup(dut, valid.copy(nValues = 2))
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
    }
  }
  it should "preserve exact output through synchronous explicit group storage" in {
    test(new StreamVByteLayoutWriter(
        maxValuesPerFrame = 16,
        useSynchronousGroupStorage = true,
        useExplicitBlockRamGroupStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      exercise(dut, Seq[BigInt](
        0, 255, 256, 65535, 65536, 16777215, 16777216,
        BigInt("ffffffff", 16), 7, 0x1234, 0x123456, 0x12345678
      ), valueBits = 32, seed = 0x4252414dL)
    }
  }
}
