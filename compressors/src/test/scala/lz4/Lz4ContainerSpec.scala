/*
 * ReMoZ | lz4 | Lz4ContainerSpec
 *
 * - Emit the exact 24-byte local wrapper before an unchanged block.
 * - Validate a wrapper before releasing its retagged block.
 */

package modularhwcomp.formats.lz4

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.{Lz4Golden, ProtocolTestUtils}
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact `L4I1` framing and rejects malformed wrapper metadata. */
class Lz4ContainerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4ContainerWriter and Lz4ContainerReader"

  it should "emit the exact 24-byte local wrapper before an unchanged block" in {
    test(new Lz4ContainerWriter(96)) { dut =>
      val payload = Lz4Golden.encodeBlock(Seq(
        Sequence("abcd".map(_.toInt).toVector, 4, 8),
        Sequence("TAIL".map(_.toInt).toVector)
      ))
      val expected = Lz4Golden.wrap(16, 16, payload)
      ProtocolTestUtils.pokeCommand(
        dut.io.cfg.bits, 1, inputItems = 16, sourceItems = 16,
        elementBits = 16
      )
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x4c340301L)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (!observed.lastOption.exists(_._3) && cycles < 2000) {
        if (sent < payload.size) {
          dut.io.in.valid.poke(true.B)
          ProtocolTestUtils.pokeByteBeat(
            dut.io.in.bits, payload(sent), 1,
            start = sent == 0, end = sent == payload.size - 1)
        } else dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }
      assert(sent == payload.size && cycles < 2000)
      assert(observed.map(_._1).toVector == expected)
      assert(observed.head._2 && observed.count(_._2) == 1)
      assert(observed.last._3 && observed.count(_._3) == 1)
    }
  }

  private def read(
      dut: Lz4ContainerReader,
      file: Seq[Int]
  ): (Option[(Int, BigInt, BigInt)], Vector[Int], BigInt) = {
    val body = ArrayBuffer.empty[Int]
    var header: Option[(Int, BigInt, BigInt)] = None
    var status = BigInt(-1)
    var sent = 0
    var cycles = 0
    var ended = false
    dut.io.header.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    while (!ended && status < 0 && cycles < 2000) {
      if (sent < file.size) {
        dut.io.in.valid.poke(true.B)
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, file(sent), 1,
          start = sent == 0, end = sent == file.size - 1)
      } else dut.io.in.valid.poke(false.B)
      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.header.valid.peek().litToBoolean) {
        header = Some((
          dut.io.header.bits.elementBits.peek().litValue.toInt,
          dut.io.header.bits.sourceBytes.peek().litValue,
          dut.io.header.bits.payloadBytes.peek().litValue
        ))
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        body += dut.io.out.bits.data.peek().litValue.toInt
        ended = dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      if (dut.io.error.valid.peek().litToBoolean) {
        status = dut.io.error.bits.peek().litValue
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == file.size && cycles < 2000)
    (header, body.toVector, status)
  }

  it should "validate a wrapper before releasing its retagged block" in {
    test(new Lz4ContainerReader(96, 64)) { dut =>
      val payload = Lz4Golden.encodeBlock(Seq(
        Sequence(Vector(1, 2, 3, 4))
      ))
      val result = read(dut, Lz4Golden.wrap(32, 4, payload))
      assert(result._1.contains((32, BigInt(4), BigInt(payload.size))))
      assert(result._2 == payload)
      assert(result._3 < 0)
    }
  }

  it should "reject reserved bytes and inconsistent payload lengths" in {
    test(new Lz4ContainerReader(96, 64)) { dut =>
      val valid = Lz4Golden.wrap(8, 1,
        Lz4Golden.encodeBlock(Seq(Sequence(Vector(7)))))
      val reserved = valid.updated(6, 1)
      assert(read(dut, reserved)._3 == StreamStatus.MalformedStream.litValue)

      val badLength = valid.updated(16, valid(16) + 1)
      assert(read(dut, badLength)._3 == StreamStatus.MalformedStream.litValue)
    }
  }
  for (overlap <- Seq(false,true)) {
  it should s"replay and recover with block-RAM payload storage (overlap=$overlap)" in {
    test(new Lz4ContainerReader(
      96, 64, useBlockRamPayloadStorage = true, overlap = overlap))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val payload = Lz4Golden.encodeBlock(Seq(
          Sequence(Vector(1, 2, 3, 4))))
        val valid = Lz4Golden.wrap(32, 4, payload)
        val malformed = valid.updated(6, 1)
        val rejected = read(dut, malformed)
        assert(rejected._3 == StreamStatus.MalformedStream.litValue)
        assert(rejected._1.isEmpty && rejected._2.isEmpty)

        val recovered = read(dut, valid)
        assert(recovered._1.contains(
          (32, BigInt(4), BigInt(payload.size))))
        assert(recovered._2 == payload)
        assert(recovered._3 < 0)
      }
  }
  }
}
