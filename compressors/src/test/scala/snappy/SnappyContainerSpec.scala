/*
 * ReMoZ | snappy | SnappyContainerSpec
 *
 * - Emit the exact shared 24-byte layout with SNI1 magic.
 * - Validate SNI1 before releasing its unchanged raw payload.
 */

package modularhwcomp.formats.snappy

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact `SNI1` specialization and shared-container validation. */
class SnappyContainerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyContainerWriter and SnappyContainerReader"

  private def u64le(value: Long): Vector[Int] =
    Vector.tabulate(8)(index => ((value >>> (8 * index)) & 0xff).toInt)

  private def wrap(
      elementBits: Int,
      sourceBytes: Int,
      payload: Seq[Int]
  ): Vector[Int] =
    Vector('S', 'N', 'I', '1').map(_.toInt) ++
      Vector(elementBits, 0, 0, 0) ++
      u64le(sourceBytes) ++ u64le(payload.size) ++ payload

  it should "emit the exact shared 24-byte layout with SNI1 magic" in {
    test(new SnappyContainerWriter(107)) { dut =>
      val payload = Vector(4, 12, 1, 2, 3, 4)
      val expected = wrap(32, 4, payload)
      ProtocolTestUtils.pokeCommand(
        dut.io.cfg.bits, 51, inputItems = 4, sourceItems = 4,
        elementBits = 32)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x534e0601L)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var sent = 0
      var cycles = 0
      while (!observed.lastOption.exists(_._3) && cycles < 1000) {
        dut.io.in.valid.poke((sent < payload.size).B)
        if (sent < payload.size) {
          ProtocolTestUtils.pokeByteBeat(
            dut.io.in.bits, payload(sent), 1,
            start = sent == 0, end = sent == payload.size - 1)
        }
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
      assert(sent == payload.size && cycles < 1000)
      assert(observed.map(_._1).toVector == expected)
      assert(observed.head._2 && observed.last._3)
    }
  }

  private def read(
      dut: SnappyContainerReader,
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
    while (!ended && status < 0 && cycles < 1000) {
      dut.io.in.valid.poke((sent < file.size).B)
      if (sent < file.size) {
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, file(sent), 1,
          start = sent == 0, end = sent == file.size - 1)
      }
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
      if (dut.io.error.valid.peek().litToBoolean)
        status = dut.io.error.bits.peek().litValue
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == file.size && cycles < 1000)
    (header, body.toVector, status)
  }

  it should "validate SNI1 before releasing its unchanged raw payload" in {
    test(new SnappyContainerReader(107, 64)) { dut =>
      val payload = Vector(4, 12, 1, 2, 3, 4)
      val result = read(dut, wrap(32, 4, payload))
      assert(result._1.contains((32, BigInt(4), BigInt(payload.size))))
      assert(result._2 == payload)
      assert(result._3 < 0)
    }
  }

  it should "reject wrong magic and nonzero reserved bytes" in {
    test(new SnappyContainerReader(107, 64)) { dut =>
      val valid = wrap(8, 1, Vector(1, 0, 7))
      assert(read(dut, valid.updated(1, 'X'))._3 ==
        StreamStatus.MalformedStream.litValue)
      assert(read(dut, valid.updated(6, 1))._3 ==
        StreamStatus.MalformedStream.litValue)
    }
  }
  for (overlap <- Seq(false,true)) {
  it should s"replay and recover with block-RAM payload storage (overlap=$overlap)" in {
    test(new SnappyContainerReader(
      107, 64, useBlockRamPayloadStorage = true, overlap = overlap))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val valid = wrap(8, 4, Vector(4, 12, 1, 2, 3, 4))
        val malformed = valid.updated(6, 1)
        val rejected = read(dut, malformed)
        assert(rejected._3 == StreamStatus.MalformedStream.litValue)
        assert(rejected._1.isEmpty && rejected._2.isEmpty)

        val recovered = read(dut, valid)
        assert(recovered._1.contains((8, BigInt(4), BigInt(6))))
        assert(recovered._2 == Vector(4, 12, 1, 2, 3, 4))
        assert(recovered._3 < 0)
      }
  }
  }
}
