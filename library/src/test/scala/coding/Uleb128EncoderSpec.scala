/*
 * ReMoZ | coding | Uleb128EncoderSpec
 *
 * - Emit canonical ULEB128 bytes with randomized backpressure.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCodeBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Compares canonical variable-length bytes at every important width boundary. */
class Uleb128EncoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Uleb128Encoder"

  private def encode(value: BigInt): Seq[Int] = {
    val bytes = ArrayBuffer.empty[Int]
    var remaining = value
    do {
      var byte = (remaining & 0x7f).toInt
      remaining = remaining >> 7
      if (remaining != 0) byte |= 0x80
      bytes += byte
    } while (remaining != 0)
    bytes.toSeq
  }

  it should "emit canonical ULEB128 bytes with randomized backpressure" in {
    test(new Uleb128Encoder(codeBits = 33)) { dut =>
      val values = Seq[BigInt](0, 1, 127, 128, 16383, 16384, (BigInt(1) << 33) - 1)
      val expected = values.indices.flatMap { valueIndex =>
        val bytes = encode(values(valueIndex))
        bytes.indices.map { byteIndex =>
          (
            bytes(byteIndex),
            valueIndex == 0 && byteIndex == 0,
            valueIndex == values.size - 1 && byteIndex == bytes.size - 1
          )
        }
      }
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0x1eb128)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 1000) {
        if (sendIndex < values.size) {
          pokeCodeBeat(
            dut.io.in.bits,
            values(sendIndex),
            start = sendIndex == 0,
            end = sendIndex == values.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(sendIndex == values.size)
      assert(observed.toSeq == expected)
    }
  }
}
