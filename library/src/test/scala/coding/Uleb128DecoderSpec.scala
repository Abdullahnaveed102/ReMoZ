/*
 * ReMoZ | coding | Uleb128DecoderSpec
 *
 * - Reconstruct canonical ULEB128 values under independent stalls.
 * - Report a frame that ends on a continuation byte.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.pokeByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Tests canonical reconstruction, stalls, and unterminated-code rejection. */
class Uleb128DecoderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Uleb128Decoder"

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

  it should "reconstruct canonical ULEB128 values under independent stalls" in {
    test(new Uleb128Decoder(codeBits = 33)) { dut =>
      val values = Seq[BigInt](0, 1, 127, 128, 16383, 16384, (BigInt(1) << 33) - 1)
      val inputBytes = values.indices.flatMap { valueIndex =>
        val bytes = encode(values(valueIndex))
        bytes.indices.map { byteIndex =>
          (
            bytes(byteIndex),
            valueIndex == 0 && byteIndex == 0,
            valueIndex == values.size - 1 && byteIndex == bytes.size - 1
          )
        }
      }
      val observed = ArrayBuffer.empty[BigInt]
      val random = new Random(0xd128)
      var sendIndex = 0
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < values.size && cycles < 1000) {
        if (sendIndex < inputBytes.size) {
          val (byte, start, end) = inputBytes(sendIndex)
          pokeByteBeat(dut.io.in.bits, byte, 1, start, end)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) observed += dut.io.out.bits.codes(0).peek().litValue

        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(sendIndex == inputBytes.size)
      assert(observed.toSeq == values)
    }
  }

  it should "report a frame that ends on a continuation byte" in {
    test(new Uleb128Decoder(codeBits = 33)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeByteBeat(dut.io.in.bits, data = 0x80, nBytes = 1, start = true, end = true)
      dut.io.in.valid.poke(true.B)

      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)

      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
