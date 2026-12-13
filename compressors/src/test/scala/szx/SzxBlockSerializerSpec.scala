/*
 * ReMoZ | szx | SzxBlockSerializerSpec
 *
 * - Emit exact constant and variable block records under stalls.
 * - Encode a multi-byte ULEB128 block length.
 */

package modularhwcomp.formats.szx

import chisel3._
import chiseltest._
import modularhwcomp.testutil.SzxSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Checks exact constant/variable records, ULEB lengths, and terminal framing. */
class SzxBlockSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxBlockSerializer"

  private def pokeBlock(
      dut: SzxBlockSerializer,
      blockIndex: Int,
      count: Int,
      last: Boolean,
      base: BigInt,
      width: Int,
      payload: BigInt,
      nBytes: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(12.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    dut.io.in.bits.base.poke(base.U)
    dut.io.in.bits.bitWidth.poke(width.U)
    dut.io.in.bits.nBits.poke((count * width).U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.payload.poke(payload.U)
  }

  it should "emit exact constant and variable block records under stalls" in {
    test(new SzxBlockSerializer(sampleBits = 8, maxBlockSize = 4)) { dut =>
      val expected = SzxSimpleIntGolden.block(Seq.fill(4)(BigInt(7))) ++
        SzxSimpleIntGolden.block(Seq[BigInt](11, 12, 25))
      val observed = ArrayBuffer.empty[(Int, Boolean)]
      val random = new Random(0xb10c)
      var nextBlock = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 2000) {
        if (!holding && nextBlock < 2 && random.nextBoolean()) holding = true
        if (holding) {
          if (nextBlock == 0) {
            pokeBlock(dut, 0, 4, last = false, base = 7, width = 0, payload = 0, nBytes = 0)
          } else {
            // Offsets [0, 1, 14] at width four form the payload 0x0e10.
            pokeBlock(dut, 1, 3, last = true, base = 11, width = 4,
              payload = BigInt("e10", 16), nBytes = 2)
          }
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
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) {
          nextBlock += 1
          holding = false
        }
        cycles += 1
      }

      assert(observed.map(_._1).toSeq == expected)
      assert(observed.dropRight(1).forall(!_._2))
      assert(observed.last._2)
    }
  }

  it should "encode a multi-byte ULEB128 block length" in {
    test(new SzxBlockSerializer(sampleBits = 8, maxBlockSize = 256)) { dut =>
      dut.io.out.ready.poke(true.B)
      pokeBlock(dut, 0, 130, last = true, base = 0, width = 1,
        payload = 0, nBytes = 17)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val firstBytes = ArrayBuffer.empty[Int]
      while (firstBytes.size < 3) {
        if (dut.io.out.valid.peek().litToBoolean) {
          firstBytes += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
      }
      assert(firstBytes.toSeq == Seq(1, 0x82, 0x01))
    }
  }
}
