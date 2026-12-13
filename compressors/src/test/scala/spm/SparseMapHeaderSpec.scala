/*
 * ReMoZ | spm | SparseMapHeaderSpec
 *
 * - Emit exact signed metadata and empty-frame termination.
 * - Recover the header and reject nonzero reserved bits.
 */

package modularhwcomp.formats.sparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, SparseMapCodecConfig}
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Checks the exact 16-byte header and its strict inverse validation. */
class SparseMapHeaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseMap header"

  private def pokeConfig(
      cfg: SparseMapCodecConfig,
      count: Int,
      blockSize: Int,
      signed: Boolean
  ): Unit = {
    cfg.frame.contractVersion.poke(ProtocolVersion.current.U)
    cfg.frame.frameId.poke(21.U)
    cfg.frame.inputCountKnown.poke(true.B)
    cfg.frame.inputItemCount.poke(count.U)
    cfg.frame.sourceCountKnown.poke(true.B)
    cfg.frame.sourceItemCount.poke(count.U)
    cfg.frame.elementBits.poke(16.U)
    cfg.frame.signedData.poke(signed.B)
    cfg.frame.flags.poke(0.U)
    cfg.blockSize.poke(blockSize.U)
  }

  it should "emit exact signed metadata and empty-frame termination" in {
    test(new SparseMapHeaderSerializer(maxBlockSize = 64)) { dut =>
      val expected = SparseMapGolden.header(16, 64, 0, signed = true)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeConfig(dut.io.cfg.bits, count = 0, blockSize = 64, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      while (observed.size < expected.size) {
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
      }
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2 && observed.tail.forall(!_._2))
      assert(observed.last._3 && observed.dropRight(1).forall(!_._3))
    }
  }

  it should "recover the header and reject nonzero reserved bits" in {
    test(new SparseMapHeaderParser(sampleBits = 16, maxBlockSize = 64)) { dut =>
      def send(bytes: Seq[Int], finalOnHeader: Boolean): Unit = {
        bytes.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.data.poke(value.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((finalOnHeader && index == bytes.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      send(SparseMapGolden.header(16, 8, 17, signed = true), finalOnHeader = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(16.U)
      dut.io.out.bits.blockSize.expect(8.U)
      dut.io.out.bits.sourceItemCount.expect(17.U)
      dut.io.out.bits.signedData.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      val malformed = SparseMapGolden.header(16, 8, 0).updated(7, 1)
      send(malformed, finalOnHeader = true)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
