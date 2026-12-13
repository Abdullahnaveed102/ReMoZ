/*
 * ReMoZ | qsm | QuantizedSparseMapHeaderSpec
 *
 * - Emit exact little-endian bytes and terminate an empty frame.
 * - Recover valid metadata and reject zero error or signed flags.
 */

package modularhwcomp.formats.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, QuantizedSparseMapCodecConfig}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Locks the independent oracle's exact 20-byte QSM1 header contract. */
class QuantizedSparseMapHeaderSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMap header"

  private def pokeConfig(
      cfg: QuantizedSparseMapCodecConfig,
      count: Int,
      blockSize: Int,
      errorBound: Int
  ): Unit = {
    cfg.frame.contractVersion.poke(ProtocolVersion.current.U)
    cfg.frame.frameId.poke(71.U)
    cfg.frame.inputCountKnown.poke(true.B)
    cfg.frame.inputItemCount.poke(count.U)
    cfg.frame.sourceCountKnown.poke(true.B)
    cfg.frame.sourceItemCount.poke(count.U)
    cfg.frame.elementBits.poke(16.U)
    cfg.frame.signedData.poke(false.B)
    cfg.frame.flags.poke(0.U)
    cfg.blockSize.poke(blockSize.U)
    cfg.errorBound.poke(errorBound.U)
  }

  private def header(
      blockSize: Int,
      errorBound: Int,
      sourceCount: BigInt
  ): Seq[Int] = Seq('Q', 'S', 'M', '1', 16, blockSize, 0, 0) ++
    (0 until 4).map(index => (errorBound >> (8 * index)) & 0xff) ++
    (0 until 8).map(index => ((sourceCount >> (8 * index)) & 0xff).toInt)

  it should "emit exact little-endian bytes and terminate an empty frame" in {
    test(new QuantizedSparseMapHeaderSerializer(
      sampleBits = 16, maxBlockSize = 64
    )) { dut =>
      val expected = header(64, 0x1234, 0)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeConfig(dut.io.cfg.bits, 0, 64, 0x1234)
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

  it should "recover valid metadata and reject zero error or signed flags" in {
    test(new QuantizedSparseMapHeaderParser(
      sampleBits = 16, maxBlockSize = 64
    )) { dut =>
      def send(bytes: Seq[Int], finalOnHeader: Boolean): Unit = {
        bytes.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.data.poke(value.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (finalOnHeader && index == bytes.size - 1).B
          )
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      send(header(8, 3, 17), finalOnHeader = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.elementBits.expect(16.U)
      dut.io.out.bits.blockSize.expect(8.U)
      dut.io.out.bits.errorBound.expect(3.U)
      dut.io.out.bits.sourceItemCount.expect(17.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(header(8, 0, 0), finalOnHeader = true)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)

      val signedFlag = header(8, 1, 0).updated(6, 1)
      send(signedFlag, finalOnHeader = true)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
