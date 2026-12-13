/*
 * ReMoZ | qsm | QuantizedSparseMapBlockFormatSpec
 *
 * - Serialize dense, sparse, and raw records to exact oracle bytes.
 * - Parse all oracle modes and preserve their bounded records.
 */

package modularhwcomp.formats.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{QuantizedSparseMapBlock, QuantizedSparseMapMode}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Cross-checks QSM1 block bytes and strict parsing against the Python oracle. */
class QuantizedSparseMapBlockFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMap block format"

  private val oracleBytes = Seq(
    1, 16, 2, 0x50, 0xa9, 0x0f, 0x95,
    2, 16, 7, 0x00, 0x08, 0x55,
    0, 1, 0xfe
  )

  private def clearRecord(block: QuantizedSparseMapBlock): Unit = {
    block.tag.frameId.poke(0.U)
    block.tag.blockIndex.poke(0.U)
    block.tag.itemCount.poke(1.U)
    block.tag.lastBlock.poke(false.B)
    block.mode.poke(0.U)
    block.bitWidth.poke(0.U)
    block.bitmap.poke(0.U)
    block.valueCount.poke(1.U)
    block.rawValues.foreach(_.poke(0.U))
    block.payload.poke(0.U)
  }

  private def pokeRecord(block: QuantizedSparseMapBlock, index: Int): Unit = {
    clearRecord(block)
    block.tag.frameId.poke(73.U)
    block.tag.blockIndex.poke(index.U)
    index match {
      case 0 =>
        block.tag.itemCount.poke(16.U)
        block.mode.poke(QuantizedSparseMapMode.DenseQuantized.U)
        block.bitWidth.poke(2.U)
        block.valueCount.poke(16.U)
        block.payload.poke(BigInt("950fa950", 16).U)
      case 1 =>
        block.tag.itemCount.poke(16.U)
        block.mode.poke(QuantizedSparseMapMode.SparseQuantized.U)
        block.bitWidth.poke(7.U)
        block.bitmap.poke(0x0800.U)
        block.valueCount.poke(1.U)
        block.payload.poke(0x55.U)
      case 2 =>
        block.tag.itemCount.poke(1.U)
        block.tag.lastBlock.poke(true.B)
        block.mode.poke(QuantizedSparseMapMode.Raw.U)
        block.valueCount.poke(1.U)
        block.rawValues(0).poke(0xfe.U)
    }
  }

  it should "serialize dense, sparse, and raw records to exact oracle bytes" in {
    test(new QuantizedSparseMapBlockSerializer(
      sampleBits = 8, maxBlockSize = 16
    )) { dut =>
      val observed = ArrayBuffer.empty[(Int, Boolean)]
      var nextRecord = 0
      var cycles = 0
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < oracleBytes.size && cycles < 1000) {
        if (nextRecord < 3) {
          pokeRecord(dut.io.in.bits, nextRecord)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke((cycles % 4 != 1).B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.clock.step()
        if (inFire) nextRecord += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.map(_._1).toSeq == oracleBytes)
      assert(observed.last._2 && observed.dropRight(1).forall(!_._2))
    }
  }

  it should "parse all oracle modes and preserve their bounded records" in {
    test(new QuantizedSparseMapBlockParser(
      sampleBits = 8, maxBlockSize = 16
    )) { dut =>
      dut.io.cfg.bits.frameId.poke(73.U)
      dut.io.cfg.bits.blockSize.poke(16.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.bits.sourceItemCount.poke(33.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      def send(record: Seq[Int], last: Boolean): Unit = {
        record.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.data.poke(value.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke(false.B)
          dut.io.in.bits.frameEnd.poke((last && index == record.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      }

      send(oracleBytes.slice(0, 7), last = false)
      dut.io.out.bits.tag.blockIndex.expect(0.U)
      dut.io.out.bits.tag.itemCount.expect(16.U)
      dut.io.out.bits.tag.lastBlock.expect(false.B)
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.DenseQuantized.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      dut.io.out.bits.valueCount.expect(16.U)
      dut.io.out.bits.payload.expect(BigInt("950fa950", 16).U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(oracleBytes.slice(7, 13), last = false)
      dut.io.out.bits.tag.blockIndex.expect(1.U)
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.SparseQuantized.U)
      dut.io.out.bits.bitmap.expect(0x0800.U)
      dut.io.out.bits.valueCount.expect(1.U)
      dut.io.out.bits.payload.expect(0x55.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(oracleBytes.drop(13), last = true)
      dut.io.out.bits.tag.blockIndex.expect(2.U)
      dut.io.out.bits.tag.lastBlock.expect(true.B)
      dut.io.out.bits.mode.expect(QuantizedSparseMapMode.Raw.U)
      dut.io.out.bits.rawValues(0).expect(0xfe.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject payload padding, illegal range, and explicit sparse zero" in {
    test(new QuantizedSparseMapBlockParser(
      sampleBits = 8, maxBlockSize = 8
    )) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.valid.poke(false.B)

      def configure(errorBound: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(74.U)
        dut.io.cfg.bits.blockSize.poke(1.U)
        dut.io.cfg.bits.errorBound.poke(errorBound.U)
        dut.io.cfg.bits.sourceItemCount.poke(1.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def sendMalformed(bytes: Seq[Int]): Unit = {
        bytes.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.data.poke(value.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke(false.B)
          dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
      }

      configure(errorBound = 1)
      sendMalformed(Seq(1, 1, 1, 0x81))
      dut.io.error.valid.expect(true.B)

      configure(errorBound = 127)
      sendMalformed(Seq(1, 1, 2, 2))
      // The timing-closed parser validates one code bit per cycle, then checks
      // the registered range numerator in a separate cycle.
      dut.clock.step(3)
      dut.io.error.valid.expect(true.B)

      configure(errorBound = 1)
      sendMalformed(Seq(2, 1, 1, 1, 0))
      dut.clock.step(2)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
