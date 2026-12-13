/*
 * ReMoZ | sz3 | Sz3SavedConfigFormatSpec
 *
 * - Emit the exact local variable-length byte schema.
 * - Parse the golden record and preserve every supported field.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ByteBeat, Sz3SavedConfig1D}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Golden-reference, inverse, and recovery checks for the saved config tail. */
class Sz3SavedConfigFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SZ3 saved-config serializer and parser"

  private val errorBound = BigInt("3f50624dd2f1a9fc", 16)

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  // sampleCount=256 has minimal bit width 9 and a two-byte dimension vector.
  private val golden =
    Seq(34, 1, 9, 0, 1) ++ le(256, 8) ++
      Seq(2, 0) ++ le(errorBound, 8) ++
      Seq(0xa0, 0) ++ le(65536, 4) ++ le(128, 4) ++ Seq(1)

  private def pokeRecord(record: Sz3SavedConfig1D, frameId: Int): Unit = {
    record.frameId.poke(frameId.U)
    record.sampleCount.poke(256.U)
    record.compressionAlgorithm.poke(2.U)
    record.errorBoundMode.poke(0.U)
    record.absoluteErrorBoundBits.poke(errorBound.U)
    record.lorenzo.poke(true.B)
    record.lorenzo2.poke(false.B)
    record.regression.poke(true.B)
    record.regression2.poke(false.B)
    record.openmp.poke(false.B)
    record.dataType.poke(0.U)
    record.quantbinCount.poke(65536.U)
    record.blockSize.poke(128.U)
    record.predictionDimension.poke(1.U)
  }

  private def driveByte(bits: ByteBeat, data: Seq[Int], index: Int): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  it should "emit the exact local variable-length byte schema" in {
    test(new Sz3SavedConfigSerializer(1024)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeRecord(dut.io.in.bits, 11)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 200) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == golden.size - 1).B
          )
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      assert(observed.toSeq == golden)
    }
  }

  it should "parse the golden record and preserve every supported field" in {
    test(new Sz3SavedConfigParser(1024, 40)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.configByteCount.poke(golden.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      while (send < golden.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, golden, send)
        dut.io.error.valid.expect(false.B)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(12.U)
      dut.io.out.bits.sampleCount.expect(256.U)
      dut.io.out.bits.compressionAlgorithm.expect(2.U)
      dut.io.out.bits.errorBoundMode.expect(0.U)
      dut.io.out.bits.absoluteErrorBoundBits.expect(errorBound.U)
      dut.io.out.bits.lorenzo.expect(true.B)
      dut.io.out.bits.lorenzo2.expect(false.B)
      dut.io.out.bits.regression.expect(true.B)
      dut.io.out.bits.regression2.expect(false.B)
      dut.io.out.bits.openmp.expect(false.B)
      dut.io.out.bits.dataType.expect(0.U)
      dut.io.out.bits.quantbinCount.expect(65536.U)
      dut.io.out.bits.blockSize.expect(128.U)
      dut.io.out.bits.predictionDimension.expect(1.U)
    }
  }

  it should "reject unequal sample-count copies and recover on the next record" in {
    val malformed = golden.updated(5, 1)
    test(new Sz3SavedConfigParser(1024, 40)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def configure(frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.configByteCount.poke(golden.size.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(data: Seq[Int]): Unit = {
        var index = 0
        while (index < data.size) {
          dut.io.in.valid.poke(true.B)
          driveByte(dut.io.in.bits, data, index)
          val fire = dut.io.in.ready.peek().litToBoolean
          dut.clock.step()
          if (fire) index += 1
        }
        dut.io.in.valid.poke(false.B)
      }

      configure(1)
      send(malformed)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      configure(2)
      send(golden)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.frameId.expect(2.U)
      dut.io.out.bits.sampleCount.expect(256.U)
    }
  }
}
