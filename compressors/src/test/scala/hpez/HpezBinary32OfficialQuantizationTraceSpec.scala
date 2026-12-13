/*
 * ReMoZ | hpez | HpezBinary32OfficialQuantizationTraceSpec
 *
 * - Match all upstream indices and reconstructed values.
 * - Recover every trace value from index or raw side data.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.io.Source

/** Bit-exact quantizer and inverse checks against the pinned QoZ/HPEZ trace. */
class HpezBinary32OfficialQuantizationTraceSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private sealed trait Record
  private final case class Level(level: Int, errorBoundBits: BigInt)
      extends Record
  private final case class Sample(
      level: Int,
      address: Int,
      originalBits: BigInt,
      predictedBits: BigInt,
      quantIndex: Int,
      reconstructedBits: BigInt) extends Record

  private def binary32Bits(value: String): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toDouble.toFloat) &
      0xffffffffL)

  private def binary64Bits(value: String): BigInt =
    BigInt(java.lang.Double.doubleToRawLongBits(value.toDouble))

  private def records: Vector[Record] = {
    val source = Source.fromFile(tracePath)
    try source.getLines().map { line =>
      val fields = line.split(',')
      fields(0) match {
        case "QLEVEL" => Level(
          level = fields(1).toInt,
          errorBoundBits = binary64Bits(fields(3)))
        case "QTRACE" => Sample(
          level = fields(1).toInt,
          address = fields(2).toInt,
          originalBits = binary32Bits(fields(3)),
          predictedBits = binary32Bits(fields(4)),
          quantIndex = fields(5).toInt,
          reconstructedBits = binary32Bits(fields(6)))
        case other => fail(s"unexpected HPEZ trace record $other")
      }
    }.toVector
    finally source.close()
  }

  private val sampleCount = records.count(_.isInstanceOf[Sample])

  behavior of "HpezBinary32LinearQuantizer official Q2 profile"

  it should "match all upstream indices and reconstructed values" in {
    assert(sampleCount == 255)
    test(new HpezBinary32LinearQuantizer) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var samplePosition = 0

      records.foreach {
        case Level(level, boundBits) =>
          while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
          dut.io.cfg.bits.frameId.poke(7.U)
          dut.io.cfg.bits.level.poke(level.U)
          dut.io.cfg.bits.errorBoundBits.poke(boundBits.U)
          dut.io.cfg.valid.poke(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)

        case sample: Sample =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.originalBits.poke(sample.originalBits.U)
          dut.io.in.bits.predictedBits.poke(sample.predictedBits.U)
          dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
          dut.io.in.bits.isValid.poke(true.B)
          dut.io.in.bits.status.poke(StreamStatus.Success)
          dut.io.in.bits.frameStart.poke((samplePosition == 0).B)
          dut.io.in.bits.frameEnd.poke((samplePosition == 254).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 4096,
            s"quantization timed out at trace position $samplePosition")
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.status.expect(StreamStatus.Success)
          dut.io.out.bits.quantIndex.expect(sample.quantIndex.U)
          dut.io.out.bits.reconstructedBits.expect(sample.reconstructedBits.U)
          dut.io.out.bits.unpredictable.expect((sample.quantIndex == 0).B)
          dut.io.out.bits.unpredictableBits.expect(
            (if (sample.quantIndex == 0) sample.originalBits else BigInt(0)).U)
          dut.io.out.bits.frameStart.expect((samplePosition == 0).B)
          dut.io.out.bits.frameEnd.expect((samplePosition == 254).B)
          dut.clock.step()
          samplePosition += 1
      }
      assert(samplePosition == 255)
    }
  }

  behavior of "HpezBinary32LinearReconstructor official Q2 profile"

  it should "recover every trace value from index or raw side data" in {
    test(new HpezBinary32LinearReconstructor) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var samplePosition = 0

      records.foreach {
        case Level(level, boundBits) =>
          while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
          dut.io.cfg.bits.frameId.poke(7.U)
          dut.io.cfg.bits.level.poke(level.U)
          dut.io.cfg.bits.errorBoundBits.poke(boundBits.U)
          dut.io.cfg.valid.poke(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)

        case sample: Sample =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.quantIndex.poke(sample.quantIndex.U)
          dut.io.in.bits.predictedBits.poke(sample.predictedBits.U)
          dut.io.in.bits.unpredictableBits.poke(
            (if (sample.quantIndex == 0) sample.originalBits else BigInt(0)).U)
          dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
          dut.io.in.bits.isValid.poke(true.B)
          dut.io.in.bits.status.poke(StreamStatus.Success)
          dut.io.in.bits.frameStart.poke((samplePosition == 0).B)
          dut.io.in.bits.frameEnd.poke((samplePosition == 254).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 4096,
            s"reconstruction timed out at trace position $samplePosition")
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.status.expect(StreamStatus.Success)
          dut.io.out.bits.reconstructedBits.expect(sample.reconstructedBits.U)
          dut.io.out.bits.frameStart.expect((samplePosition == 0).B)
          dut.io.out.bits.frameEnd.expect((samplePosition == 254).B)
          dut.clock.step()
          samplePosition += 1
      }
      assert(samplePosition == 255)
    }
  }
}
