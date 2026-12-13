/*
 * ReMoZ | hpez | HpezFp32OfficialPredictionTraceSpec
 *
 * - Match all predictions with reconstructed dependencies.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.io.Source

/** Bit-exact prediction check against the pinned QoZ/HPEZ Q2 trace. */
class HpezFp32OfficialPredictionTraceSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val inputPath =
    "../compressors/00_original/SPERR/test_data/16x16.float"
  private val tracePath =
    "src/test/resources/hpez/hpez_q2_reference_trace.csv"

  private final case class TraceRecord(
      level: Int,
      address: Int,
      originalBits: BigInt,
      predictedBits: BigInt,
      quantIndex: Int,
      reconstructedBits: BigInt)

  private def bits(value: String): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value.toDouble.toFloat) &
      0xffffffffL)

  private def inputWords: Array[BigInt] = {
    val bytes = Files.readAllBytes(Paths.get(inputPath))
    require(bytes.length == 256 * 4)
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Array.fill(256)(
      BigInt(java.lang.Float.floatToRawIntBits(buffer.getFloat()) &
        0xffffffffL))
  }

  private def traceRecords: Vector[TraceRecord] = {
    val source = Source.fromFile(tracePath)
    try source.getLines().collect {
      case line if line.startsWith("QTRACE,") =>
        val fields = line.split(',')
        TraceRecord(
          level = fields(1).toInt,
          address = fields(2).toInt,
          originalBits = bits(fields(3)),
          predictedBits = bits(fields(4)),
          quantIndex = fields(5).toInt,
          reconstructedBits = bits(fields(6)))
    }.toVector
    finally source.close()
  }

  behavior of "HpezBinary32InterpolationPredictor official Q2 profile"

  it should "match all predictions with reconstructed dependencies" in {
    val visits = HpezFp32Q2Schedule16x16.visits
    val traces = traceRecords
    assert(traces.size == 255)
    assert(visits.size == traces.size)
    val memory = inputWords

    test(new HpezBinary32InterpolationPredictor) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      visits.zip(traces).zipWithIndex.foreach {
        case ((visit, trace), position) =>
          assert(visit.level == trace.level)
          assert(visit.address == trace.address)
          assert(memory(visit.address) == trace.originalBits,
            s"original mismatch at position $position address ${visit.address}")
          val kind = HpezBinary32InterpolationKind.all
            .find(_.litValue.toInt == visit.kernelTag).get

          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.originalBits.poke(memory(visit.address).U)
          dut.io.in.bits.kind.poke(kind)
          (0 until 6).foreach(index =>
            dut.io.in.bits.operandBits(index).poke(0.U))
          visit.operandAddresses.zipWithIndex.foreach { case (address, index) =>
            dut.io.in.bits.operandBits(index).poke(memory(address).U)
          }
          dut.io.in.bits.frameStart.poke((position == 0).B)
          dut.io.in.bits.frameEnd.poke((position == 254).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          var cycles = 0
          while (!dut.io.out.valid.peek().litToBoolean && cycles < 4096) {
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 4096,
            s"prediction timed out at position $position")
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.originalBits.expect(trace.originalBits.U)
          dut.io.out.bits.predictedBits.expect(trace.predictedBits.U)
          dut.io.out.bits.frameStart.expect((position == 0).B)
          dut.io.out.bits.frameEnd.expect((position == 254).B)
          dut.clock.step()

          memory(visit.address) = trace.reconstructedBits
      }
    }
  }
}
