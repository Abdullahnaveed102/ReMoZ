/*
 * ReMoZ | sperr | SperrFp32StreamFramingSpec
 *
 * - Parse the complete pinned official stream exactly under stalls.
 * - Assemble the official byte stream exactly under stalls.
 */

package modularhwcomp.families.sperr

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

class SperrFp32StreamFramingSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SPERR FP32 official stream framing"

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val evidence = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906")
  private val official = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01.sperr")).map(_ & 0xff).toVector
  private val main = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01_speck2d.bin")).map(_ & 0xff).toVector
  private val outlier = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01_outlier_speck1d.bin")).map(_ & 0xff).toVector
  private val conditioner = Files.readAllBytes(evidence.resolve(
    "official_16x16_conditioner_header.bin"))
  private val mean = BigInt(ByteBuffer.wrap(conditioner, 1, 8)
    .order(ByteOrder.LITTLE_ENDIAN).getLong()) & ((BigInt(1) << 64) - 1)
  private val qBytes = Files.readAllBytes(evidence.resolve(
    "official_16x16_pwe_0p01_q.f64"))
  private val q = BigInt(ByteBuffer.wrap(qBytes)
    .order(ByteOrder.LITTLE_ENDIAN).getLong()) & ((BigInt(1) << 64) - 1)

  it should "parse the complete pinned official stream exactly under stalls" in {
    test(new SperrFp32StreamParser) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.mainOut.ready.poke(false.B)
      dut.io.outlierOut.ready.poke(false.B)
      dut.clock.step()
      official.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == official.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.isConstant.expect(false.B)
      dut.io.descriptor.bits.meanOrConstantBits.expect(mean.U)
      dut.io.descriptor.bits.qBits.expect(q.U)
      dut.io.descriptor.bits.mainBytes.expect(main.size.U)
      dut.io.descriptor.bits.outlierBytes.expect(outlier.size.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      val observedMain = ArrayBuffer.empty[Int]
      var cycle = 0
      while (observedMain.size < main.size && cycle < 3000) {
        val ready = cycle % 5 != 1
        dut.io.mainOut.ready.poke(ready.B)
        if (dut.io.mainOut.valid.peek().litToBoolean && ready) {
          val index = observedMain.size
          dut.io.mainOut.bits.frameStart.expect((index == 0).B)
          dut.io.mainOut.bits.frameEnd.expect((index == main.size - 1).B)
          observedMain += dut.io.mainOut.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycle += 1
      }
      assert(observedMain.toVector == main)

      val observedOutlier = ArrayBuffer.empty[Int]
      while (observedOutlier.size < outlier.size && cycle < 4000) {
        val ready = cycle % 7 != 3
        dut.io.outlierOut.ready.poke(ready.B)
        if (dut.io.outlierOut.valid.peek().litToBoolean && ready) {
          val index = observedOutlier.size
          dut.io.outlierOut.bits.frameStart.expect((index == 0).B)
          dut.io.outlierOut.bits.frameEnd.expect((index == outlier.size - 1).B)
          observedOutlier += dut.io.outlierOut.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycle += 1
      }
      assert(observedOutlier.toVector == outlier)
    }
  }

  it should "assemble the official byte stream exactly under stalls" in {
    test(new SperrFp32StreamAssembler) { dut =>
      dut.io.descriptor.bits.isConstant.poke(false.B)
      dut.io.descriptor.bits.meanOrConstantBits.poke(mean.U)
      dut.io.descriptor.bits.qBits.poke(q.U)
      dut.io.descriptor.bits.mainBytes.poke(main.size.U)
      dut.io.descriptor.bits.outlierBytes.poke(outlier.size.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.mainIn.valid.poke(false.B)
      dut.io.outlierIn.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var mainIndex = 0
      var outlierIndex = 0
      var cycle = 0
      while (observed.size < official.size && cycle < 4000) {
        val ready = cycle % 6 != 2 && cycle % 6 != 3
        dut.io.out.ready.poke(ready.B)
        if (mainIndex < main.size) {
          dut.io.mainIn.valid.poke(true.B)
          dut.io.mainIn.bits.data.poke(main(mainIndex).U)
          dut.io.mainIn.bits.nBytes.poke(1.U)
          dut.io.mainIn.bits.frameStart.poke((mainIndex == 0).B)
          dut.io.mainIn.bits.frameEnd.poke((mainIndex == main.size - 1).B)
        } else dut.io.mainIn.valid.poke(false.B)
        if (outlierIndex < outlier.size) {
          dut.io.outlierIn.valid.poke(true.B)
          dut.io.outlierIn.bits.data.poke(outlier(outlierIndex).U)
          dut.io.outlierIn.bits.nBytes.poke(1.U)
          dut.io.outlierIn.bits.frameStart.poke((outlierIndex == 0).B)
          dut.io.outlierIn.bits.frameEnd.poke((outlierIndex == outlier.size - 1).B)
        } else dut.io.outlierIn.valid.poke(false.B)

        val mainFire = dut.io.mainIn.valid.peek().litToBoolean &&
          dut.io.mainIn.ready.peek().litToBoolean
        val outlierFire = dut.io.outlierIn.valid.peek().litToBoolean &&
          dut.io.outlierIn.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          val index = observed.size
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == official.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        if (mainFire) mainIndex += 1
        if (outlierFire) outlierIndex += 1
        cycle += 1
      }
      assert(observed.toVector == official)
    }
  }

  it should "emit and parse the canonical constant-field representation" in {
    val constantBits = BigInt("c00a000000000000", 16)
    test(new SperrFp32StreamAssembler) { dut =>
      dut.io.descriptor.bits.isConstant.poke(true.B)
      dut.io.descriptor.bits.meanOrConstantBits.poke(constantBits.U)
      dut.io.descriptor.bits.qBits.poke(0.U)
      dut.io.descriptor.bits.mainBytes.poke(0.U)
      dut.io.descriptor.bits.outlierBytes.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.mainIn.valid.poke(false.B)
      dut.io.outlierIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      val bytes = ArrayBuffer.empty[Int]
      while (bytes.size < 27) {
        if (dut.io.out.valid.peek().litToBoolean)
          bytes += dut.io.out.bits.data.peek().litValue.toInt
        dut.clock.step()
      }
      assert(bytes(10) == 0x81)
      assert(bytes.slice(11, 19) == Vector(0, 1, 0, 0, 0, 0, 0, 0))
      val expectedConstant = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN)
        .putLong(constantBits.toLong).array().map(_ & 0xff).toVector
      assert(bytes.slice(19, 27) == expectedConstant)
    }
  }

  it should "reject a mismatched official outer header" in {
    test(new SperrFp32StreamParser) { dut =>
      dut.io.descriptor.ready.poke(true.B)
      dut.io.mainOut.ready.poke(true.B)
      dut.io.outlierOut.ready.poke(true.B)
      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
    }
  }

  it should "reject a nonzero terminal high SPECK length byte" in {
    val malformed = official.take(27) ++
      Vector.fill(8)(0) ++ Vector(1)
    test(new SperrFp32StreamParser) { dut =>
      dut.io.descriptor.ready.poke(true.B)
      dut.io.mainOut.ready.poke(true.B)
      dut.io.outlierOut.ready.poke(true.B)

      malformed.zipWithIndex.foreach { case (byte, index) =>
        dut.io.in.bits.data.poke(byte.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == malformed.size - 1).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step()
      dut.io.descriptor.valid.expect(false.B)
    }
  }
}
