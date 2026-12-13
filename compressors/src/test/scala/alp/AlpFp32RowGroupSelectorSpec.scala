/*
 * ReMoZ | alp | AlpFp32RowGroupSelectorSpec
 *
 * - Match upstream decimal and RD states and recover from malformed framing.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32RowGroupSelectorSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32RowGroupSelector"

  private final case class Expected(
      schemeRd: Boolean,
      factor: Int = 0,
      exponent: Int = 0,
      rightWidth: Int = 0,
      leftWidth: Int = 0,
      dictionary: Vector[Int] = Vector.empty)

  private def decimalSample: Vector[Long] =
    (0 until 1024 by 32).map { index =>
      java.lang.Float.floatToRawIntBits(
        ((index % 101 - 50).toDouble / 10.0).toFloat
      ).toLong & 0xffffffffL
    }.toVector

  private def datasetSample(relative: String): Vector[Long] = {
    val root = Paths.get("..").toAbsolutePath.normalize
    val bytes = Files.readAllBytes(root.resolve(relative))
    require(bytes.length >= 4096)
    val words = ByteBuffer
      .wrap(bytes.take(4096))
      .order(ByteOrder.LITTLE_ENDIAN)
      .asIntBuffer()
    val values = Array.ofDim[Int](1024)
    words.get(values)
    (0 until 1024 by 32)
      .map(index => values(index).toLong & 0xffffffffL)
      .toVector
  }

  private def send(
      dut: AlpFp32RowGroupSelector,
      values: Vector[Long]
  ): Unit = {
    dut.clock.setTimeout(0)
    values.size shouldBe 32
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
    values.zipWithIndex.foreach { case (value, index) =>
      var waited = 0
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
        waited += 1
        assert(waited < 20)
      }
      dut.io.in.bits.storedBits.poke(value.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def awaitAndCheck(
      dut: AlpFp32RowGroupSelector,
      expected: Expected
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean) {
      // No interface can transfer while the row-group search is active.
      // Batch stepping keeps the long serialized control-path test fast.
      dut.clock.step(100)
      cycles += 100
      assert(cycles < 1000000, "ALP selector did not terminate")
    }
    dut.io.out.bits.isValid.expect(true.B)
    dut.io.out.bits.schemeRd.expect(expected.schemeRd.B)
    dut.io.out.bits.sampledValues.expect(32.U)
    if (expected.schemeRd) {
      dut.io.out.bits.factor.expect(0.U)
      dut.io.out.bits.exponent.expect(0.U)
      dut.io.out.bits.rightBitWidth.expect(expected.rightWidth.U)
      dut.io.out.bits.leftBitWidth.expect(expected.leftWidth.U)
      dut.io.out.bits.dictionarySize.expect(expected.dictionary.size.U)
      expected.dictionary.zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.dictionary(index).expect(value.U)
      }
      for (index <- expected.dictionary.size until 8) {
        dut.io.out.bits.dictionary(index).expect(0.U)
      }
    } else {
      dut.io.out.bits.factor.expect(expected.factor.U)
      dut.io.out.bits.exponent.expect(expected.exponent.U)
      dut.io.out.bits.rightBitWidth.expect(0.U)
      dut.io.out.bits.leftBitWidth.expect(0.U)
      dut.io.out.bits.dictionarySize.expect(0.U)
      for (index <- 0 until 8) {
        dut.io.out.bits.dictionary(index).expect(0.U)
      }
    }

    val snapshot =
      Vector(
        dut.io.out.bits.schemeRd.peek().litValue,
        dut.io.out.bits.factor.peek().litValue,
        dut.io.out.bits.exponent.peek().litValue,
        dut.io.out.bits.rightBitWidth.peek().litValue,
        dut.io.out.bits.leftBitWidth.peek().litValue,
        dut.io.out.bits.dictionarySize.peek().litValue,
        dut.io.out.bits.sampledValues.peek().litValue,
        dut.io.out.bits.isValid.peek().litValue
      ) ++ dut.io.out.bits.dictionary.map(_.peek().litValue)
    dut.clock.step(5)
    dut.io.out.valid.expect(true.B)
    val held =
      Vector(
        dut.io.out.bits.schemeRd.peek().litValue,
        dut.io.out.bits.factor.peek().litValue,
        dut.io.out.bits.exponent.peek().litValue,
        dut.io.out.bits.rightBitWidth.peek().litValue,
        dut.io.out.bits.leftBitWidth.peek().litValue,
        dut.io.out.bits.dictionarySize.peek().litValue,
        dut.io.out.bits.sampledValues.peek().litValue,
        dut.io.out.bits.isValid.peek().litValue
      ) ++ dut.io.out.bits.dictionary.map(_.peek().litValue)
    held shouldBe snapshot
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.valid.expect(false.B)
    dut.io.out.ready.poke(false.B)
  }

  it should "match upstream decimal and RD states and recover from malformed framing" in {
    test(new AlpFp32RowGroupSelector)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)

      // A malformed first marker must yield one canonical invalid result.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.storedBits.poke(0.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.schemeRd.expect(false.B)
      dut.io.out.bits.factor.expect(0.U)
      dut.io.out.bits.exponent.expect(0.U)
      dut.io.out.bits.rightBitWidth.expect(0.U)
      dut.io.out.bits.leftBitWidth.expect(0.U)
      dut.io.out.bits.dictionarySize.expect(0.U)
      dut.io.out.bits.sampledValues.expect(0.U)
      for (index <- 0 until 8) {
        dut.io.out.bits.dictionary(index).expect(0.U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      // Recovery and the decimal-friendly upstream state.
      send(dut, decimalSample)
      awaitAndCheck(dut, Expected(
        schemeRd = false,
        factor = 7,
        exponent = 8))

      val rdCases = Vector(
        (
          "data_files/Public_datasets/single_frames/cesm_atm_cldhgh_frame0000.dat",
          Expected(
            schemeRd = true,
            rightWidth = 23,
            leftWidth = 1,
            dictionary = Vector(126, 125))
        ),
        (
          "data_files/Public_datasets/single_frames/hurricane_isabel_cloud_f48_frame0000.dat",
          Expected(
            schemeRd = true,
            rightWidth = 23,
            leftWidth = 3,
            dictionary = Vector(0, 113, 115, 114, 108, 111, 107, 112))
        ),
        (
          "data_files/Public_datasets/single_frames/exaalt_xx_frame0000.dat",
          Expected(
            schemeRd = true,
            rightWidth = 25,
            leftWidth = 2,
            dictionary = Vector(96, 32, 95, 31))
        )
      )
      rdCases.foreach { case (path, expected) =>
        send(dut, datasetSample(path))
        awaitAndCheck(dut, expected)
      }
    }
  }
}
