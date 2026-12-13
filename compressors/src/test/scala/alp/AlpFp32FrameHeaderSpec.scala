/*
 * ReMoZ | alp | AlpFp32FrameHeaderSpec
 *
 * - Serialize decimal and ALP-RD prefixes byte exactly.
 * - Parse both prefixes and reject reserved-bit corruption.
 */

package modularhwcomp.formats.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32FrameHeaderSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "ALP1 frame header"

  private val decimalBytes = Vector(
    0x41, 0x4c, 0x50, 0x31, 1, 0, 0, 0,
    0x00, 0x10, 0x00, 0x00,
    0x04, 0x00, 0x00, 0x00)

  private val rdBytes = Vector(
    0x41, 0x4c, 0x50, 0x31, 1, 1, 0, 0,
    0x00, 0x04, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00,
    23, 1, 2, 0,
    126, 0, 125, 0,
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)

  private def driveHeader(
      dut: AlpFp32FrameHeaderSerializer,
      rd: Boolean): Unit = {
    dut.io.in.bits.schemeRd.poke(rd.B)
    dut.io.in.bits.sampleCount.poke((if (rd) 1024 else 4096).U)
    dut.io.in.bits.vectorCount.poke((if (rd) 1 else 4).U)
    dut.io.in.bits.rightBitWidth.poke((if (rd) 23 else 0).U)
    dut.io.in.bits.leftBitWidth.poke((if (rd) 1 else 0).U)
    dut.io.in.bits.dictionarySize.poke((if (rd) 2 else 0).U)
    for (index <- 0 until 8) {
      val value =
        if (rd && index == 0) 126
        else if (rd && index == 1) 125
        else 0
      dut.io.in.bits.dictionary(index).poke(value.U)
    }
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def collect(
      dut: AlpFp32FrameHeaderSerializer,
      expected: Vector[Int]): Unit = {
    for (index <- expected.indices) {
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(expected(index).U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect((index == 0).B)
      dut.io.out.bits.frameEnd.expect((index == expected.size - 1).B)
      if (index == 5 || index == expected.size - 2) {
        dut.clock.step(2)
        dut.io.out.bits.data.expect(expected(index).U)
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
    }
    dut.io.out.valid.expect(false.B)
  }

  it should "serialize decimal and ALP-RD prefixes byte exactly" in {
    test(new AlpFp32FrameHeaderSerializer)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      driveHeader(dut, rd = false)
      collect(dut, decimalBytes)
      driveHeader(dut, rd = true)
      collect(dut, rdBytes)

      // Duplicate active entries are rejected without leaking a byte.
      dut.io.in.bits.schemeRd.poke(true.B)
      dut.io.in.bits.sampleCount.poke(1024.U)
      dut.io.in.bits.vectorCount.poke(1.U)
      dut.io.in.bits.rightBitWidth.poke(23.U)
      dut.io.in.bits.leftBitWidth.poke(1.U)
      dut.io.in.bits.dictionarySize.poke(2.U)
      dut.io.in.bits.dictionary(0).poke(126.U)
      dut.io.in.bits.dictionary(1).poke(126.U)
      for (index <- 2 until 8) {
        dut.io.in.bits.dictionary(index).poke(0.U)
      }
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  private def feed(
      dut: AlpFp32FrameHeaderParser,
      bytes: Vector[Int]): Unit = {
    for (index <- bytes.indices) {
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "parse both prefixes and reject reserved-bit corruption" in {
    test(new AlpFp32FrameHeaderParser)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      feed(dut, decimalBytes)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.schemeRd.expect(false.B)
      dut.io.out.bits.sampleCount.expect(4096.U)
      dut.io.out.bits.vectorCount.expect(4.U)
      dut.clock.step(3)
      dut.io.out.bits.sampleCount.expect(4096.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      feed(dut, rdBytes)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.schemeRd.expect(true.B)
      dut.io.out.bits.sampleCount.expect(1024.U)
      dut.io.out.bits.rightBitWidth.expect(23.U)
      dut.io.out.bits.leftBitWidth.expect(1.U)
      dut.io.out.bits.dictionarySize.expect(2.U)
      dut.io.out.bits.dictionary(0).expect(126.U)
      dut.io.out.bits.dictionary(1).expect(125.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      val corrupted = decimalBytes.updated(6, 1)
      feed(dut, corrupted)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }
}
