/*
 * ReMoZ | shared / lz | LzSourceByteStoreSpec
 *
 * - Provide two independent combinational reads in register mode.
 * - Return simultaneous block-RAM reads exactly one cycle later.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies independent dual reads and the block-RAM response contract. */
class LzSourceByteStoreSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzSourceByteStore"

  private def initialize(dut: LzSourceByteStore): Unit = {
    dut.io.writeEnable.poke(false.B)
    dut.io.writeAddress.poke(0.U)
    dut.io.writeData.poke(0.U)
    dut.io.readAEnable.poke(false.B)
    dut.io.readAAddress.poke(0.U)
    dut.io.readBEnable.poke(false.B)
    dut.io.readBAddress.poke(0.U)
  }

  private def load(dut: LzSourceByteStore, source: Seq[Int]): Unit = {
    source.zipWithIndex.foreach { case (byte, address) =>
      dut.io.writeEnable.poke(true.B)
      dut.io.writeAddress.poke(address.U)
      dut.io.writeData.poke(byte.U)
      dut.clock.step()
    }
    dut.io.writeEnable.poke(false.B)
  }

  it should "provide two independent combinational reads in register mode" in {
    test(new LzSourceByteStore(sourceBytes = 16)) { dut =>
      initialize(dut)
      val source = (0 until 16).map(index => (index * 29 + 7) & 0xff)
      load(dut, source)
      dut.io.readAEnable.poke(true.B)
      dut.io.readAAddress.poke(3.U)
      dut.io.readBEnable.poke(true.B)
      dut.io.readBAddress.poke(12.U)
      dut.io.readAValid.expect(true.B)
      dut.io.readBValid.expect(true.B)
      dut.io.readAData.expect(source(3).U)
      dut.io.readBData.expect(source(12).U)
    }
  }

  it should "return simultaneous block-RAM reads exactly one cycle later" in {
    test(new LzSourceByteStore(
      sourceBytes = 64, useBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val source = (0 until 64).map(index => (index * 53 + 19) & 0xff)
      load(dut, source)

      Seq((0, 63), (7, 31), (42, 11)).foreach { case (a, b) =>
        dut.io.readAEnable.poke(true.B)
        dut.io.readAAddress.poke(a.U)
        dut.io.readBEnable.poke(true.B)
        dut.io.readBAddress.poke(b.U)
        dut.io.readAValid.expect(false.B)
        dut.io.readBValid.expect(false.B)
        dut.clock.step()
        dut.io.readAEnable.poke(false.B)
        dut.io.readBEnable.poke(false.B)
        dut.io.readAValid.expect(true.B)
        dut.io.readBValid.expect(true.B)
        dut.io.readAData.expect(source(a).U)
        dut.io.readBData.expect(source(b).U)
        dut.clock.step()
      }
    }
  }
}
