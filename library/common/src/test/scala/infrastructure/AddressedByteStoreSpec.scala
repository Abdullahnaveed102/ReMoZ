/*
 * ReMoZ | infrastructure | AddressedByteStoreSpec
 *
 * - Provide same-cycle addressed reads in register mode.
 * - Return a one-cycle response in block-RAM mode.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies the latency-neutral contract used by retained format payloads. */
class AddressedByteStoreSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "AddressedByteStore"

  private def initialize(dut: AddressedByteStore): Unit = {
    dut.io.writeEnable.poke(false.B)
    dut.io.writeAddress.poke(0.U)
    dut.io.writeData.poke(0.U)
    dut.io.readEnable.poke(false.B)
    dut.io.readAddress.poke(0.U)
  }

  it should "provide same-cycle addressed reads in register mode" in {
    test(new AddressedByteStore(depth = 32)) { dut =>
      initialize(dut)
      dut.io.writeEnable.poke(true.B)
      dut.io.writeAddress.poke(7.U)
      dut.io.writeData.poke(0xa5.U)
      dut.clock.step()

      dut.io.writeEnable.poke(false.B)
      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(7.U)
      dut.io.readValid.expect(true.B)
      dut.io.readData.expect(0xa5.U)
    }
  }

  it should "return a one-cycle response in block-RAM mode" in {
    test(new AddressedByteStore(depth = 32, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(19.U)
        dut.io.writeData.poke(0x5a.U)
        dut.clock.step()

        dut.io.writeEnable.poke(false.B)
        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(19.U)
        dut.io.readValid.expect(false.B)
        dut.clock.step()
        dut.io.readValid.expect(true.B)
        dut.io.readData.expect(0x5a.U)

        dut.io.readEnable.poke(false.B)
        dut.clock.step()
        dut.io.readValid.expect(false.B)
      }
  }

  it should "sustain ordered block-RAM reads at one request per cycle" in {
    test(new AddressedByteStore(depth = 17, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        val contents = Seq(0 -> 0x12, 8 -> 0x80, 16 -> 0xfe)
        contents.foreach { case (address, value) =>
          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(address.U)
          dut.io.writeData.poke(value.U)
          dut.clock.step()
        }

        dut.io.writeEnable.poke(false.B)
        dut.io.readEnable.poke(true.B)
        contents.zipWithIndex.foreach { case ((address, _), index) =>
          dut.io.readAddress.poke(address.U)
          if (index == 0) dut.io.readValid.expect(false.B)
          else {
            dut.io.readValid.expect(true.B)
            dut.io.readData.expect(contents(index - 1)._2.U)
          }
          dut.clock.step()
        }
        dut.io.readEnable.poke(false.B)
        dut.io.readValid.expect(true.B)
        dut.io.readData.expect(contents.last._2.U)
        dut.clock.step()
        dut.io.readValid.expect(false.B)
      }
  }

  it should "allow a distinct-address read and write in register mode" in {
    test(new AddressedByteStore(depth = 17)) { dut =>
      initialize(dut)
      dut.io.writeEnable.poke(true.B)
      dut.io.writeAddress.poke(3.U)
      dut.io.writeData.poke(0x33.U)
      dut.clock.step()

      dut.io.writeAddress.poke(16.U)
      dut.io.writeData.poke(0xee.U)
      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(3.U)
      dut.io.readValid.expect(true.B)
      dut.io.readData.expect(0x33.U)
      dut.clock.step()

      dut.io.writeEnable.poke(false.B)
      dut.io.readAddress.poke(16.U)
      dut.io.readValid.expect(true.B)
      dut.io.readData.expect(0xee.U)
    }
  }
}
