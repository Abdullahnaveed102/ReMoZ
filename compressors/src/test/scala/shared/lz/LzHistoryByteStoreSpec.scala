/*
 * ReMoZ | shared / lz | LzHistoryByteStoreSpec
 *
 * - Provide combinational register reads and exact overwrites.
 * - Register block-RAM reads and allow distinct read/write traffic.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies both history-store latency contracts and distinct-port traffic. */
class LzHistoryByteStoreSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzHistoryByteStore"

  private def write(
      dut: LzHistoryByteStore,
      address: Int,
      value: Int
  ): Unit = {
    dut.io.writeEnable.poke(true.B)
    dut.io.writeAddress.poke(address.U)
    dut.io.writeData.poke(value.U)
    dut.clock.step()
    dut.io.writeEnable.poke(false.B)
  }

  it should "provide combinational register reads and exact overwrites" in {
    test(new LzHistoryByteStore(8, useBlockRam = false)) { dut =>
      dut.io.readEnable.poke(false.B)
      dut.io.readAddress.poke(0.U)
      write(dut, 2, 0x41)
      write(dut, 6, 0x5a)

      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(2.U)
      dut.io.readValid.expect(true.B)
      dut.io.readData.expect(0x41.U)

      write(dut, 2, 0x7e)
      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(2.U)
      dut.io.readData.expect(0x7e.U)

      dut.io.readAddress.poke(6.U)
      dut.io.readData.expect(0x5a.U)
    }
  }

  it should "register block-RAM reads and allow distinct read/write traffic" in {
    test(new LzHistoryByteStore(8, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        write(dut, 2, 0x41)
        write(dut, 6, 0x5a)

        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(2.U)
        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(7.U)
        dut.io.writeData.poke(0x33.U)
        dut.io.readValid.expect(false.B)
        dut.clock.step()
        dut.io.readValid.expect(true.B)
        dut.io.readData.expect(0x41.U)

        dut.io.readEnable.poke(false.B)
        dut.io.writeEnable.poke(false.B)
        dut.clock.step()
        dut.io.readValid.expect(false.B)
        dut.io.readData.expect(0x41.U)

        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(7.U)
        dut.clock.step()
        dut.io.readValid.expect(true.B)
        dut.io.readData.expect(0x33.U)
      }
  }
}
