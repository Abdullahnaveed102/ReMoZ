/*
 * ReMoZ | infrastructure | ExplicitBlockRam1R1WSpec
 *
 * - Register reads, hold idle output, and support distinct-port traffic.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies the cycle-level contract of the explicit FPGA block-memory
  * template. Verilator is required because the storage array is an inline
  * Verilog black box rather than a Chisel behavioral memory.
  */
class ExplicitBlockRam1R1WSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "ExplicitBlockRam1R1WModule"

  it should "register reads, hold idle output, and support distinct-port traffic" in {
    test(new ExplicitBlockRam1R1WModule(depth = 16, dataBits = 32))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        dut.io.writeEnable.poke(false.B)
        dut.io.writeAddress.poke(0.U)
        dut.io.writeData.poke(0.U)

        def write(address: Int, value: BigInt): Unit = {
          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(address.U)
          dut.io.writeData.poke(value.U)
          dut.clock.step()
          dut.io.writeEnable.poke(false.B)
        }

        write(3, BigInt("12345678", 16))
        write(9, BigInt("89abcdef", 16))

        // The output changes only after a clock carrying readEnable.
        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(3.U)
        dut.clock.step()
        dut.io.readData.expect(BigInt("12345678", 16).U)

        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(9.U)
        dut.clock.step(2)
        dut.io.readData.expect(BigInt("12345678", 16).U)

        // A read and a write to distinct addresses use the two ports together.
        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(9.U)
        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(5.U)
        dut.io.writeData.poke(BigInt("deadbeef", 16).U)
        dut.clock.step()
        dut.io.readData.expect(BigInt("89abcdef", 16).U)
        dut.io.writeEnable.poke(false.B)

        dut.io.readAddress.poke(5.U)
        dut.clock.step()
        dut.io.readData.expect(BigInt("deadbeef", 16).U)

        // Deasserting readEnable retains the last registered value.
        dut.io.readEnable.poke(false.B)
        dut.clock.step(2)
        dut.io.readData.expect(BigInt("deadbeef", 16).U)
      }
  }
}
