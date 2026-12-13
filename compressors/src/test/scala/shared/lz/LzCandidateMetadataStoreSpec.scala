/*
 * ReMoZ | shared / lz | LzCandidateMetadataStoreSpec
 *
 * - Provide exact combinational register reads and overwrite entries.
 * - Return registered block-RAM reads and hold data while idle.
 */

package modularhwcomp.families.lz

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies both metadata-store latency contracts, overwrite, and idle hold. */
class LzCandidateMetadataStoreSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzCandidateMetadataStore"

  private def pokeWrite(
      dut: LzCandidateMetadataStore,
      address: Int,
      matched: Boolean,
      candidatePosition: Int,
      offset: Int
  ): Unit = {
    dut.io.writeEnable.poke(true.B)
    dut.io.writeAddress.poke(address.U)
    dut.io.writeData.matched.poke(matched.B)
    dut.io.writeData.candidatePosition.poke(candidatePosition.U)
    dut.io.writeData.offset.poke(offset.U)
    dut.clock.step()
    dut.io.writeEnable.poke(false.B)
  }

  private def expectData(
      dut: LzCandidateMetadataStore,
      matched: Boolean,
      candidatePosition: Int,
      offset: Int
  ): Unit = {
    dut.io.readData.matched.expect(matched.B)
    dut.io.readData.candidatePosition.expect(candidatePosition.U)
    dut.io.readData.offset.expect(offset.U)
  }

  it should "provide exact combinational register reads and overwrite entries" in {
    test(new LzCandidateMetadataStore(8, useBlockRam = false)) { dut =>
      dut.io.readEnable.poke(false.B)
      dut.io.readAddress.poke(0.U)
      pokeWrite(dut, 3, matched = true, candidatePosition = 1, offset = 2)
      pokeWrite(dut, 5, matched = false, candidatePosition = 0, offset = 0)

      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(3.U)
      dut.io.readValid.expect(true.B)
      expectData(dut, matched = true, candidatePosition = 1, offset = 2)

      pokeWrite(dut, 3, matched = false, candidatePosition = 2, offset = 1)
      dut.io.readEnable.poke(true.B)
      dut.io.readAddress.poke(3.U)
      expectData(dut, matched = false, candidatePosition = 2, offset = 1)
    }
  }

  it should "return registered block-RAM reads and hold data while idle" in {
    test(new LzCandidateMetadataStore(8, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        pokeWrite(dut, 2, matched = true, candidatePosition = 0, offset = 2)
        pokeWrite(dut, 6, matched = true, candidatePosition = 2, offset = 4)

        dut.io.readEnable.poke(true.B)
        dut.io.readAddress.poke(6.U)
        dut.io.readValid.expect(false.B)
        dut.clock.step()
        dut.io.readValid.expect(true.B)
        expectData(dut, matched = true, candidatePosition = 2, offset = 4)

        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(2.U)
        dut.clock.step(2)
        dut.io.readValid.expect(false.B)
        expectData(dut, matched = true, candidatePosition = 2, offset = 4)
      }
  }
}
