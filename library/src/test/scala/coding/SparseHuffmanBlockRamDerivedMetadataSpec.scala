/*
 * ReMoZ | coding | SparseHuffmanBlockRamDerivedMetadataSpec
 *
 * - Publish the accepted zero-symbol count as artifact metadata.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies the optional PEH1 zero-symbol metadata reduction at the store. */
class SparseHuffmanBlockRamDerivedMetadataSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram"

  it should "publish the accepted zero-symbol count as artifact metadata" in {
    test(new SparseHuffmanSymbolStreamArtifactStoreBlockRamHistogram(
      symbolBits = 7,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8,
      useExplicitBlockRam = false,
      deriveMetadataFromZeroSymbol = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.histogramRead.valid.poke(false.B)
      dut.io.histogramOut.ready.poke(false.B)
      dut.io.codebookRead.valid.poke(false.B)
      dut.io.codebookOut.ready.poke(false.B)
      dut.io.treeRead.valid.poke(false.B)
      dut.io.treeOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)

      val symbols = Vector(0, 3, 0, 3, 3)
      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.symbolCount.poke(symbols.size.U)
      dut.io.cfg.bits.metadata.poke(0xa5.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      symbols.zipWithIndex.foreach { case (symbol, index) =>
        dut.io.in.bits.symbol.poke(symbol.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == symbols.size).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      var cycles = 0
      while (!dut.io.descriptor.valid.peekBoolean() && cycles < 20000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      dut.io.descriptor.bits.frameId.expect(41.U)
      dut.io.descriptor.bits.symbolCount.expect(symbols.size.U)
      dut.io.descriptor.bits.entryCount.expect(2.U)
      dut.io.descriptor.bits.metadata.expect(2.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      dut.io.release.bits.poke(41.U)
      dut.io.release.valid.poke(true.B)
      while (!dut.io.release.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
    }
  }
}
