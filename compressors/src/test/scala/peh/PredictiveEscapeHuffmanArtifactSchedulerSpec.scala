/*
 * ReMoZ | peh | PredictiveEscapeHuffmanArtifactSchedulerSpec
 *
 * - Build once and emit exact-sized tree and entropy byte sections.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class PredictiveEscapeHuffmanArtifactSchedulerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  behavior of "PredictiveEscapeHuffmanArtifactScheduler"

  it should "build once and emit exact-sized tree and entropy byte sections" in {
    test(new PredictiveEscapeHuffmanArtifactScheduler(
      maxFrameSamples = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7,
      metadataBits = 8,
      useExplicitBlockRam = false,
      validateTreeTraversal = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.entropy.ready.poke(false.B)
      dut.io.reuse.valid.poke(false.B)
      dut.io.treeBytes.ready.poke(false.B)
      dut.io.artifact.ready.poke(true.B)
      dut.io.symbols.valid.poke(false.B)
      dut.io.entropyBytes.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)
      dut.clock.step()

      val symbols = Vector(1, 2, 3, 1)
      dut.io.cfg.bits.frameId.poke(21.U)
      dut.io.cfg.bits.symbolCount.poke(symbols.length.U)
      dut.io.cfg.bits.metadata.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      symbols.zipWithIndex.foreach { case (symbol, index) =>
        dut.io.in.bits.symbol.poke(symbol.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index + 1 == symbols.length).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      dut.io.entropy.ready.poke(true.B)
      var entropyBitCount = 0
      var entryCount = 0
      var cycles = 0
      while (entropyBitCount == 0 && cycles < 5000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.entropy.valid.peek().litToBoolean) {
          dut.io.entropy.bits.frameId.expect(21.U)
          dut.io.entropy.bits.symbolCount.expect(symbols.length.U)
          entropyBitCount = dut.io.entropy.bits.bitCount.peek().litValue.toInt
          entryCount = dut.io.entropy.bits.entryCount.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      entropyBitCount should be >= symbols.length
      entryCount shouldBe 3
      dut.io.entropy.ready.poke(false.B)

      dut.io.reuse.bits.frameId.poke(21.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      val random = new Random(0xa271)
      var replayIndex = 0
      var tree = Vector.empty[(Int, Boolean, Boolean)]
      var entropy = Vector.empty[(Int, Boolean, Boolean)]
      var completeSeen = false
      cycles = 0
      while (!completeSeen && cycles < 10000) {
        dut.io.treeBytes.ready.poke(random.nextBoolean().B)
        dut.io.entropyBytes.ready.poke(random.nextBoolean().B)
        val driveSymbol =
          replayIndex < symbols.length && random.nextBoolean()
        dut.io.symbols.valid.poke(driveSymbol.B)
        if (replayIndex < symbols.length) {
          dut.io.symbols.bits.symbol.poke(symbols(replayIndex).U)
          dut.io.symbols.bits.frameStart.poke((replayIndex == 0).B)
          dut.io.symbols.bits.frameEnd.poke(
            (replayIndex + 1 == symbols.length).B)
        }

        val replayFire = dut.io.symbols.valid.peek().litToBoolean &&
          dut.io.symbols.ready.peek().litToBoolean
        val treeFire = dut.io.treeBytes.valid.peek().litToBoolean &&
          dut.io.treeBytes.ready.peek().litToBoolean
        val treeBeat = if (treeFire) {
          Some((
            dut.io.treeBytes.bits.data.peek().litValue.toInt,
            dut.io.treeBytes.bits.frameStart.peek().litToBoolean,
            dut.io.treeBytes.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        val entropyFire = dut.io.entropyBytes.valid.peek().litToBoolean &&
          dut.io.entropyBytes.ready.peek().litToBoolean
        val entropyBeat = if (entropyFire) {
          Some((
            dut.io.entropyBytes.bits.data.peek().litValue.toInt,
            dut.io.entropyBytes.bits.frameStart.peek().litToBoolean,
            dut.io.entropyBytes.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        val completed = dut.io.complete.valid.peek().litToBoolean
        if (completed) dut.io.complete.bits.expect(21.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (replayFire) replayIndex += 1
        treeBeat.foreach(value => tree :+= value)
        entropyBeat.foreach(value => entropy :+= value)
        completeSeen ||= completed
        cycles += 1
      }

      replayIndex shouldBe symbols.length
      tree.length shouldBe 3 * entryCount - 1
      tree.head._2 shouldBe true
      tree.last._3 shouldBe true
      var treeIndex = 0
      var visitedNodes = 0
      var visitedLeaves = 0
      while (treeIndex < tree.length) {
        val tag = tree(treeIndex)._1
        tag should (be(0) or be(1))
        visitedNodes += 1
        if (tag == 1) {
          visitedLeaves += 1
          treeIndex += 2
        } else treeIndex += 1
      }
      visitedNodes shouldBe 2 * entryCount - 1
      visitedLeaves shouldBe entryCount
      entropy.length shouldBe (entropyBitCount + 7) / 8
      entropy.head._2 shouldBe true
      entropy.last._3 shouldBe true
      completeSeen shouldBe true

      dut.io.symbols.valid.poke(false.B)
      dut.io.treeBytes.ready.poke(false.B)
      dut.io.entropyBytes.ready.poke(false.B)
      dut.io.release.bits.poke(21.U)
      dut.io.release.valid.poke(true.B)
      while (!dut.io.release.ready.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
