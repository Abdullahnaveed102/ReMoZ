/*
 * ReMoZ | peh | PredictiveEscapeHuffmanPayloadAssemblerAddressedSpec
 *
 * - Join tree entropy and addressed side sections exactly.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class PredictiveEscapeHuffmanPayloadAssemblerAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  behavior of "PredictiveEscapeHuffmanPayloadAssemblerAddressed"

  it should "join tree entropy and addressed side sections exactly" in {
    test(new PredictiveEscapeHuffmanPayloadAssemblerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 8,
      maxCodeBits = 7
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.descriptor.valid.poke(false.B)
      dut.io.treeBytes.valid.poke(false.B)
      dut.io.entropyBytes.valid.poke(false.B)
      dut.io.sideRead.ready.poke(true.B)
      dut.io.sideIn.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val tree = Vector(0, 1, 1, 1, 2)
      val entropy = Vector(0x58)
      val sides = Vector(0x1234)
      val expected = tree ++ entropy ++ Vector(0x34, 0x12)
      val metadata = (BigInt(2) << 32) | 1

      dut.io.cfg.bits.mode.poke(2.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.sampleBytes.poke(2.U)
      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.sampleCount.poke(3.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.bits.restartInterval.poke(2.U)
      dut.io.cfg.bits.sideCount.poke(1.U)
      dut.io.cfg.bits.leafCount.poke(2.U)
      dut.io.cfg.bits.treeBytes.poke(tree.length.U)
      dut.io.cfg.bits.entropyBitCount.poke(6.U)
      dut.io.cfg.bits.payloadByteCount.poke(expected.length.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.descriptor.bits.frameId.poke(31.U)
      dut.io.descriptor.bits.denseCount.poke(3.U)
      dut.io.descriptor.bits.sideCount.poke(1.U)
      dut.io.descriptor.bits.metadata.poke(metadata.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val random = new Random(0xaffe)
      var treeIndex = 0
      var entropyIndex = 0
      var sidePending: Option[Int] = None
      var output = Vector.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while (output.length < expected.length && cycles < 1000) {
        val driveTree = treeIndex < tree.length && random.nextBoolean()
        dut.io.treeBytes.valid.poke(driveTree.B)
        if (treeIndex < tree.length) {
          dut.io.treeBytes.bits.data.poke(tree(treeIndex).U)
          dut.io.treeBytes.bits.nBytes.poke(1.U)
          dut.io.treeBytes.bits.frameStart.poke((treeIndex == 0).B)
          dut.io.treeBytes.bits.frameEnd.poke(
            (treeIndex + 1 == tree.length).B)
        }
        val driveEntropy =
          entropyIndex < entropy.length && random.nextBoolean()
        dut.io.entropyBytes.valid.poke(driveEntropy.B)
        if (entropyIndex < entropy.length) {
          dut.io.entropyBytes.bits.data.poke(entropy(entropyIndex).U)
          dut.io.entropyBytes.bits.nBytes.poke(1.U)
          dut.io.entropyBytes.bits.frameStart.poke((entropyIndex == 0).B)
          dut.io.entropyBytes.bits.frameEnd.poke(
            (entropyIndex + 1 == entropy.length).B)
        }
        dut.io.sideIn.valid.poke(
          (sidePending.nonEmpty && random.nextBoolean()).B)
        sidePending.foreach { address =>
          dut.io.sideIn.bits.data.poke(sides(address).U)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val treeFire = dut.io.treeBytes.valid.peek().litToBoolean &&
          dut.io.treeBytes.ready.peek().litToBoolean
        val entropyFire = dut.io.entropyBytes.valid.peek().litToBoolean &&
          dut.io.entropyBytes.ready.peek().litToBoolean
        val sideRequest = dut.io.sideRead.valid.peek().litToBoolean
        val sideAddress = dut.io.sideRead.bits.peek().litValue.toInt
        val sideResponse = dut.io.sideIn.valid.peek().litToBoolean &&
          dut.io.sideIn.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val beat = if (outFire) {
          Some((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (treeFire) treeIndex += 1
        if (entropyFire) entropyIndex += 1
        if (sideResponse) sidePending = None
        if (sideRequest) sidePending = Some(sideAddress)
        beat.foreach(value => output :+= value)
        cycles += 1
      }

      output.map(_._1) shouldBe expected
      output.head._2 shouldBe true
      output.last._3 shouldBe true
      dut.io.busy.expect(false.B)
    }
  }
}
