/*
 * ReMoZ | hpez | HpezFp32EntropyArtifactScheduler16x16Spec
 *
 * - Build and encode the complete official UInt16 quantization frame.
 * - Reject a non-256-sample HPEZ descriptor before any read.
 */

package modularhwcomp.families.hpez

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.io.Source

/** Official HPEZ alphabet coverage through build, reuse, encode, and release. */
class HpezFp32EntropyArtifactScheduler16x16Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val annotations = Seq(
    VerilatorBackendAnnotation,
    // Do not request additional output splitting. The serial-make wrapper also
    // supplies the compatibility aliases needed by Debian Verilator 5.020 and
    // serializes its generated makefile; neither choice changes the hardware.
    VerilatorFlags(Seq("--build-jobs", "1")))

  private def initialize(dut: HpezFp32EntropyArtifactScheduler16x16): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.denseRead.ready.poke(true.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.artifact.ready.poke(true.B)
    dut.io.entropy.ready.poke(true.B)
    dut.io.reuse.valid.poke(false.B)
    dut.io.tree.ready.poke(true.B)
    dut.io.bits.ready.poke(true.B)
    dut.io.release.valid.poke(false.B)
  }

  behavior of "HpezFp32EntropyArtifactScheduler16x16"

  it should "build and encode the complete official UInt16 quantization frame" in {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    val symbols = try {
      0 +: source.getLines().collect {
        case line if line.startsWith("QTRACE,") =>
          line.split(',')(5).toInt
      }.toVector
    } finally source.close()
    val sideCount = symbols.count(_ == 0)
    assert(symbols.size == 256)
    assert(symbols.distinct.size == 150)
    assert(sideCount == 107)

    test(new HpezFp32EntropyArtifactScheduler16x16)
      .withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()

      val frameId = 113
      val bounds = Vector(
        BigInt("3f016345785d8a9a", 16),
        BigInt("3f0745d1745d1746", 16),
        BigInt("3f0d208a5a912e32", 16),
        BigInt("3f1179ec9cbd821e", 16))
      val metadata = bounds.zipWithIndex.map { case (bits, lane) =>
        bits << (64 * lane)
      }.reduce(_ | _)
      val expectedArtifactMetadata =
        (BigInt(sideCount) << 256) | metadata

      dut.io.descriptor.bits.frameId.poke(frameId.U)
      dut.io.descriptor.bits.denseCount.poke(256.U)
      dut.io.descriptor.bits.sideCount.poke(sideCount.U)
      dut.io.descriptor.bits.metadata.poke(metadata.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      var pendingAddress: Option[Int] = None
      var acceptedReads = Vector.empty[Int]
      var artifactSeen = false
      var entropyBits: Option[Int] = None
      var cycles = 0
      while (entropyBits.isEmpty && cycles < 2000000) {
        dut.io.denseIn.valid.poke(pendingAddress.nonEmpty.B)
        pendingAddress.foreach { address =>
          dut.io.denseIn.bits.data.poke(symbols(address).U)
          dut.io.denseIn.bits.needsSide.poke((symbols(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((address == 255).B)
        }
        val requestFire = dut.io.denseRead.valid.peekBoolean() &&
          dut.io.denseRead.ready.peekBoolean()
        val requested = dut.io.denseRead.bits.peek().litValue.toInt
        val responseFire = dut.io.denseIn.valid.peekBoolean() &&
          dut.io.denseIn.ready.peekBoolean()
        if (dut.io.artifact.valid.peekBoolean()) {
          dut.io.artifact.bits.frameId.expect(frameId.U)
          dut.io.artifact.bits.symbolCount.expect(256.U)
          dut.io.artifact.bits.entryCount.expect(150.U)
          dut.io.artifact.bits.nodeCount.expect(299.U)
          dut.io.artifact.bits.rootIndex.expect(298.U)
          dut.io.artifact.bits.symbolOffset.expect(0.U)
          dut.io.artifact.bits.metadata.expect(expectedArtifactMetadata.U)
          artifactSeen = true
        }
        if (dut.io.entropy.valid.peekBoolean()) {
          dut.io.entropy.bits.frameId.expect(frameId.U)
          dut.io.entropy.bits.symbolCount.expect(256.U)
          dut.io.entropy.bits.entryCount.expect(150.U)
          entropyBits = Some(dut.io.entropy.bits.bitCount.peek().litValue.toInt)
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (responseFire) pendingAddress = None
        if (requestFire) {
          assert(pendingAddress.isEmpty)
          pendingAddress = Some(requested)
          acceptedReads :+= requested
        }
        cycles += 1
      }
      assert(cycles < 2000000)
      assert(artifactSeen)
      assert(entropyBits.contains(1341))
      assert(acceptedReads == (0 until 256).toVector)

      dut.io.denseIn.valid.poke(false.B)
      dut.io.reuse.bits.frameId.poke(frameId.U)
      dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.reuse.valid.poke(false.B)

      pendingAddress = None
      acceptedReads = Vector.empty
      var treeBeats = 0
      var bitBeats = 0
      var sawTreeEnd = false
      var sawBitEnd = false
      var completeSeen = false
      cycles = 0
      while (!completeSeen && cycles < 2000000) {
        dut.io.denseIn.valid.poke(pendingAddress.nonEmpty.B)
        pendingAddress.foreach { address =>
          dut.io.denseIn.bits.data.poke(symbols(address).U)
          dut.io.denseIn.bits.needsSide.poke((symbols(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((address == 255).B)
        }
        val requestFire = dut.io.denseRead.valid.peekBoolean() &&
          dut.io.denseRead.ready.peekBoolean()
        val requested = dut.io.denseRead.bits.peek().litValue.toInt
        val responseFire = dut.io.denseIn.valid.peekBoolean() &&
          dut.io.denseIn.ready.peekBoolean()
        if (dut.io.tree.valid.peekBoolean() && dut.io.tree.ready.peekBoolean()) {
          treeBeats += 1
          if (dut.io.tree.bits.frameStart.peekBoolean()) assert(treeBeats == 1)
          if (dut.io.tree.bits.frameEnd.peekBoolean()) {
            sawTreeEnd = true
            assert(treeBeats == 299)
          }
        }
        if (dut.io.bits.valid.peekBoolean() && dut.io.bits.ready.peekBoolean()) {
          bitBeats += 1
          if (dut.io.bits.bits.frameStart.peekBoolean()) assert(bitBeats == 1)
          if (dut.io.bits.bits.frameEnd.peekBoolean()) {
            sawBitEnd = true
            assert(bitBeats == 1341)
          }
        }
        if (dut.io.complete.valid.peekBoolean()) {
          dut.io.complete.bits.expect(frameId.U)
          completeSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (responseFire) pendingAddress = None
        if (requestFire) {
          assert(pendingAddress.isEmpty)
          pendingAddress = Some(requested)
          acceptedReads :+= requested
        }
        cycles += 1
      }
      assert(cycles < 2000000)
      assert(sawTreeEnd && treeBeats == 299)
      assert(sawBitEnd && bitBeats == 1341)
      assert(acceptedReads == (0 until 256).toVector)

      dut.io.denseIn.valid.poke(false.B)
      dut.io.release.bits.poke(frameId.U)
      dut.io.release.valid.poke(true.B)
      while (!dut.io.release.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.busy.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject a non-256-sample HPEZ descriptor before any read" in {
    test(new HpezFp32EntropyArtifactScheduler16x16)
      .withAnnotations(annotations) { dut =>
      initialize(dut)
      dut.clock.step()
      dut.io.descriptor.bits.frameId.poke(1.U)
      dut.io.descriptor.bits.denseCount.poke(255.U)
      dut.io.descriptor.bits.sideCount.poke(0.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.denseRead.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
