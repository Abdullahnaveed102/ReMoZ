/*
 * ReMoZ | characterization | Step2AddressedArtifactStorageServiceSpec
 *
 * - Measure three exact addressed storage lifecycles.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.storage.{DenseSideFrameReaderAddressed, MappedBlockArtifactStoreAddressed, RawBlockArtifactStoreAddressed}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Direct load/read/release service measurements for addressed artifact owners. */
class Step2AddressedArtifactStorageServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 addressed artifact storage service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  it should "measure three exact addressed storage lifecycles" in {
    val results = ArrayBuffer.empty[Result]

    test(new DenseSideFrameReaderAddressed(
      denseBits = 7, sideBits = 16, maxDenseItems = 64,
      maxSideItems = 64, frameIdBits = 16, metadataBits = 32,
      sideSentinel = Some(0), useExplicitBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--build-jobs", "1")))) { dut =>
      val sidePositions = (0 until 64).filter(_ % 8 == 0).toSet
      dut.io.metadata.ready.poke(true.B)
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(21.U)
      dut.io.in.bits.denseCount.poke(64.U)
      dut.io.in.bits.sideCount.poke(8.U)
      dut.io.in.bits.metadata.poke("h12345678".U)
      for (index <- 0 until 64) {
        dut.io.in.bits.denseData(index).poke(
          (if (sidePositions(index)) 0 else index + 1).U)
        dut.io.in.bits.denseNeedsSide(index).poke(sidePositions(index).B)
        dut.io.in.bits.sideData(index).poke(
          (if (index < 8) 0x1000 + index else 0).U)
      }
      dut.io.in.valid.poke(true.B)
      var cycles = 0; var inputAccepted = false; var metadataSeen = false
      var denseSeen = 0; var sideSeen = 0; var first = 0
      while ((!inputAccepted || !metadataSeen || denseSeen < 64 || sideSeen < 8) &&
          cycles < 1024) {
        val inFire = dut.io.in.ready.peekBoolean()
        if (dut.io.metadata.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.metadata.bits.denseCount.expect(64.U)
          dut.io.metadata.bits.sideCount.expect(8.U)
          metadataSeen = true
        }
        if (dut.io.dense.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.dense.bits.data.expect(
            (if (sidePositions(denseSeen)) 0 else denseSeen + 1).U)
          dut.io.dense.bits.needsSide.expect(sidePositions(denseSeen).B)
          denseSeen += 1
        }
        if (dut.io.side.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.side.bits.data.expect((0x1000 + sideSeen).U)
          sideSeen += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) { inputAccepted = true; dut.io.in.valid.poke(false.B) }
      }
      assert(inputAccepted && metadataSeen && denseSeen == 64 && sideSeen == 8)
      results += Result("DenseSideFrameReaderAddressed", 64, cycles, first,
        129, 64, "validate-capture-addressed-dual-replay-service",
        "one exact 64-item dense frame with eight side values")
    }

    test(new MappedBlockArtifactStoreAddressed(sampleBits = 16, maxCodes = 63)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.read.valid.poke(false.B)
      dut.io.readOut.ready.poke(true.B)
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.blockIndex.poke(0.U)
      dut.io.cfg.bits.itemCount.poke(64.U)
      dut.io.cfg.bits.lastBlock.poke(true.B)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1
      dut.io.cfg.valid.poke(false.B)
      for (index <- 0 until 64) {
        dut.io.in.bits.codes(0).poke((0x2000 + index).U)
        dut.io.in.bits.nCodes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step(); cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.reference.expect(0x2000.U)
      dut.clock.step(); cycles += 1

      var requested = 0; var received = 0; var first = 0
      while (received < 63 && cycles < 1024) {
        dut.io.read.valid.poke((requested < 63).B)
        if (requested < 63) {
          dut.io.read.bits.tag.frameId.poke(31.U)
          dut.io.read.bits.tag.blockIndex.poke(0.U)
          dut.io.read.bits.tag.itemCount.poke(64.U)
          dut.io.read.bits.tag.lastBlock.poke(true.B)
          dut.io.read.bits.position.poke(requested.U)
        }
        val requestFire = requested < 63 && dut.io.read.ready.peekBoolean()
        if (dut.io.readOut.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.readOut.bits.position.expect(received.U)
          dut.io.readOut.bits.mappedValue.expect((0x2001 + received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (requestFire) requested += 1
      }
      dut.io.read.valid.poke(false.B)
      assert(requested == 63 && received == 63)
      dut.io.release.bits.tag.frameId.poke(31.U)
      dut.io.release.bits.tag.blockIndex.poke(0.U)
      dut.io.release.bits.tag.itemCount.poke(64.U)
      dut.io.release.bits.tag.lastBlock.poke(true.B)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step(); cycles += 1
      dut.io.release.valid.poke(false.B)
      results += Result("MappedBlockArtifactStoreAddressed", 64, cycles, first,
        66, 63, "capture-publish-addressed-read-release-service",
        "one UInt16 reference plus 63 mapped values with full replay")
    }

    test(new RawBlockArtifactStoreAddressed(
      scalarFormat = ScalarFormat.binary32, maxBlockSize = 64)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.read.valid.poke(false.B)
      dut.io.readOut.ready.poke(true.B)
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.blockIndex.poke(0.U)
      dut.io.cfg.bits.itemCount.poke(64.U)
      dut.io.cfg.bits.lastBlock.poke(true.B)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); var cycles = 1
      dut.io.cfg.valid.poke(false.B)
      for (index <- 0 until 64) {
        dut.io.in.bits.samples(0).poke((BigInt("3f800000", 16) + index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 63).B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step(); cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.valid.expect(true.B)
      dut.clock.step(); cycles += 1

      var requested = 0; var received = 0; var first = 0
      while (received < 64 && cycles < 1024) {
        dut.io.read.valid.poke((requested < 64).B)
        if (requested < 64) {
          dut.io.read.bits.tag.frameId.poke(41.U)
          dut.io.read.bits.tag.blockIndex.poke(0.U)
          dut.io.read.bits.tag.itemCount.poke(64.U)
          dut.io.read.bits.tag.lastBlock.poke(true.B)
          dut.io.read.bits.position.poke(requested.U)
        }
        val requestFire = requested < 64 && dut.io.read.ready.peekBoolean()
        if (dut.io.readOut.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.readOut.bits.position.expect(received.U)
          dut.io.readOut.bits.storedBits.expect(
            (BigInt("3f800000", 16) + received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (requestFire) requested += 1
      }
      dut.io.read.valid.poke(false.B)
      assert(requested == 64 && received == 64)
      dut.io.release.bits.tag.frameId.poke(41.U)
      dut.io.release.bits.tag.blockIndex.poke(0.U)
      dut.io.release.bits.tag.itemCount.poke(64.U)
      dut.io.release.bits.tag.lastBlock.poke(true.B)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step(); cycles += 1
      dut.io.release.valid.poke(false.B)
      results += Result("RawBlockArtifactStoreAddressed", 64, cycles, first,
        66, 64, "capture-publish-addressed-read-release-service",
        "one exact binary32-pattern block with full addressed replay")
    }

    assert(results.size == 3)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("addressed_storage_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_addressed_artifact_storage_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
