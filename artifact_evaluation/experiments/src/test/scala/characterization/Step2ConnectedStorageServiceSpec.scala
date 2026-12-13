/*
 * ReMoZ | characterization | Step2ConnectedStorageServiceSpec
 *
 * - Measure dense-side and floating-domain connected services.
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.FloatingDomainBlockReplayAddressed
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import modularhwcomp.storage.{
  DenseSideFrameReader,
  DenseSideFrameWriter,
  FloatingDomainBlockArtifactStoreAddressed
}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

private class Step2DenseSideRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new DenseSideFrameConfig(64, frameIdBits = 16, metadataBits = 32)))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(16)))
    val sideIn = Flipped(Decoupled(new DenseSideValue(32)))
    val metadataOut = Decoupled(
      new DenseSideFrameMetadata(64, 64, 16, 32))
    val denseOut = Decoupled(new DenseSideDenseBeat(16))
    val sideOut = Decoupled(new DenseSideValue(32))
    val error = Valid(StreamStatus())
  })
  private val writer = Module(new DenseSideFrameWriter(
    16, 32, 64, 64, frameIdBits = 16, metadataBits = 32))
  private val reader = Module(new DenseSideFrameReader(
    16, 32, 64, 64, frameIdBits = 16, metadataBits = 32))
  writer.io.cfg <> io.cfg
  writer.io.dense <> io.denseIn
  writer.io.side <> io.sideIn
  reader.io.in <> writer.io.out
  io.metadataOut <> reader.io.metadata
  io.denseOut <> reader.io.dense
  io.sideOut <> reader.io.side
  io.error.valid := writer.io.error.valid || reader.io.error.valid
  io.error.bits := Mux(writer.io.error.valid,
    writer.io.error.bits, reader.io.error.bits)
}

private class Step2FloatingDomainRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(64, 32)))
    val out = Decoupled(new BlockSample(32))
    val error = Valid(StreamStatus())
  })
  private val store = Module(new FloatingDomainBlockArtifactStoreAddressed(
    ScalarFormat.binary32, 64, 16, useExplicitBlockRam = true))
  private val replay = Module(new FloatingDomainBlockReplayAddressed(
    ScalarFormat.binary32, 64, 16))
  store.io.in <> io.in
  replay.io.descriptor <> store.io.descriptor
  store.io.denseRead <> replay.io.denseRead
  replay.io.denseIn <> store.io.denseOut
  store.io.sideRead <> replay.io.sideRead
  replay.io.sideIn <> store.io.sideOut
  store.io.rawRead <> replay.io.rawRead
  replay.io.rawIn <> store.io.rawOut
  store.io.release <> replay.io.release
  io.out <> replay.io.out
  io.error.valid := store.io.error.valid || replay.io.error.valid
  io.error.bits := Mux(store.io.error.valid,
    store.io.error.bits, replay.io.error.bits)
}

/** Connected services include the public storage boundary and its inverse. */
class Step2ConnectedStorageServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 connected storage service characterization"

  private final case class Result(
      caseName: String,
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String
  )

  it should "measure dense-side and floating-domain connected services" in {
    val results = ArrayBuffer.empty[Result]

    test(new Step2DenseSideRoundTripHarness) { dut =>
      dut.io.metadataOut.ready.poke(true.B)
      dut.io.denseOut.ready.poke(true.B)
      dut.io.sideOut.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(41.U)
      dut.io.cfg.bits.denseCount.poke(64.U)
      dut.io.cfg.bits.metadata.poke("h12345678".U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var denseSent = 0
      var sideSent = 0
      var denseReceived = 0
      var sideReceived = 0
      var metadataReceived = false
      var cycles = 0
      var firstOutput = 0
      while ((!metadataReceived || denseReceived < 64 ||
          sideReceived < 8) && cycles < 300) {
        dut.io.denseIn.valid.poke((denseSent < 64).B)
        if (denseSent < 64) {
          dut.io.denseIn.bits.data.poke((denseSent + 1).U)
          dut.io.denseIn.bits.needsSide.poke((denseSent % 8 == 0).B)
          dut.io.denseIn.bits.frameStart.poke((denseSent == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((denseSent == 63).B)
        }
        dut.io.sideIn.valid.poke((sideSent < 8).B)
        if (sideSent < 8) dut.io.sideIn.bits.data.poke((0x1000 + sideSent).U)
        val denseInFire = denseSent < 64 && dut.io.denseIn.ready.peekBoolean()
        val sideInFire = sideSent < 8 && dut.io.sideIn.ready.peekBoolean()
        val metadataFire = dut.io.metadataOut.valid.peekBoolean()
        val denseOutFire = dut.io.denseOut.valid.peekBoolean()
        val sideOutFire = dut.io.sideOut.valid.peekBoolean()
        if ((metadataFire || denseOutFire || sideOutFire) && firstOutput == 0)
          firstOutput = cycles + 1
        if (metadataFire) {
          dut.io.metadataOut.bits.frameId.expect(41.U)
          dut.io.metadataOut.bits.denseCount.expect(64.U)
          dut.io.metadataOut.bits.sideCount.expect(8.U)
        }
        if (denseOutFire) {
          dut.io.denseOut.bits.data.expect((denseReceived + 1).U)
          dut.io.denseOut.bits.needsSide.expect((denseReceived % 8 == 0).B)
        }
        if (sideOutFire)
          dut.io.sideOut.bits.data.expect((0x1000 + sideReceived).U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
        if (denseInFire) denseSent += 1
        if (sideInFire) sideSent += 1
        if (metadataFire) metadataReceived = true
        if (denseOutFire) denseReceived += 1
        if (sideOutFire) sideReceived += 1
      }
      assert(denseSent == 64 && sideSent == 8 && metadataReceived)
      assert(denseReceived == 64 && sideReceived == 8)
      for (sourceType <- Seq("DenseSideFrameWriter", "DenseSideFrameReader"))
        results += Result("dense_side_connected_u16x64_step2_" + sourceType,
          sourceType, 64, cycles, firstOutput, 64, 64,
          "connected-collect-record-replay-service",
          "one 64-item dense frame with eight ordered UInt32 side values")
    }

    test(new Step2FloatingDomainRoundTripHarness)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val values = Vector.tabulate(64)(
        index => BigInt("3f800000", 16) + index)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.tag.frameId.poke(42.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(64.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      for (index <- 0 until 64) dut.io.in.bits.samples(index).poke(values(index).U)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var received = 0
      var cycles = 1
      var firstOutput = 0
      while (received < 64 && cycles < 2000) {
        if (dut.io.out.valid.peekBoolean()) {
          if (firstOutput == 0) firstOutput = cycles + 1
          dut.io.out.bits.sample.expect(values(received).U)
          dut.io.out.bits.frameId.expect(42.U)
          dut.io.out.bits.blockIndex.expect(0.U)
          dut.io.out.bits.blockStart.expect((received == 0).B)
          dut.io.out.bits.blockEnd.expect((received == 63).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(received == 64)
      for (sourceType <- Seq(
        "FloatingDomainBlockArtifactStoreAddressed",
        "FloatingDomainBlockReplayAddressed"))
        results += Result("floating_domain_connected_binary32x64_step2_" + sourceType,
          sourceType, 64, cycles, firstOutput, 1, 64,
          "connected-classify-store-addressed-replay-service",
          "one finite-normal binary32x64 block through explicit-BRAM store and replay")
    }

    assert(results.size == 4)
    val header = Seq(
      "case_name", "source_type", "work_items", "total_cycles",
      "first_output_cycles", "input_span_cycles", "output_span_cycles",
      "service_rate_class", "workload", "work_items_per_cycle"
    ).mkString(",")
    val lines = results.map { result =>
      Seq(
        result.caseName, result.sourceType, result.workItems,
        result.totalCycles, result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f"
      ).mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_connected_storage_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
