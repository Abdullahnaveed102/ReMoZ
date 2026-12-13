/*
 * ReMoZ | characterization | Step2FrameStorageServiceSpec
 *
 * - Measure three exact frame storage and replay services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.blocking.FramedStaticPermutation
import modularhwcomp.coding.DenseSideAddressedSymbolReplay
import modularhwcomp.storage.FramedAddressedScratchpad
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact full-transaction services for reusable frame storage and replay. */
class Step2FrameStorageServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 frame storage service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  it should "measure three exact frame storage and replay services" in {
    val results = ArrayBuffer.empty[Result]

    val permutation = Vector.tabulate(64)(index => (index * 17) % 64)
    test(new FramedStaticPermutation(64, 32, permutation)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < 64 && cycles < 256) {
        dut.io.in.valid.poke((sent < 64).B)
        if (sent < 64) {
          dut.io.in.bits.samples(0).poke((0x1000 + sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 63).B)
        }
        val inFire = sent < 64 && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.samples(0).expect((0x1000 + permutation(received)).U)
          dut.io.out.bits.nSamples.expect(1.U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == 64 && received == 64)
      results += Result("FramedStaticPermutation", 64, cycles, first,
        64, 64, "capture-then-static-permutation-service",
        "one exact 64-sample binary32-pattern frame permuted by a coprime schedule")
    }

    test(new DenseSideAddressedSymbolReplay(
      symbolBits = 16, sideBits = 32, maxFrameItems = 256,
      maxSideItems = 256, frameIdBits = 16, metadataBits = 256,
      sideSentinel = Some(0))) { dut =>
      val values = Vector.tabulate(64)(index =>
        if (index % 4 == 0) 0 else index + 1)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.descriptor.bits.frameId.poke(33.U)
      dut.io.descriptor.bits.denseCount.poke(values.size.U)
      dut.io.descriptor.bits.sideCount.poke(values.count(_ == 0).U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step(); dut.io.descriptor.valid.poke(false.B)
      var pending = Option.empty[Int]
      var received = 0; var cycles = 1; var first = 0
      while (received < values.size && cycles < 512) {
        dut.io.denseIn.valid.poke(pending.nonEmpty.B)
        pending.foreach { address =>
          dut.io.denseIn.bits.data.poke(values(address).U)
          dut.io.denseIn.bits.needsSide.poke((values(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((address == values.size - 1).B)
        }
        val readFire = dut.io.denseRead.valid.peekBoolean()
        val requested = if (readFire)
          Some(dut.io.denseRead.bits.peek().litValue.toInt) else None
        val responseFire = pending.nonEmpty && dut.io.denseIn.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.symbol.expect(values(received).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == values.size - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (responseFire) pending = None
        if (readFire) pending = requested
      }
      assert(received == values.size && pending.isEmpty)
      results += Result("DenseSideAddressedSymbolReplay", values.size,
        cycles, first, 1 + values.size, values.size,
        "single-outstanding-addressed-symbol-replay-service",
        "one retained 64-symbol frame replayed through addressed dense responses")
    }

    test(new FramedAddressedScratchpad(
      capacity = 256, dataWidth = 32, useExplicitBlockRam = true))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--build-jobs", "1")))) { dut =>
      dut.io.readResponse.ready.poke(true.B)
      dut.io.readRequest.valid.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.bits.poke(44.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var cycles = 1
      for (index <- 0 until 256) {
        dut.io.load.valid.poke(true.B)
        dut.io.load.bits.samples(0).poke((index * 17).U)
        dut.io.load.bits.nSamples.poke(1.U)
        dut.io.load.bits.frameStart.poke((index == 0).B)
        dut.io.load.bits.frameEnd.poke((index == 255).B)
        dut.io.load.ready.expect(true.B)
        dut.clock.step(); cycles += 1
      }
      dut.io.load.valid.poke(false.B)
      dut.io.active.expect(true.B)

      var requested = 0; var received = 0; var first = 0
      while (received < 64 && cycles < 1024) {
        dut.io.readRequest.valid.poke((requested < 64).B)
        if (requested < 64) dut.io.readRequest.bits.poke((requested * 3).U)
        val requestFire = requested < 64 && dut.io.readRequest.ready.peekBoolean()
        if (dut.io.readResponse.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.readResponse.bits.expect((received * 3 * 17).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (requestFire) requested += 1
      }
      assert(requested == 64 && received == 64)
      dut.io.readRequest.valid.poke(false.B)
      dut.io.release.bits.poke(44.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step(); cycles += 1
      dut.io.release.valid.poke(false.B)
      dut.io.active.expect(false.B)
      results += Result("FramedAddressedScratchpad", 256, cycles, first,
        1 + 256 + 64, 64,
        "preload-addressed-read-release-blockram-service",
        "one 256-word frame preload plus 64 exact synchronous reads and release")
    }

    assert(results.size == 3)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("frame_storage_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_frame_storage_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
