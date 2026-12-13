/*
 * ReMoZ | characterization | Step2ControlFlowServiceSpec
 *
 * - Measure nine exact public control and flow services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.adapters.DecoupledFork2
import modularhwcomp.blocking._
import modularhwcomp.coding._
import modularhwcomp.families.hpez.HpezFp32Q2Schedule16x16
import modularhwcomp.families.mgard.MgardFp32HierarchyProfile64
import modularhwcomp.formats.CountedByteSectionSplitter
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Deterministic service traces for reusable control and stream-flow types. */
class Step2ControlFlowServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 control and stream-flow service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  private val Items = 64

  private def pokeAtom(
      atom: DenseSideAtom,
      index: Int,
      side: Boolean): Unit = {
    atom.denseData.poke((index & 0x7f).U)
    atom.needsSide.poke(side.B)
    atom.sideData.poke((if (side) 1000 + index else 0).U)
    atom.frameStart.poke((index == 0).B)
    atom.frameEnd.poke((index == Items - 1).B)
  }

  it should "measure nine exact public control and flow services" in {
    val results = ArrayBuffer.empty[Result]

    test(new DecoupledFork2(new DenseSideAtom(7, 16))) { dut =>
      dut.io.first.ready.poke(true.B)
      dut.io.second.ready.poke(true.B)
      var sent = 0; var firstSeen = 0; var secondSeen = 0
      var cycles = 0; var first = 0
      while ((firstSeen < Items || secondSeen < Items) && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) pokeAtom(dut.io.in.bits, sent, sent % 3 == 0)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.first.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.first.bits.denseData.expect((firstSeen & 0x7f).U)
          firstSeen += 1
        }
        if (dut.io.second.valid.peekBoolean()) {
          dut.io.second.bits.denseData.expect((secondSeen & 0x7f).U)
          secondSeen += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && firstSeen == Items && secondSeen == Items)
      results += Result("DecoupledFork2", Items, cycles, first,
        Items, Items * 2, "atomic-two-sink-fork-service",
        "64 dense-side records delivered exactly once to two always-ready sinks")
    }

    test(new ElasticBuffer(UInt(256.W), entries = 2, isolateReady = true)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) dut.io.in.bits.poke((BigInt(1) << (sent % 255)).U)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.expect((BigInt(1) << (received % 255)).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("ElasticBuffer", Items, cycles, first,
        Items, Items, "two-entry-ready-isolated-buffer-service",
        "64 256-bit records through a two-entry ready-isolated elastic buffer")
    }

    test(new DenseSideSplitter(7, 16)) { dut =>
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)
      var sent = 0; var denseSeen = 0; var sideSeen = 0
      var cycles = 0; var first = 0
      val expectedSides = (0 until Items).filter(_ % 3 == 0).toVector
      while ((denseSeen < Items || sideSeen < expectedSides.size) && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) pokeAtom(dut.io.in.bits, sent, sent % 3 == 0)
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.dense.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.dense.bits.data.expect((denseSeen & 0x7f).U)
          dut.io.dense.bits.needsSide.expect((denseSeen % 3 == 0).B)
          denseSeen += 1
        }
        if (dut.io.side.valid.peekBoolean()) {
          dut.io.side.bits.data.expect((1000 + expectedSides(sideSeen)).U)
          sideSeen += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && denseSeen == Items && sideSeen == expectedSides.size)
      results += Result("DenseSideSplitter", Items, cycles, first,
        Items, Items + expectedSides.size, "atomic-dense-optional-side-split-service",
        "64 dense atoms split with one side value at every third position")
    }

    test(new DenseSideJoiner(7, 16)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        val active = sent < Items
        val needsSide = active && sent % 3 == 0
        dut.io.dense.valid.poke(active.B)
        dut.io.side.valid.poke(needsSide.B)
        if (active) {
          dut.io.dense.bits.data.poke((sent & 0x7f).U)
          dut.io.dense.bits.needsSide.poke(needsSide.B)
          dut.io.dense.bits.frameStart.poke((sent == 0).B)
          dut.io.dense.bits.frameEnd.poke((sent == Items - 1).B)
          dut.io.side.bits.data.poke((1000 + sent).U)
        }
        val inFire = active && dut.io.dense.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.denseData.expect((received & 0x7f).U)
          dut.io.out.bits.needsSide.expect((received % 3 == 0).B)
          dut.io.out.bits.sideData.expect(
            (if (received % 3 == 0) 1000 + received else 0).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("DenseSideJoiner", Items, cycles, first,
        Items, Items, "combinational-dense-optional-side-join-service",
        "64 ordered dense beats rejoined with every third sparse side value")
    }

    test(new SentinelEntropySymbolToDenseSideBeat(16, 0)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          val symbol = if (sent % 7 == 0) 0 else sent + 1
          dut.io.in.bits.symbol.poke(symbol.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val symbol = if (received % 7 == 0) 0 else received + 1
          dut.io.out.bits.data.expect(symbol.U)
          dut.io.out.bits.needsSide.expect((symbol == 0).B)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("SentinelEntropySymbolToDenseSideBeat", Items,
        cycles, first, Items, Items, "one-entry-elastic-sentinel-adapter-service",
        "64 UInt16 entropy symbols with zero mapped to the sparse-side sentinel")
    }

    test(new CountedByteSectionSplitter(3, 1024)) { dut =>
      dut.io.out.foreach(_.ready.poke(true.B))
      dut.io.cfg.bits.frameId.poke(77.U)
      Seq(16, 16, 32).zipWithIndex.foreach { case (count, index) =>
        dut.io.cfg.bits.sectionByteCounts(index).poke(count.U)
      }
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      val lengths = Vector(16, 16, 32)
      while (received < Items && cycles < 256) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.data.poke(sent.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val section = if (received < 16) 0 else if (received < 32) 1 else 2
        if (dut.io.out(section).valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val local = received - lengths.take(section).sum
          dut.io.out(section).bits.data.expect(received.U)
          dut.io.out(section).bits.frameStart.expect((local == 0).B)
          dut.io.out(section).bits.frameEnd.expect((local == lengths(section) - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("CountedByteSectionSplitter", Items, cycles, first,
        Items, Items, "configured-counted-section-split-service",
        "64 scalar bytes routed into exact 16 plus 16 plus 32 byte local frames")
    }

    test(new StaticIndexLevelScheduler(
      MgardFp32HierarchyProfile64.AddressOrder,
      MgardFp32HierarchyProfile64.OwningLevels)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.command.bits.frameId.poke(91.U)
      dut.io.command.bits.reverse.poke(false.B)
      dut.io.command.valid.poke(true.B)
      dut.io.command.ready.expect(true.B)
      dut.clock.step(); dut.io.command.valid.poke(false.B)
      var received = 0; var cycles = 1; var first = 0
      while (received < Items && cycles < 256) {
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.schedulePosition.expect(received.U)
          dut.io.out.bits.address.expect(
            MgardFp32HierarchyProfile64.AddressOrder(received).U)
          dut.io.out.bits.level.expect(
            MgardFp32HierarchyProfile64.OwningLevels(received).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
      }
      assert(received == Items)
      results += Result("StaticIndexLevelScheduler", Items, cycles, first,
        1, Items, "static-index-level-schedule-service",
        "one command emits the exact 64-position MGARD hierarchy schedule")
    }

    val hpezVisits = HpezFp32Q2Schedule16x16.visits
    test(new StaticStencilScheduler(
      hpezVisits, 256, 5, 6, 4)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.command.bits.frameId.poke(92.U)
      dut.io.command.bits.reverse.poke(false.B)
      dut.io.command.valid.poke(true.B)
      dut.io.command.ready.expect(true.B)
      dut.clock.step(); dut.io.command.valid.poke(false.B)
      var received = 0; var cycles = 1; var first = 0
      while (received < hpezVisits.size && cycles < 512) {
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val expected = hpezVisits(received)
          dut.io.out.bits.schedulePosition.expect(received.U)
          dut.io.out.bits.address.expect(expected.address.U)
          dut.io.out.bits.level.expect(expected.level.U)
          dut.io.out.bits.kernelTag.expect(expected.kernelTag.U)
          dut.io.out.bits.operandCount.expect(expected.operandAddresses.size.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
      }
      assert(received == hpezVisits.size)
      results += Result("StaticStencilScheduler", hpezVisits.size, cycles, first,
        1, hpezVisits.size, "static-addressed-stencil-schedule-service",
        "one command emits all 255 exact HPEZ Q2 16x16 stencil visits")
    }

    val GatherItems = 16
    test(new AddressedStencilContextGatherer(
      scheduleLength = 255, addressSpaceSize = 256, levelCount = 5,
      maxOperands = 6, kernelTagBits = 4, dataWidth = 32)) { dut =>
      dut.io.readRequest.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      var pending = Option.empty[Int]
      while (received < GatherItems && cycles < 512) {
        dut.io.in.valid.poke((sent < GatherItems).B)
        if (sent < GatherItems) {
          dut.io.in.bits.frameId.poke(93.U)
          dut.io.in.bits.schedulePosition.poke(sent.U)
          dut.io.in.bits.address.poke((100 + sent).U)
          dut.io.in.bits.level.poke((sent % 5).U)
          dut.io.in.bits.kernelTag.poke((sent % 12).U)
          dut.io.in.bits.operandCount.poke(3.U)
          dut.io.in.bits.operandAddresses(0).poke((sent * 3).U)
          dut.io.in.bits.operandAddresses(1).poke((sent * 3 + 1).U)
          dut.io.in.bits.operandAddresses(2).poke((sent * 3 + 2).U)
          (3 until 6).foreach(index =>
            dut.io.in.bits.operandAddresses(index).poke(0.U))
          dut.io.in.bits.includeDestination.poke(true.B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == GatherItems - 1).B)
        }
        dut.io.readResponse.valid.poke(pending.nonEmpty.B)
        dut.io.readResponse.bits.poke(
          pending.map(address => address * 17 + 3).getOrElse(0).U)

        val inFire = sent < GatherItems && dut.io.in.ready.peekBoolean()
        val requestFire = dut.io.readRequest.valid.peekBoolean()
        val requestedAddress = if (requestFire)
          Some(dut.io.readRequest.bits.peek().litValue.toInt) else None
        val responseFire = pending.nonEmpty && dut.io.readResponse.ready.peekBoolean()
        if (dut.io.out.valid.peekBoolean()) {
          if (first == 0) first = cycles + 1
          val index = received
          dut.io.out.bits.isValid.expect(true.B)
          dut.io.out.bits.address.expect((100 + index).U)
          dut.io.out.bits.destinationBits.expect(((100 + index) * 17 + 3).U)
          (0 until 3).foreach { operand =>
            val address = index * 3 + operand
            dut.io.out.bits.operandBits(operand).expect((address * 17 + 3).U)
          }
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
        if (responseFire) pending = None
        if (requestFire) pending = requestedAddress
      }
      assert(sent == GatherItems && received == GatherItems && pending.isEmpty)
      results += Result("AddressedStencilContextGatherer", GatherItems,
        cycles, first, GatherItems, GatherItems,
        "single-outstanding-addressed-context-gather-service",
        "16 visits each gather one destination and three ordered FP32 words")
    }

    assert(results.size == 9)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("control_flow_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_control_flow_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
