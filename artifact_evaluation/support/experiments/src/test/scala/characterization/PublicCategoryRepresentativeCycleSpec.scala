/*
 * ReMoZ | characterization | PublicCategoryRepresentativeCycleSpec
 *
 * - Measure the four-byte BytePacker profile.
 * - Measure the UInt16 block-64 scheduler profile.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.BytePacker
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.BlockScheduler
import modularhwcomp.formats.CountedByteSectionConcatenator
import modularhwcomp.infrastructure.{AddressedByteStore, StoredBitCodecRoundTripController}
import modularhwcomp.protocol.{FrameResult, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Deterministic no-stall workloads for the five category representatives that
  * were added after the P5 reusable-service cycle suite was frozen.
  *
  * These measurements describe only the named workload and exact elaboration.
  * In particular, a workload rate is not promoted to a universal initiation
  * interval for the buffered packer or lifecycle controller.
  */
class PublicCategoryRepresentativeCycleSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the additive public-category representatives"

  private def enabled(): Unit = assume(
    sys.env.get("RUN_PUBLIC_CATEGORY_CYCLES").contains("1"),
    "run through the public-category cycle characterization script")

  private def emit(
      caseName: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      payloadUnits: Int,
      serviceRateClass: String,
      workload: String): Unit = {
    assert(workItems > 0 && totalCycles > 0 && firstOutputCycles > 0)
    println(
      "PUBLIC_CATEGORY_CYCLE_RESULT" +
        s"|case_name=$caseName" +
        s"|work_items=$workItems" +
        s"|total_cycles=$totalCycles" +
        s"|first_output_cycles=$firstOutputCycles" +
        s"|input_span_cycles=$inputSpanCycles" +
        s"|output_span_cycles=$outputSpanCycles" +
        s"|payload_units=$payloadUnits" +
        s"|service_rate_class=$serviceRateClass" +
        s"|workload=$workload")
  }

  it should "measure the four-byte BytePacker profile" in {
    enabled()
    test(new BytePacker(outBytes = 4)) { dut =>
      val count = 16
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count / 4 && cycle < 1000) {
        val offer = sent < count
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          pokeByteBeat(dut.io.in.bits, sent, 1,
            start = sent == 0, end = sent == count - 1)
        }
        val inFire = offer && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (inFire) {
          if (firstIn < 0) firstIn = cycle + 1
          lastIn = cycle + 1
        }
        if (outFire) {
          dut.io.out.bits.nBytes.expect(4.U)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(sent == count && received == count / 4)
      emit("byte_packer_4", count, lastOut - firstIn + 1,
        firstOut - firstIn + 1, lastIn - firstIn + 1,
        lastOut - firstOut + 1, count,
        "buffered-group-service",
        "16 scalar bytes; four-byte outputs; continuous offers; output always ready")
    }
  }

  it should "measure the UInt16 block-64 scheduler profile" in {
    enabled()
    test(new BlockScheduler(sampleBits = 16, maxBlockSize = 64)) { dut =>
      val count = 64
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(5.U)
      dut.io.cfg.bits.blockSize.poke(64.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count && cycle < 1000) {
        val offer = sent < count
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          pokeSampleBeat(dut.io.in.bits, sent,
            start = sent == 0, end = sent == count - 1)
        }
        val inFire = offer && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (inFire) {
          if (firstIn < 0) firstIn = cycle + 1
          lastIn = cycle + 1
        }
        if (outFire) {
          dut.io.out.bits.sample.expect(received.U)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(sent == count && received == count)
      emit("block_scheduler_u16_b64", count, lastOut - firstIn + 1,
        firstOut - firstIn + 1, lastIn - firstIn + 1,
        lastOut - firstOut + 1, count,
        "fixed-ii-one-stream-service",
        "one 64-sample frame; continuous offers; output always ready")
    }
  }

  it should "measure the addressed BRAM read profile" in {
    enabled()
    test(new AddressedByteStore(depth = 4096, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val count = 16
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        dut.io.writeEnable.poke(true.B)
        for (index <- 0 until count) {
          dut.io.writeAddress.poke(index.U)
          dut.io.writeData.poke((index + 0x40).U)
          dut.clock.step()
        }
        dut.io.writeEnable.poke(false.B)
        var sent, received, cycle = 0
        var firstIn, lastIn, firstOut, lastOut = -1
        while (received < count && cycle < 1000) {
          val offer = sent < count
          dut.io.readEnable.poke(offer.B)
          if (offer) dut.io.readAddress.poke(sent.U)
          val outFire = dut.io.readValid.peekBoolean()
          if (offer) {
            if (firstIn < 0) firstIn = cycle + 1
            lastIn = cycle + 1
          }
          if (outFire) {
            dut.io.readData.expect((received + 0x40).U)
            if (firstOut < 0) firstOut = cycle + 1
            lastOut = cycle + 1
          }
          dut.clock.step()
          cycle += 1
          if (offer) sent += 1
          if (outFire) received += 1
        }
        assert(sent == count && received == count)
        emit("addressed_byte_store_bram_4096", count,
          lastOut - firstIn + 1, firstOut - firstIn + 1,
          lastIn - firstIn + 1, lastOut - firstOut + 1, count,
          "fixed-ii-one-synchronous-read-service",
          "16 sequential reads after preload; continuous requests")
      }
  }

  it should "measure one binary16 controller lifecycle" in {
    enabled()
    test(new StoredBitCodecRoundTripController(
      ScalarFormat.binary16, maxFrameBytes = 4096)) { dut =>
      def pokeResult(
          result: FrameResult,
          inputItems: Int,
          outputItems: Int,
          outputBytes: Int): Unit = {
        result.frameId.poke(9.U)
        result.status.poke(StreamStatus.Success)
        result.sourceId.poke(0.U)
        result.inputItems.poke(inputItems.U)
        result.outputItems(0).poke(outputItems.U)
        result.outputBytes(0).poke(outputBytes.U)
        result.blockCount.poke(1.U)
      }

      dut.io.ingressCfg.ready.poke(true.B)
      dut.io.egressCfg.ready.poke(true.B)
      dut.io.compressorCfg.ready.poke(true.B)
      dut.io.decompressorCfg.ready.poke(true.B)
      dut.io.compressorResult.valid.poke(false.B)
      dut.io.decompressorResult.valid.poke(false.B)
      dut.io.ingressError.valid.poke(false.B)
      dut.io.sourceError.valid.poke(false.B)
      dut.io.parserError.valid.poke(false.B)
      dut.io.sinkError.valid.poke(false.B)
      dut.io.sinkDone.valid.poke(false.B)
      dut.io.result.ready.poke(true.B)
      pokeCommand(dut.io.cfg.bits, frameId = 9, inputItems = 16,
        sourceItems = 16, elementBits = 16, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      val firstIn = 1
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.ingressCfg.valid.expect(true.B)
      dut.io.egressCfg.valid.expect(true.B)
      dut.io.compressorCfg.valid.expect(true.B)
      dut.io.decompressorCfg.valid.expect(true.B)
      dut.clock.step()
      dut.io.publicDataEnable.expect(true.B)
      val firstOutput = 3

      pokeResult(dut.io.compressorResult.bits, 32, 25, 25)
      dut.io.compressorResult.valid.poke(true.B)
      dut.clock.step()
      dut.io.compressorResult.valid.poke(false.B)

      pokeResult(dut.io.decompressorResult.bits, 25, 32, 32)
      dut.io.decompressorResult.valid.poke(true.B)
      dut.clock.step()
      dut.io.decompressorResult.valid.poke(false.B)

      dut.io.sinkDone.bits.acceptedSamples.poke(16.U)
      dut.io.sinkDone.valid.poke(true.B)
      dut.clock.step()
      dut.io.sinkDone.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      val resultCycle = 6
      emit("stored_bit_round_trip_controller_binary16", 1,
        resultCycle - firstIn + 1, firstOutput - firstIn + 1,
        1, resultCycle - firstOutput + 1, 16,
        "event-dependent-lifecycle-control",
        "one 16-scalar command; child commands and completions always accepted")
    }
  }

  it should "measure the three-section format concatenator" in {
    enabled()
    test(new CountedByteSectionConcatenator(3, 1024)) { dut =>
      val sections = Vector(Vector(1, 2, 3, 4), Vector(5, 6, 7),
        Vector(8, 9, 10, 11, 12))
      dut.io.in.foreach(_.valid.poke(false.B))
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(7.U)
      sections.zipWithIndex.foreach { case (values, index) =>
        dut.io.cfg.bits.sectionByteCounts(index).poke(values.size.U)
      }
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val positions = Array.fill(3)(0)
      var received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < sections.flatten.size && cycle < 1000) {
        sections.indices.foreach { index =>
          val offer = positions(index) < sections(index).size
          dut.io.in(index).valid.poke(offer.B)
          if (offer) {
            val position = positions(index)
            pokeByteBeat(dut.io.in(index).bits, sections(index)(position), 1,
              start = position == 0, end = position == sections(index).size - 1)
          }
        }
        val fires = sections.indices.map(index =>
          dut.io.in(index).valid.peekBoolean() &&
            dut.io.in(index).ready.peekBoolean())
        val outFire = dut.io.out.valid.peekBoolean()
        if (fires.exists(identity)) {
          if (firstIn < 0) firstIn = cycle + 1
          lastIn = cycle + 1
        }
        if (outFire) {
          dut.io.out.bits.data.expect((received + 1).U)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        fires.zipWithIndex.foreach { case (fire, index) =>
          if (fire) positions(index) += 1
        }
        if (outFire) received += 1
      }
      assert(received == sections.flatten.size)
      emit("counted_byte_section_concatenator_3x1024", received,
        lastOut - firstIn + 1, firstOut - firstIn + 1,
        lastIn - firstIn + 1, lastOut - firstOut + 1, received,
        "fixed-ii-one-selected-section-service",
        "three nonempty sections totaling 12 bytes; continuous offers; output always ready")
    }
  }
}
