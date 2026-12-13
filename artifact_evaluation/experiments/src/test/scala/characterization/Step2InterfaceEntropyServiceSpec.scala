/*
 * ReMoZ | characterization | Step2InterfaceEntropyServiceSpec
 *
 * - Measure six exact public adapter services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.adapters.{
  ByteUnpacker,
  FramedCodeToSampleAdapter,
  FramedSampleToCodeAdapter
}
import modularhwcomp.coding.{MsbByteToEntropyBit, MsbEntropyBitToByte}
import modularhwcomp.infrastructure.FramePassThrough
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact service traces for simple semantic and byte-stream adapters. */
class Step2InterfaceEntropyServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 interface and entropy-byte service characterization"

  private final case class Result(
      sourceType: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  it should "measure six exact public adapter services" in {
    val results = ArrayBuffer.empty[Result]
    val items = 64

    test(new FramedCodeToSampleAdapter(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < items && cycles < 300) {
        dut.io.in.valid.poke((sent < items).B)
        if (sent < items) {
          dut.io.in.bits.codes(0).poke((0x1000 + sent).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == items - 1).B)
        }
        val inFire = sent < items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.samples(0).expect((0x1000 + received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == items && received == items)
      results += Result("FramedCodeToSampleAdapter", items, cycles, first,
        items, items, "registered-semantic-envelope-service",
        "64 one-lane FP32 bit patterns copied from CodeBeat to SampleBeat")
    }

    test(new FramedSampleToCodeAdapter(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < items && cycles < 300) {
        dut.io.in.valid.poke((sent < items).B)
        if (sent < items) {
          dut.io.in.bits.samples(0).poke((0x2000 + sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == items - 1).B)
        }
        val inFire = sent < items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect((0x2000 + received).U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == items && received == items)
      results += Result("FramedSampleToCodeAdapter", items, cycles, first,
        items, items, "registered-semantic-envelope-service",
        "64 one-lane FP32 bit patterns copied from SampleBeat to CodeBeat")
    }

    test(new FramePassThrough(busBytes = 4, moduleId = 1)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      pokeCommand(dut.io.cfg.bits, frameId = 90, inputItems = 64, sourceItems = 64)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      var resultSeen = false
      while ((!resultSeen || received < 16) && cycles < 200) {
        dut.io.in.valid.poke((sent < 16).B)
        if (sent < 16) {
          dut.io.in.bits.data.poke((0x04030201L + sent).U)
          dut.io.in.bits.nBytes.poke(4.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 15).B)
        }
        val inFire = sent < 16 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect((0x04030201L + received).U)
          received += 1
        }
        val resultFire = dut.io.result.valid.peekBoolean()
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
        resultSeen ||= resultFire
      }
      assert(sent == 16 && received == 16 && resultSeen)
      results += Result("FramePassThrough", 64, cycles, first, 16, 16,
        "four-byte-beat-frame-control-service",
        "one known 64-byte frame on a four-byte bus plus completion result")
    }

    test(new ByteUnpacker(inBytes = 4)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < items && cycles < 300) {
        dut.io.in.valid.poke((sent < 16).B)
        if (sent < 16) {
          val base = sent * 4
          val word = (0 until 4).foldLeft(BigInt(0)) {
            case (acc, lane) => acc | (BigInt(base + lane) << (8 * lane))
          }
          dut.io.in.bits.data.poke(word.U)
          dut.io.in.bits.nBytes.poke(4.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 15).B)
        }
        val inFire = sent < 16 && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(received.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == 16 && received == items)
      results += Result("ByteUnpacker", items, cycles, first, 16, items,
        "four-byte-beat-to-scalar-byte-service",
        "16 full four-byte beats expanded to 64 ordered scalar bytes")
    }

    val bitPattern = Vector.tabulate(items)(index => (index % 3) == 0)
    test(new MsbEntropyBitToByte(4096)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(91.U)
      dut.io.cfg.bits.bitCount.poke(items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent = 0; var bytes = 0; var cycles = 1; var first = 0
      var infoSeen = false
      while ((!infoSeen || bytes < 8) && cycles < 300) {
        dut.io.in.valid.poke((sent < items).B)
        if (sent < items) {
          dut.io.in.bits.bit.poke(bitPattern(sent).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == items - 1).B)
        }
        val inFire = sent < items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          bytes += 1
        }
        infoSeen ||= dut.io.info.valid.peekBoolean()
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == items && bytes == 8 && infoSeen)
      results += Result("MsbEntropyBitToByte", items, cycles, first,
        items, 8, "msb-first-bit-to-byte-service",
        "64 exact entropy bits packed into eight scalar bytes")
    }

    test(new MsbByteToEntropyBit(4096)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(92.U)
      dut.io.cfg.bits.bitCount.poke(items.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val bytes = bitPattern.grouped(8).map { group =>
        group.zipWithIndex.foldLeft(0) {
          case (word, (bit, index)) => word | (if (bit) 1 << (7 - index) else 0)
        }
      }.toVector
      var sent = 0; var received = 0; var cycles = 1; var first = 0
      while (received < items && cycles < 300) {
        dut.io.in.valid.poke((sent < bytes.size).B)
        if (sent < bytes.size) {
          dut.io.in.bits.data.poke(bytes(sent).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == bytes.size - 1).B)
        }
        val inFire = sent < bytes.size && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.bit.expect(bitPattern(received).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == bytes.size && received == items)
      results += Result("MsbByteToEntropyBit", items, cycles, first,
        bytes.size, items, "scalar-byte-to-msb-first-bit-service",
        "eight scalar bytes expanded to 64 exact entropy bits")
    }

    assert(results.size == 6)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("interface_entropy_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, result.workItems, result.totalCycles,
        result.firstOutputCycles, result.inputSpanCycles,
        result.outputSpanCycles, result.serviceRateClass, result.workload,
        f"${result.workItems.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_interface_entropy_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
