/*
 * ReMoZ | characterization | Step2IntegerStreamServiceSpec
 *
 * - Measure eight exact reciprocal services.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.coding.{
  Uleb128Decoder,
  Uleb128Encoder,
  ZigZagDecoder,
  ZigZagEncoder
}
import modularhwcomp.prediction.{
  DeltaDecoder,
  DeltaEncoder,
  UnitDelayPredictionErrorDecoder,
  UnitDelayPredictionErrorEncoder
}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact always-ready services for the reciprocal scalar integer primitives. */
class Step2IntegerStreamServiceSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Step-2 integer stream service characterization"

  private final case class Result(
      sourceType: String,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      serviceRateClass: String,
      workload: String)

  private val Items = 64

  it should "measure eight exact reciprocal services" in {
    val results = ArrayBuffer.empty[Result]

    test(new DeltaEncoder(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.samples(0).poke((100 + sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect((if (received == 0) 100 else 1).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("DeltaEncoder", cycles, first, Items, Items,
        "registered-one-sample-per-cycle-service",
        "64 ascending SInt32 samples; exact first absolute plus unit deltas")
    }

    test(new DeltaDecoder(32)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.codes(0).poke((if (sent == 0) 100 else 1).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.samples(0).expect((100 + received).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("DeltaDecoder", cycles, first, Items, Items,
        "combinational-one-sample-per-cycle-service",
        "64 exact SInt33 deltas reconstructed to ascending SInt32 samples")
    }

    test(new UnitDelayPredictionErrorEncoder(16, signedData = false)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.samples(0).poke((200 + sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect((if (received == 0) 200 else 1).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("UnitDelayPredictionErrorEncoder", cycles, first,
        Items, Items, "registered-one-sample-per-cycle-service",
        "64 ascending UInt16 samples; exact first reference plus unit errors")
    }

    test(new UnitDelayPredictionErrorDecoder(16, signedData = false)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.codes(0).poke((if (sent == 0) 200 else 1).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.samples(0).expect((200 + received).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("UnitDelayPredictionErrorDecoder", cycles, first,
        Items, Items, "combinational-one-sample-per-cycle-service",
        "64 exact UInt17 errors reconstructed to ascending UInt16 samples")
    }

    test(new ZigZagEncoder(33)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 200) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.codes(0).poke(sent.U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect((received * 2).U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("ZigZagEncoder", cycles, first, Items, Items,
        "combinational-one-code-per-cycle-service",
        "64 nonnegative SInt33 codes mapped to exact even unsigned codes")
    }

    test(new ZigZagDecoder(33)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 200) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.codes(0).poke((sent * 2).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect(received.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("ZigZagDecoder", cycles, first, Items, Items,
        "combinational-one-code-per-cycle-service",
        "64 even unsigned codes restored to exact nonnegative SInt33 codes")
    }

    test(new Uleb128Encoder(33)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.codes(0).poke(sent.U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.data.expect(received.U)
          received += 1
        }
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Uleb128Encoder", cycles, first, Items, Items,
        "one-byte-small-code-serialized-service",
        "64 UInt33 values below 128 encoded to one exact byte each")
    }

    test(new Uleb128Decoder(33)) { dut =>
      dut.io.out.ready.poke(true.B)
      var sent = 0; var received = 0; var cycles = 0; var first = 0
      while (received < Items && cycles < 300) {
        dut.io.in.valid.poke((sent < Items).B)
        if (sent < Items) {
          dut.io.in.bits.data.poke(sent.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == Items - 1).B)
        }
        val inFire = sent < Items && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          if (first == 0) first = cycles + 1
          dut.io.out.bits.codes(0).expect(received.U)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step(); cycles += 1
        if (inFire) sent += 1
      }
      assert(sent == Items && received == Items)
      results += Result("Uleb128Decoder", cycles, first, Items, Items,
        "one-byte-small-code-deserialized-service",
        "64 canonical one-byte ULEB values decoded to exact UInt33 codes")
    }

    assert(results.size == 8)
    val header = Seq("case_name", "source_type", "work_items",
      "total_cycles", "first_output_cycles", "input_span_cycles",
      "output_span_cycles", "service_rate_class", "workload",
      "work_items_per_cycle").mkString(",")
    val lines = results.map { result =>
      Seq("integer_stream_" + result.sourceType.toLowerCase + "_step2",
        result.sourceType, Items, result.totalCycles, result.firstOutputCycles,
        result.inputSpanCycles, result.outputSpanCycles,
        result.serviceRateClass, result.workload,
        f"${Items.toDouble / result.totalCycles}%.12f").mkString(",")
    }
    val root = Paths.get(System.getProperty("user.dir")).getParent
    val output = root.resolve(
      "evaluation/results/step2_integer_stream_service_20260929")
    Files.createDirectories(output)
    Files.write(output.resolve("cycle_results.csv"),
      (header +: lines).mkString("\n").concat("\n")
        .getBytes(StandardCharsets.UTF_8))
  }
}
