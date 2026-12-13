/*
 * ReMoZ | characterization | PublicModuleParameterScalingSpec
 *
 * - Cover BytePacker width two.
 * - Cover BytePacker width eight.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.BytePacker
import modularhwcomp.blocking.BlockScheduler
import modularhwcomp.coding.{RiceUnaryQuotientDecoder, RiceUnaryQuotientEncoder}
import modularhwcomp.infrastructure.AddressedByteStore
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeSampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Endpoint functional and no-stall cycle evidence for the bounded public
  * parameter-scaling study.  The selected middle points remain in the frozen
  * P5/category evidence; this suite adds only low/high elaboration endpoints.
  */
class PublicModuleParameterScalingSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "public reusable-module parameter endpoints"

  private def enabled(): Unit = assume(
    sys.env.get("RUN_PUBLIC_PARAMETER_SCALING").contains("1"),
    "run through the public parameter-scaling evidence script")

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
      "PUBLIC_SCALING_CYCLE_RESULT" +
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

  private def measureBytePacker(outBytes: Int): Unit = {
    test(new BytePacker(outBytes)) { dut =>
      val count = 4 * outBytes
      val outputCount = count / outBytes
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < outputCount && cycle < 2000) {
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
          val base = received * outBytes
          val expected = (0 until outBytes).foldLeft(BigInt(0)) {
            case (packed, lane) =>
              packed | (BigInt((base + lane) & 0xff) << (8 * lane))
          }
          dut.io.out.bits.data.expect(expected.U)
          dut.io.out.bits.nBytes.expect(outBytes.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == outputCount - 1).B)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(sent == count && received == outputCount)
      emit(s"byte_packer_$outBytes", count, lastOut - firstIn + 1,
        firstOut - firstIn + 1, lastIn - firstIn + 1,
        lastOut - firstOut + 1, count, "buffered-group-service",
        s"$count scalar bytes; $outBytes-byte outputs; continuous offers; output always ready")
    }
  }

  private def measureBlockScheduler(maxBlockSize: Int): Unit = {
    test(new BlockScheduler(sampleBits = 16, maxBlockSize = maxBlockSize)) { dut =>
      val count = maxBlockSize
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(11.U)
      dut.io.cfg.bits.blockSize.poke(maxBlockSize.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count && cycle < maxBlockSize * 4 + 100) {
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
          dut.io.out.bits.blockIndex.expect((received / maxBlockSize).U)
          dut.io.out.bits.blockStart.expect((received % maxBlockSize == 0).B)
          dut.io.out.bits.blockEnd.expect(
            (received == maxBlockSize - 1 || received == count - 1).B)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(sent == count && received == count)
      emit(s"block_scheduler_u16_b$maxBlockSize", count,
        lastOut - firstIn + 1, firstOut - firstIn + 1,
        lastIn - firstIn + 1, lastOut - firstOut + 1, count,
        "fixed-ii-one-stream-service",
        s"one $maxBlockSize-sample frame; runtime block=$maxBlockSize; continuous offers")
    }
  }

  private def measureAddressedByteStore(depth: Int): Unit = {
    test(new AddressedByteStore(depth, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        val addresses = (0 until 15).toVector :+ (depth - 1)
        dut.io.readEnable.poke(false.B)
        dut.io.readAddress.poke(0.U)
        dut.io.writeEnable.poke(true.B)
        addresses.zipWithIndex.foreach { case (address, index) =>
          dut.io.writeAddress.poke(address.U)
          dut.io.writeData.poke((index + 0x50).U)
          dut.clock.step()
        }
        dut.io.writeEnable.poke(false.B)
        var sent, received, cycle = 0
        var firstIn, lastIn, firstOut, lastOut = -1
        while (received < addresses.size && cycle < 1000) {
          val offer = sent < addresses.size
          dut.io.readEnable.poke(offer.B)
          if (offer) dut.io.readAddress.poke(addresses(sent).U)
          val outFire = dut.io.readValid.peekBoolean()
          if (offer) {
            if (firstIn < 0) firstIn = cycle + 1
            lastIn = cycle + 1
          }
          if (outFire) {
            dut.io.readData.expect((received + 0x50).U)
            if (firstOut < 0) firstOut = cycle + 1
            lastOut = cycle + 1
          }
          dut.clock.step()
          cycle += 1
          if (offer) sent += 1
          if (outFire) received += 1
        }
        assert(sent == addresses.size && received == addresses.size)
        emit(s"addressed_byte_store_bram_$depth", addresses.size,
          lastOut - firstIn + 1, firstOut - firstIn + 1,
          lastIn - firstIn + 1, lastOut - firstOut + 1, addresses.size,
          "fixed-ii-one-synchronous-read-service",
          s"${addresses.size} reads including address ${depth - 1}; continuous requests")
      }
  }

  private def measureRice(maxCodes: Int): Unit = {
    val values = Vector.tabulate(maxCodes)(_ % 4)
    var encoded = Vector.empty[(Boolean, Boolean, Boolean)]
    test(new RiceUnaryQuotientEncoder(16, maxCodes, 13)) { dut =>
      dut.io.cfg.bits.frameId.poke(13.U)
      dut.io.cfg.bits.codeCount.poke(maxCodes.U)
      dut.io.cfg.bits.k.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val observed = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
      var sent, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      var done = false
      while (!done && cycle < maxCodes * 10 + 100) {
        val offer = sent < values.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.codes(0).poke(values(sent).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        }
        val inFire = offer && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        val infoFire = dut.io.info.valid.peekBoolean()
        if (inFire) {
          if (firstIn < 0) firstIn = cycle + 1
          lastIn = cycle + 1
        }
        if (outFire) {
          observed += ((
            dut.io.out.bits.bit.peekBoolean(),
            dut.io.out.bits.frameStart.peekBoolean(),
            dut.io.out.bits.frameEnd.peekBoolean()))
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step()
        cycle += 1
        if (inFire) sent += 1
        if (infoFire) done = true
      }
      val expectedBits = values.map(_ + 1).sum
      assert(done && sent == values.size && observed.size == expectedBits)
      assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == observed.size - 1)
      })
      encoded = observed.toVector
      emit(s"rice_unary_encoder_u16_c${maxCodes}_k13", maxCodes, cycle,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1,
        expectedBits, "data-dependent-bit-serial-frame-service",
        s"$maxCodes quotients repeating 0..3; runtime k=3; outputs always ready")
    }

    test(new RiceUnaryQuotientDecoder(16, maxCodes, 13)) { dut =>
      dut.io.cfg.bits.frameId.poke(13.U)
      dut.io.cfg.bits.codeCount.poke(maxCodes.U)
      dut.io.cfg.bits.k.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent, received, cycles = 0
      while (received < values.size && cycles < encoded.size * 3 + 100) {
        val offer = sent < encoded.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          val (bit, start, end) = encoded(sent)
          dut.io.in.bits.bit.poke(bit.B)
          dut.io.in.bits.frameStart.poke(start.B)
          dut.io.in.bits.frameEnd.poke(end.B)
        }
        val inFire = offer && dut.io.in.ready.peekBoolean()
        val outFire = dut.io.out.valid.peekBoolean()
        if (outFire) {
          dut.io.out.bits.codes(0).expect(values(received).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == values.size - 1).B)
        }
        dut.clock.step()
        cycles += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(sent == encoded.size && received == values.size)
    }
  }

  it should "cover BytePacker width two" in {
    enabled(); measureBytePacker(2)
  }

  it should "cover BytePacker width eight" in {
    enabled(); measureBytePacker(8)
  }

  it should "cover BlockScheduler capacity 16" in {
    enabled(); measureBlockScheduler(16)
  }

  it should "cover BlockScheduler capacity 256" in {
    enabled(); measureBlockScheduler(256)
  }

  it should "cover AddressedByteStore depth 1024" in {
    enabled(); measureAddressedByteStore(1024)
  }

  it should "cover AddressedByteStore depth 16384" in {
    enabled(); measureAddressedByteStore(16384)
  }

  it should "cover Rice unary capacity 15 with its reciprocal" in {
    enabled(); measureRice(15)
  }

  it should "cover Rice unary capacity 255 with its reciprocal" in {
    enabled(); measureRice(255)
  }
}

/** Test-scope emitters keep scaling wrappers outside the public source catalog. */
object EmitPublicModuleParameterScaling extends App {
  private def emit(gen: => RawModule, target: String): Unit =
    (new chisel3.stage.ChiselStage).emitVerilog(
      gen, Array("--target-dir", s"build/public_parameter_scaling/$target"))

  emit(new BytePacker(2), "byte_packer_2")
  emit(new BytePacker(8), "byte_packer_8")
  emit(new BlockScheduler(16, 16), "block_scheduler_u16_b16")
  emit(new BlockScheduler(16, 256), "block_scheduler_u16_b256")
  emit(new AddressedByteStore(1024, useBlockRam = true),
    "addressed_byte_store_bram_1024")
  emit(new AddressedByteStore(16384, useBlockRam = true),
    "addressed_byte_store_bram_16384")
  emit(new RiceUnaryQuotientEncoder(16, 15, 13),
    "rice_unary_encoder_u16_c15_k13")
  emit(new RiceUnaryQuotientEncoder(16, 255, 13),
    "rice_unary_encoder_u16_c255_k13")
}
