/*
 * ReMoZ | characterization | P5ReusableServiceCycleSpec
 *
 * - Measure the scalar binary32 linear quantizer.
 * - Measure the framed binary32 linear quantizer.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding._
import modularhwcomp.formats.predictiveescapehuffman._
import modularhwcomp.prediction.Binary32RationalLinearCombinationRne
import modularhwcomp.quantization._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Gated, no-stall cycle workloads for the eleven P5 reusable service tops.
  *
  * These tests characterize a documented transaction/frame; they do not infer
  * a universal II from routed Fmax.  Every consumer is always ready and every
  * producer offers the next item whenever it can.  The Python runner retains
  * the marker rows and binds them to this exact source hash.
  */
class P5ReusableServiceCycleSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the P5 reusable service scope"

  private def enabled(): Unit = assume(
    sys.env.get("RUN_P5_REUSABLE_SERVICE_CYCLES").contains("1"),
    "run through the P5 reusable-service cycle characterization script")

  private def fp(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def emit(
      caseName: String,
      workItems: Int,
      totalCycles: Int,
      firstOutputCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      payloadUnits: Int,
      workload: String): Unit = {
    assert(workItems > 0 && totalCycles > 0 && firstOutputCycles > 0)
    println(
      "P5_REUSABLE_CYCLE_RESULT" +
        s"|case_name=$caseName" +
        s"|work_items=$workItems" +
        s"|total_cycles=$totalCycles" +
        s"|first_output_cycles=$firstOutputCycles" +
        s"|input_span_cycles=$inputSpanCycles" +
        s"|output_span_cycles=$outputSpanCycles" +
        s"|payload_units=$payloadUnits" +
        s"|workload=$workload")
  }

  it should "measure the scalar binary32 linear quantizer" in {
    enabled()
    test(new Binary32LinearQuantizerRna) { dut =>
      val count = 16
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count && cycle < 10000) {
        val offer = sent < count
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.coefficientBits.poke(fp(sent.toFloat).U)
          dut.io.in.bits.quantumBits.poke(fp(1.0F).U)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) {
          if (firstIn < 0) firstIn = cycle + 1
          lastIn = cycle + 1
        }
        if (outFire) {
          dut.io.out.bits.indexBits.expect(received.U)
          dut.io.out.bits.isValid.expect(true.B)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == count)
      emit("binary32_linear_quantizer_rna", count,
        lastOut - firstIn + 1, firstOut - firstIn + 1,
        lastIn - firstIn + 1, lastOut - firstOut + 1, count,
        "16 finite coefficients; quantum=1; continuous offers; output always ready")
    }
  }

  it should "measure the framed binary32 linear quantizer" in {
    enabled()
    test(new FramedBinary32LinearQuantizerRna(64)) { dut =>
      val count = 64
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.quantumBits.poke(fp(1.0F).U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count && cycle < 30000) {
        val offer = sent < count
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.samples(0).poke(fp(sent.toFloat).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == count - 1).B)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) {
          dut.io.out.bits.codes(0).expect(received.U)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == count)
      emit("framed_binary32_linear_quantizer_rna64", count, lastOut,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, count,
        "one 64-coefficient frame; quantum=1; continuous offers; output always ready")
    }
  }

  it should "measure the six-term rational binary32 service" in {
    enabled()
    test(new Binary32RationalLinearCombinationRne(6)) { dut =>
      val count = 16
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < count && cycle < 50000) {
        val offer = sent < count
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.nTerms.poke(2.U)
          for (i <- 0 until 6) {
            dut.io.in.bits.valueBits(i).poke(0.U)
            dut.io.in.bits.coefficientBits(i).poke(0.U)
          }
          dut.io.in.bits.valueBits(0).poke(fp(2.0F).U)
          dut.io.in.bits.valueBits(1).poke(fp(6.0F).U)
          dut.io.in.bits.coefficientBits(0).poke(fp(1.0F).U)
          dut.io.in.bits.coefficientBits(1).poke(fp(1.0F).U)
          dut.io.in.bits.denominatorBits.poke(fp(2.0F).U)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) {
          dut.io.out.bits.storedBits.expect(fp(4.0F).U)
          dut.io.out.bits.isValid.expect(true.B)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == count)
      emit("binary32_rational_linear_combination6_rne", count,
        lastOut - firstIn + 1, firstOut - firstIn + 1,
        lastIn - firstIn + 1, lastOut - firstOut + 1, count,
        "16 two-term requests computing (2+6)/2; continuous offers; output always ready")
    }
  }

  it should "measure the bounded binary32 tridiagonal solver" in {
    enabled()
    test(new Binary32TridiagonalSolveRne(64)) { dut =>
      val order = 8
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.order.poke(order.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0
      var firstIn, lastIn, firstOut, lastOut = -1
      while (received < order && cycle < 100000) {
        val offer = sent < order
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.rowIndex.poke(sent.U)
          dut.io.in.bits.lowerBits.poke(fp(0.0F).U)
          dut.io.in.bits.diagonalBits.poke(fp(2.0F).U)
          dut.io.in.bits.upperBits.poke(fp(0.0F).U)
          dut.io.in.bits.rhsBits.poke(fp((2 * sent).toFloat).U)
          dut.io.in.bits.last.poke((sent == order - 1).B)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) {
          dut.io.out.bits.rowIndex.expect(received.U)
          dut.io.out.bits.valueBits.expect(fp(received.toFloat).U)
          if (firstOut < 0) firstOut = cycle + 1
          lastOut = cycle + 1
        }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == order)
      emit("binary32_tridiagonal_solve64_rne", order, lastOut, firstOut,
        lastIn - firstIn + 1, lastOut - firstOut + 1, order,
        "one order-8 diagonal system within maxOrder=64; continuous offers; output always ready")
    }
  }

  it should "measure the Rice unary quotient encoder" in {
    enabled()
    test(new RiceUnaryQuotientEncoder(16, 63, 13)) { dut =>
      val values = Vector.tabulate(63)(_ % 4)
      dut.io.cfg.bits.frameId.poke(1.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, bits, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      var done = false
      while (!done && cycle < 20000) {
        val offer = sent < values.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.codes(0).poke(values(sent).U); dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        val infoFire = dut.io.info.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) bits += 1
        if (infoFire) done = true
      }
      assert(done && bits == values.map(_ + 1).sum)
      emit("ccsds_rice_unary_quotient_encoder_uint16_b63_k13", 63, cycle,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, bits,
        "63 quotients repeating 0..3; k=3; output and info always ready")
    }
  }

  it should "measure the Rice unary quotient decoder" in {
    enabled()
    test(new RiceUnaryQuotientDecoder(16, 63, 13)) { dut =>
      val values = Vector.tabulate(63)(_ % 4)
      val bits = values.flatMap(q => Vector.fill(q)(false) :+ true)
      dut.io.cfg.bits.frameId.poke(1.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      while (received < 63 && cycle < 20000) {
        val offer = sent < bits.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.bit.poke(bits(sent).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == bits.size - 1).B)
        }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { dut.io.out.bits.codes(0).expect(values(received).U)
          if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == 63)
      emit("ccsds_rice_unary_quotient_decoder_uint16_b63_k13", 63, lastOut,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, bits.size,
        "decode 63 quotients repeating 0..3; k=3; input continuous; output always ready")
    }
  }

  it should "measure the Rice fixed remainder encoder" in {
    enabled()
    test(new RiceFixedRemainderEncoder(16, 63, 13)) { dut =>
      val values = Vector.tabulate(63)(_ % 8)
      dut.io.cfg.bits.frameId.poke(2.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, bits, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      var done = false
      while (!done && cycle < 20000) {
        val offer = sent < values.size
        dut.io.in.valid.poke(offer.B)
        if (offer) { dut.io.in.bits.codes(0).poke(values(sent).U); dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B); dut.io.in.bits.frameEnd.poke((sent == 62).B) }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        val infoFire = dut.io.info.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) bits += 1
        if (infoFire) done = true
      }
      assert(done && bits == 189)
      emit("ccsds_rice_fixed_remainder_encoder_uint16_b63_k13", 63, cycle,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, bits,
        "63 canonical remainders repeating 0..7; k=3; output and info always ready")
    }
  }

  it should "measure the Rice fixed remainder decoder" in {
    enabled()
    test(new RiceFixedRemainderDecoder(16, 63, 13)) { dut =>
      val values = Vector.tabulate(63)(_ % 8)
      val bits = values.flatMap(value => (2 to 0 by -1).map(bit => ((value >> bit) & 1) != 0))
      dut.io.cfg.bits.frameId.poke(2.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(true.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      while (received < 63 && cycle < 20000) {
        val offer = sent < bits.size
        dut.io.in.valid.poke(offer.B)
        if (offer) { dut.io.in.bits.bit.poke(bits(sent).B)
          dut.io.in.bits.frameStart.poke((sent == 0).B); dut.io.in.bits.frameEnd.poke((sent == bits.size - 1).B) }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { dut.io.out.bits.codes(0).expect(values(received).U)
          if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == 63)
      emit("ccsds_rice_fixed_remainder_decoder_uint16_b63_k13", 63, lastOut,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, bits.size,
        "decode 63 canonical three-bit remainders; input continuous; output always ready")
    }
  }

  it should "measure the Rice mapped-value splitter" in {
    enabled()
    test(new RiceMappedValueSplitter(16, 63, 13)) { dut =>
      dut.io.cfg.bits.frameId.poke(3.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B); dut.io.quotient.ready.poke(true.B)
      dut.io.remainder.ready.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      while (received < 63 && cycle < 20000) {
        val offer = sent < 63
        dut.io.in.valid.poke(offer.B)
        if (offer) { dut.io.in.bits.codes(0).poke(sent.U); dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B); dut.io.in.bits.frameEnd.poke((sent == 62).B) }
        val inFire = offer && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.quotient.valid.peek().litToBoolean &&
          dut.io.remainder.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == 63)
      emit("ccsds_rice_mapped_value_splitter_uint16_b63_k13", 63, lastOut,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, 126,
        "63 mapped values 0..62; k=3; both outputs always ready")
    }
  }

  it should "measure the Rice mapped-value joiner" in {
    enabled()
    test(new RiceMappedValueJoiner(16, 63, 13)) { dut =>
      dut.io.cfg.bits.frameId.poke(3.U); dut.io.cfg.bits.codeCount.poke(63.U)
      dut.io.cfg.bits.k.poke(3.U); dut.io.cfg.valid.poke(true.B)
      dut.io.quotient.valid.poke(false.B); dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var sent, received, cycle = 0; var firstIn, lastIn, firstOut, lastOut = -1
      while (received < 63 && cycle < 20000) {
        val offer = sent < 63
        dut.io.quotient.valid.poke(offer.B); dut.io.remainder.valid.poke(offer.B)
        if (offer) {
          dut.io.quotient.bits.codes(0).poke((sent >> 3).U)
          dut.io.remainder.bits.codes(0).poke((sent & 7).U)
          dut.io.quotient.bits.nCodes.poke(1.U); dut.io.remainder.bits.nCodes.poke(1.U)
          dut.io.quotient.bits.frameStart.poke((sent == 0).B); dut.io.remainder.bits.frameStart.poke((sent == 0).B)
          dut.io.quotient.bits.frameEnd.poke((sent == 62).B); dut.io.remainder.bits.frameEnd.poke((sent == 62).B)
        }
        val inFire = offer && dut.io.quotient.ready.peek().litToBoolean &&
          dut.io.remainder.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean
        if (inFire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        if (outFire) { dut.io.out.bits.codes(0).expect(received.U)
          if (firstOut < 0) firstOut = cycle + 1; lastOut = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (inFire) sent += 1
        if (outFire) received += 1
      }
      assert(received == 63)
      emit("ccsds_rice_mapped_value_joiner_uint16_b63_k13", 63, lastOut,
        firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1, 63,
        "63 paired quotient/remainder values for mapped 0..62; k=3; output always ready")
    }
  }

  it should "measure the complete PEH artifact scheduler transaction" in {
    enabled()
    test(new PredictiveEscapeHuffmanArtifactScheduler(
      maxFrameSamples = 4096, maxCodeEntries = 128, maxCodeBits = 127,
      metadataBits = 32)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      val symbols = Vector.tabulate(128)(index => (index * 13 + index / 7) & 0x7f)
      dut.io.cfg.valid.poke(true.B); dut.io.cfg.bits.frameId.poke(4.U)
      dut.io.cfg.bits.symbolCount.poke(symbols.size.U); dut.io.cfg.bits.metadata.poke(0.U)
      dut.io.in.valid.poke(false.B); dut.io.artifact.ready.poke(true.B)
      dut.io.entropy.ready.poke(true.B); dut.io.reuse.valid.poke(false.B)
      dut.io.treeBytes.ready.poke(true.B); dut.io.symbols.valid.poke(false.B)
      dut.io.entropyBytes.ready.poke(true.B); dut.io.release.valid.poke(false.B)
      dut.clock.step(); dut.io.cfg.valid.poke(false.B)
      var cycle, sent = 0; var firstIn, lastIn, firstOut, lastOut = -1
      while (sent < symbols.size && cycle < 300000) {
        dut.io.in.valid.poke(true.B); dut.io.in.bits.symbol.poke(symbols(sent).U)
        dut.io.in.bits.frameStart.poke((sent == 0).B); dut.io.in.bits.frameEnd.poke((sent == symbols.size - 1).B)
        val fire = dut.io.in.ready.peek().litToBoolean
        if (fire) { if (firstIn < 0) firstIn = cycle + 1; lastIn = cycle + 1 }
        dut.clock.step(); cycle += 1
        if (fire) sent += 1
      }
      dut.io.in.valid.poke(false.B)
      var entropySeen = false
      while (!entropySeen && cycle < 300000) {
        if (dut.io.entropy.valid.peek().litToBoolean) {
          firstOut = cycle + 1; entropySeen = true
        }
        dut.clock.step(); cycle += 1
      }
      assert(entropySeen)
      dut.io.reuse.bits.frameId.poke(4.U); dut.io.reuse.bits.encode.poke(true.B)
      dut.io.reuse.valid.poke(true.B)
      while (!dut.io.reuse.ready.peek().litToBoolean && cycle < 300000) {
        dut.clock.step(); cycle += 1
      }
      dut.clock.step(); cycle += 1; dut.io.reuse.valid.poke(false.B)
      var replay = 0; var treeBytes, entropyBytes = 0; var complete = false
      while (!complete && cycle < 600000) {
        val offer = replay < symbols.size
        dut.io.symbols.valid.poke(offer.B)
        if (offer) { dut.io.symbols.bits.symbol.poke(symbols(replay).U)
          dut.io.symbols.bits.frameStart.poke((replay == 0).B)
          dut.io.symbols.bits.frameEnd.poke((replay == symbols.size - 1).B) }
        val replayFire = offer && dut.io.symbols.ready.peek().litToBoolean
        val treeFire = dut.io.treeBytes.valid.peek().litToBoolean
        val entropyFire = dut.io.entropyBytes.valid.peek().litToBoolean
        if (treeFire || entropyFire) lastOut = cycle + 1
        if (dut.io.complete.valid.peek().litToBoolean) complete = true
        dut.clock.step(); cycle += 1
        if (replayFire) replay += 1
        if (treeFire) treeBytes += 1
        if (entropyFire) entropyBytes += 1
      }
      assert(complete && replay == symbols.size && treeBytes > 0 && entropyBytes > 0)
      emit("predictive_escape_huffman_artifact_scheduler_4096x128", symbols.size,
        cycle, firstOut, lastIn - firstIn + 1, lastOut - firstOut + 1,
        treeBytes + entropyBytes,
        "128-symbol frame; build+analysis+tree serialization+entropy replay; all endpoints ready")
    }
  }
}
