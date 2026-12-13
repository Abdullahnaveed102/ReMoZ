/*
 * ReMoZ | ccsds121 | Ccsds121UInt16CodecSpec
 *
 * - Match raw, k-zero, and nonzero-k multiblock bytes under stalls.
 * - Recover the same multiblock frame under independent stalls.
 */

package modularhwcomp.pipelines.ccsds121

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Complete-frame tests against an independent constrained-profile oracle. */
class Ccsds121UInt16CodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete CCSDS-121 UInt16 codec pair"

  private final case class Encoded(
      bytes: Vector[Int], validBits: Int, options: Vector[String])

  private def appendBits(target: ArrayBuffer[Int], value: Int, width: Int): Unit =
    (width - 1 to 0 by -1).foreach(shift =>
      target += ((value >>> shift) & 1))

  private def mapped(sample: Int, predictor: Int): Int = {
    val error = sample - predictor
    val theta = math.min(predictor, 65535 - predictor)
    if (error >= 0 && error <= theta) 2 * error
    else if (error < 0 && -error <= theta) -2 * error - 1
    else theta + math.abs(error)
  }

  private def encode(samples: Vector[Int]): Encoded = {
    require(samples.nonEmpty && samples.size % 64 == 0)
    val bits = ArrayBuffer.empty[Int]
    val options = ArrayBuffer.empty[String]
    samples.grouped(64).foreach { block =>
      val codes = block.sliding(2).map(pair => mapped(pair(1), pair(0))).toVector
      val rawBits = 20 + 16 * codes.size
      val (splitBits, k) = (0 to 13).map { candidate =>
        20 + codes.map(code => (code >>> candidate) + 1 + candidate).sum -> candidate
      }.minBy { case (cost, candidate) => (cost, candidate) }
      val raw = rawBits <= splitBits
      options += (if (raw) "raw" else s"split-k$k")
      appendBits(bits, if (raw) 15 else k + 1, 4)
      appendBits(bits, block.head, 16)
      if (raw) {
        codes.foreach(code => appendBits(bits, code, 16))
      } else {
        codes.foreach { code =>
          bits ++= Vector.fill(code >>> k)(0)
          bits += 1
        }
        if (k != 0) codes.foreach(code =>
          appendBits(bits, code & ((1 << k) - 1), k))
      }
    }
    val validBits = bits.size
    bits ++= Vector.fill((-validBits) & 7)(0)
    val bytes = bits.grouped(8).map(group =>
      group.foldLeft(0)((value, bit) => (value << 1) | bit)).toVector
    Encoded(bytes, validBits, options.toVector)
  }

  private val constant = Vector.fill(64)(1234)
  private val ramp = Vector.tabulate(64)(index => 1000 + index)
  private val alternating = Vector.tabulate(64)(index =>
    if ((index & 1) == 0) 0 else 65535)
  private val samples = constant ++ ramp ++ alternating
  private val golden = encode(samples)

  private def initializeCompressor(dut: Ccsds121UInt16Compressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.clock.step()
  }

  private def initializeDecompressor(dut: Ccsds121UInt16Decompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.clock.step()
  }


  private def runConstantCompression(
      dut: Ccsds121UInt16Compressor,
      frameId: Int): Unit = {
    val expected = encode(constant)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.blockCount.poke(1.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.info.ready.poke(true.B)

    val output = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var done = false
    var cycles = 0
    while (!done && cycles < 50000) {
      dut.io.in.valid.poke((inputIndex < constant.size).B)
      if (inputIndex < constant.size) {
        dut.io.in.bits.samples(0).poke(constant(inputIndex).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((inputIndex + 1 == constant.size).B)
      }
      if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
        inputIndex += 1
      if (dut.io.out.valid.peekBoolean())
        output += dut.io.out.bits.data.peek().litValue.toInt
      if (dut.io.info.valid.peekBoolean()) {
        dut.io.info.bits.frameId.expect(frameId.U)
        dut.io.info.bits.bitCount.expect(expected.validBits.U)
        done = true
      }
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 50000)
    assert(output.toVector == expected.bytes)
  }

  private def runConstantDecompression(
      dut: Ccsds121UInt16Decompressor,
      frameId: Int): Unit = {
    val encoded = encode(constant)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.blockCount.poke(1.U)
    dut.io.cfg.bits.byteCount.poke(encoded.bytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.info.ready.poke(true.B)

    val output = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var done = false
    var cycles = 0
    while (!done && cycles < 50000) {
      dut.io.in.valid.poke((inputIndex < encoded.bytes.size).B)
      if (inputIndex < encoded.bytes.size) {
        dut.io.in.bits.data.poke(encoded.bytes(inputIndex).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((inputIndex + 1 == encoded.bytes.size).B)
      }
      if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
        inputIndex += 1
      if (dut.io.out.valid.peekBoolean())
        output += dut.io.out.bits.samples(0).peek().litValue.toInt
      if (dut.io.info.valid.peekBoolean()) done = true
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 50000)
    assert(output.toVector == constant)
  }

  it should "match raw, k-zero, and nonzero-k multiblock bytes under stalls" in {
    assert(golden.options.contains("raw"))
    assert(golden.options.contains("split-k0"))
    test(new Ccsds121UInt16Compressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeCompressor(dut)
      val frameId = 0x121
      dut.io.cfg.bits.frameId.poke(frameId.U)
      dut.io.cfg.bits.blockCount.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x121c0deL)
      val output = ArrayBuffer.empty[Int]
      var inputIndex = 0
      var infoSeen = false
      var cycles = 0
      while (!infoSeen && cycles < 300000) {
        val presentInput = inputIndex < samples.size && random.nextInt(5) != 0
        dut.io.in.valid.poke(presentInput.B)
        if (inputIndex < samples.size) {
          dut.io.in.bits.samples(0).poke(samples(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex + 1 == samples.size).B)
        }
        val outReady = random.nextInt(4) != 0
        val infoReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.info.ready.poke(infoReady.B)

        if (presentInput && dut.io.in.ready.peekBoolean()) inputIndex += 1
        if (dut.io.out.valid.peekBoolean() && outReady) {
          output += dut.io.out.bits.data.peek().litValue.toInt
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect((output.size == 1).B)
          dut.io.out.bits.frameEnd.expect((output.size == golden.bytes.size).B)
        }
        if (dut.io.info.valid.peekBoolean() && infoReady) {
          dut.io.info.bits.frameId.expect(frameId.U)
          dut.io.info.bits.blockCount.expect(3.U)
          dut.io.info.bits.bitCount.expect(golden.validBits.U)
          dut.io.info.bits.byteCount.expect(golden.bytes.size.U)
          infoSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300000, "complete compressor timed out")
      assert(inputIndex == samples.size)
      assert(output.toVector == golden.bytes)
      dut.io.busy.expect(false.B)
    }
  }

  it should "recover the same multiblock frame under independent stalls" in {
    test(new Ccsds121UInt16Decompressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeDecompressor(dut)
      val frameId = 0x221
      dut.io.cfg.bits.frameId.poke(frameId.U)
      dut.io.cfg.bits.blockCount.poke(3.U)
      dut.io.cfg.bits.byteCount.poke(golden.bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x121dec0deL)
      val output = ArrayBuffer.empty[Int]
      var inputIndex = 0
      var infoSeen = false
      var cycles = 0
      while (!infoSeen && cycles < 300000) {
        val presentInput = inputIndex < golden.bytes.size && random.nextInt(5) != 0
        dut.io.in.valid.poke(presentInput.B)
        if (inputIndex < golden.bytes.size) {
          dut.io.in.bits.data.poke(golden.bytes(inputIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex + 1 == golden.bytes.size).B)
        }
        val outReady = random.nextInt(4) != 0
        val infoReady = random.nextBoolean()
        dut.io.out.ready.poke(outReady.B)
        dut.io.info.ready.poke(infoReady.B)

        if (presentInput && dut.io.in.ready.peekBoolean()) inputIndex += 1
        if (dut.io.out.valid.peekBoolean() && outReady) {
          output += dut.io.out.bits.samples(0).peek().litValue.toInt
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((output.size == 1).B)
          dut.io.out.bits.frameEnd.expect((output.size == samples.size).B)
        }
        if (dut.io.info.valid.peekBoolean() && infoReady) {
          dut.io.info.bits.frameId.expect(frameId.U)
          dut.io.info.bits.blockCount.expect(3.U)
          dut.io.info.bits.bitCount.expect(golden.validBits.U)
          dut.io.info.bits.byteCount.expect(golden.bytes.size.U)
          infoSeen = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 300000, "complete decompressor timed out")
      assert(inputIndex == golden.bytes.size)
      assert(output.toVector == samples)
      dut.io.busy.expect(false.B)
    }
  }
  it should "match and reconstruct one production-depth 4096-sample frame" in {
    // Cycle through low-entropy, small-delta, and raw-fallback blocks so the
    // maximum configured frame exercises every selected Basic source option.
    val productionSamples = Vector.tabulate(4096) { index =>
      val block = index / 64
      val lane = index % 64
      block % 4 match {
        case 0 => (1000 + block) & 0xffff
        case 1 => (2000 + block * 64 + lane) & 0xffff
        case 2 => if ((lane & 1) == 0) 0 else 65535
        case _ => ((index * 40503 + 7919) ^ (index >>> 3)) & 0xffff
      }
    }
    val expected = encode(productionSamples)
    assert(expected.options.contains("raw"))
    assert(expected.options.exists(_.startsWith("split-k")))

    test(new Ccsds121UInt16Compressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeCompressor(dut)
      dut.clock.setTimeout(0)
      dut.io.cfg.bits.frameId.poke(0x621.U)
      dut.io.cfg.bits.blockCount.poke(64.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)

      val output = ArrayBuffer.empty[Int]
      var inputIndex = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 4000000) {
        dut.io.in.valid.poke((inputIndex < productionSamples.size).B)
        if (inputIndex < productionSamples.size) {
          dut.io.in.bits.samples(0).poke(productionSamples(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == productionSamples.size).B)
        }
        if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
          inputIndex += 1
        if (dut.io.out.valid.peekBoolean())
          output += dut.io.out.bits.data.peek().litValue.toInt
        if (dut.io.info.valid.peekBoolean()) {
          dut.io.info.bits.blockCount.expect(64.U)
          dut.io.info.bits.bitCount.expect(expected.validBits.U)
          dut.io.info.bits.byteCount.expect(expected.bytes.size.U)
          done = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(done && inputIndex == productionSamples.size)
      assert(output.toVector == expected.bytes)
    }

    test(new Ccsds121UInt16Decompressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeDecompressor(dut)
      dut.clock.setTimeout(0)
      dut.io.cfg.bits.frameId.poke(0x622.U)
      dut.io.cfg.bits.blockCount.poke(64.U)
      dut.io.cfg.bits.byteCount.poke(expected.bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)

      val output = ArrayBuffer.empty[Int]
      var inputIndex = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 4000000) {
        dut.io.in.valid.poke((inputIndex < expected.bytes.size).B)
        if (inputIndex < expected.bytes.size) {
          dut.io.in.bits.data.poke(expected.bytes(inputIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == expected.bytes.size).B)
        }
        if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
          inputIndex += 1
        if (dut.io.out.valid.peekBoolean())
          output += dut.io.out.bits.samples(0).peek().litValue.toInt
        if (dut.io.info.valid.peekBoolean()) {
          dut.io.info.bits.blockCount.expect(64.U)
          dut.io.info.bits.bitCount.expect(expected.validBits.U)
          dut.io.info.bits.byteCount.expect(expected.bytes.size.U)
          done = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(done && inputIndex == expected.bytes.size)
      assert(output.toVector == productionSamples)
    }
  }

  it should "abort malformed sample framing and accept a clean next frame" in {
    test(new Ccsds121UInt16Compressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeCompressor(dut)
      dut.io.cfg.bits.frameId.poke(0x301.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.samples(0).poke(1234.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step(2)
      dut.io.cfg.ready.expect(true.B)
      runConstantCompression(dut, 0x302)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject nonzero terminal padding and recover for a valid frame" in {
    test(new Ccsds121UInt16Decompressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeDecompressor(dut)
      val encoded = encode(constant)
      val malformed = encoded.bytes.updated(
        encoded.bytes.size - 1, encoded.bytes.last | 1)
      dut.io.cfg.bits.frameId.poke(0x401.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.bits.byteCount.poke(malformed.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      var inputIndex = 0
      var errorSeen = false
      var cycles = 0
      while (!errorSeen && cycles < 50000) {
        dut.io.in.valid.poke((inputIndex < malformed.size).B)
        if (inputIndex < malformed.size) {
          dut.io.in.bits.data.poke(malformed(inputIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((inputIndex + 1 == malformed.size).B)
        }
        if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
          inputIndex += 1
        errorSeen = dut.io.error.valid.peekBoolean()
        dut.clock.step()
        cycles += 1
      }
      assert(errorSeen && cycles < 50000)
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)
      dut.io.cfg.ready.expect(true.B)
      runConstantDecompression(dut, 0x402)
      dut.io.busy.expect(false.B)
    }
  }

  it should "discard in-flight state on reset and restart from a clean command" in {
    test(new Ccsds121UInt16Compressor)
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeCompressor(dut)
      dut.io.cfg.bits.frameId.poke(0x501.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var index = 0
      while (index < 9) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke((100 + index).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        if (dut.io.in.ready.peekBoolean()) index += 1
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
      runConstantCompression(dut, 0x502)
    }
  }
}
