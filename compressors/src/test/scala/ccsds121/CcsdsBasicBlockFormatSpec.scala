/*
 * ReMoZ | ccsds121 | CcsdsBasicBlockFormatSpec
 *
 * - Emit the exact split-field order with only block-end marking.
 * - End a k-zero block on the final unary terminator.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact grammar, reciprocal phase, stall, and malformed-block validation. */
class CcsdsBasicBlockFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "CcsdsBasicBlockFormatter"

  private def fixedBits(value: Int, width: Int): Vector[Boolean] =
    (width - 1 to 0 by -1).map(shift =>
      ((value >> shift) & 1) != 0).toVector

  private def unaryBits(values: Seq[Int]): Vector[Boolean] =
    values.toVector.flatMap(value =>
      Vector.fill(value)(false) :+ true)

  private def configureFormatter(
      dut: CcsdsBasicBlockFormatter,
      count: Int,
      raw: Boolean,
      k: Int,
      reference: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(41.U)
    dut.io.cfg.bits.codeCount.poke(count.U)
    dut.io.cfg.bits.raw.poke(raw.B)
    dut.io.cfg.bits.k.poke(k.U)
    dut.io.cfg.bits.reference.poke(reference.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runSplitFormatter(
      dut: CcsdsBasicBlockFormatter,
      mapped: Vector[Int],
      k: Int,
      reference: Int
  ): Vector[(Boolean, Boolean, Boolean)] = {
    val random = new Random(0x121B10CL + k)
    val quotients = mapped.map(_ >> k)
    val remainders = mapped.map(_ & ((1 << k) - 1))
    val unary = unaryBits(quotients)
    val remainder = remainders.flatMap(fixedBits(_, k))
    var unaryIndex = 0
    var remainderIndex = 0
    val output = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]

    configureFormatter(dut, mapped.size, raw = false, k, reference)
    var cycles = 0
    while (!dut.io.info.valid.peek().litToBoolean && cycles < 20000) {
      val outReady = random.nextInt(4) != 0
      dut.io.out.ready.poke(outReady.B)
      dut.io.raw.valid.poke(false.B)

      val haveUnary = unaryIndex < unary.size
      dut.io.unary.valid.poke(haveUnary.B)
      if (haveUnary) {
        dut.io.unary.bits.bit.poke(unary(unaryIndex).B)
        dut.io.unary.bits.frameStart.poke((unaryIndex == 0).B)
        dut.io.unary.bits.frameEnd.poke((unaryIndex == unary.size - 1).B)
      }
      val haveRemainder = remainderIndex < remainder.size
      dut.io.remainder.valid.poke(haveRemainder.B)
      if (haveRemainder) {
        dut.io.remainder.bits.bit.poke(remainder(remainderIndex).B)
        dut.io.remainder.bits.frameStart.poke((remainderIndex == 0).B)
        dut.io.remainder.bits.frameEnd.poke(
          (remainderIndex == remainder.size - 1).B)
      }

      if (dut.io.out.valid.peek().litToBoolean && outReady) {
        output += ((
          dut.io.out.bits.bit.peek().litToBoolean,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      if (haveUnary && dut.io.unary.ready.peek().litToBoolean) {
        unaryIndex += 1
      }
      if (haveRemainder && dut.io.remainder.ready.peek().litToBoolean) {
        remainderIndex += 1
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000)
    assert(unaryIndex == unary.size)
    assert(remainderIndex == remainder.size)
    output.toVector
  }

  it should "emit the exact split-field order with only block-end marking" in {
    test(new CcsdsBasicBlockFormatter(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.unary.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val mapped = Vector(0, 5, 18, 255)
      val k = 2
      val output = runSplitFormatter(dut, mapped, k, reference = 0xA6)
      val expected =
        fixedBits(k + 1, 4) ++
          fixedBits(0xA6, 8) ++
          unaryBits(mapped.map(_ >> k)) ++
          mapped.flatMap(value => fixedBits(value & 3, k))
      assert(output.map(_._1) == expected)
      assert(output.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == output.size - 1)
      })
      dut.io.info.bits.frameId.expect(41.U)
      dut.io.info.bits.codeCount.expect(mapped.size.U)
      dut.io.info.bits.raw.expect(false.B)
      dut.io.info.bits.k.expect(k.U)
      dut.io.info.bits.validBits.expect(expected.size.U)
      dut.clock.step(2)
      dut.io.info.valid.expect(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "end a k-zero block on the final unary terminator" in {
    test(new CcsdsBasicBlockFormatter(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.unary.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val mapped = Vector(0, 1, 2)
      val output = runSplitFormatter(dut, mapped, 0, reference = 7)
      val expected =
        fixedBits(1, 4) ++ fixedBits(7, 8) ++ unaryBits(mapped)
      assert(output.map(_._1) == expected)
      assert(output.last._3)
      dut.io.info.bits.validBits.expect(expected.size.U)
    }
  }

  it should "emit exact raw fixed-width values and retain result metadata" in {
    test(new CcsdsBasicBlockFormatter(8, 4, 5)) { dut =>
      val random = new Random(0x12115L)
      dut.io.cfg.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.unary.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val values = Vector(1, 0x25, 0xFF)
      configureFormatter(dut, values.size, raw = true, k = 0, 0x5A)
      val output = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
      var codeIndex = 0
      var cycles = 0
      while (!dut.io.info.valid.peek().litToBoolean && cycles < 1000) {
        val ready = random.nextInt(3) != 0
        dut.io.out.ready.poke(ready.B)
        val haveCode = codeIndex < values.size
        dut.io.raw.valid.poke(haveCode.B)
        if (haveCode) {
          dut.io.raw.bits.codes(0).poke(values(codeIndex).U)
          dut.io.raw.bits.nCodes.poke(1.U)
          dut.io.raw.bits.frameStart.poke((codeIndex == 0).B)
          dut.io.raw.bits.frameEnd.poke((codeIndex == values.size - 1).B)
        }
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          output += ((
            dut.io.out.bits.bit.peek().litToBoolean,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean))
        }
        if (haveCode && dut.io.raw.ready.peek().litToBoolean) {
          codeIndex += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      val expected = fixedBits(15, 4) ++ fixedBits(0x5A, 8) ++
        values.flatMap(fixedBits(_, 8))
      assert(output.map(_._1).toVector == expected)
      assert(output.head._2 && output.last._3)
      dut.io.info.bits.raw.expect(true.B)
      dut.io.info.bits.k.expect(0.U)
      dut.io.info.bits.validBits.expect(expected.size.U)
    }
  }

  it should "match the frozen UInt16 constant-block golden payload" in {
    test(new CcsdsBasicBlockFormatter(16, 63, 13)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.unary.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(false.B)
      dut.clock.step()

      val output = runSplitFormatter(
        dut, Vector.fill(63)(0), k = 0, reference = 1234)
      val bits = output.map(_._1)
      val padded = bits.padTo(((bits.size + 7) / 8) * 8, false)
      val payloadHex = padded.grouped(8).map { byteBits =>
        byteBits.foldLeft(0)((value, bit) =>
          (value << 1) | (if (bit) 1 else 0))
      }.map(value => f"$value%02x").mkString
      assert(bits.size == 83)
      assert(payloadHex == "104d2fffffffffffffffe0")
      dut.io.info.bits.validBits.expect(83.U)
    }
  }

  it should "bound an unterminated unary field and drain it" in {
    test(new CcsdsBasicBlockFormatter(2, 1, 1)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.unary.valid.poke(false.B)
      dut.io.remainder.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      configureFormatter(dut, 1, raw = false, k = 0, reference = 0)

      // Consume option and reference before presenting the unary field.
      while (!dut.io.unary.ready.peek().litToBoolean) dut.clock.step()
      for (index <- 0 until 4) {
        dut.io.unary.bits.bit.poke(false.B)
        dut.io.unary.bits.frameStart.poke((index == 0).B)
        dut.io.unary.bits.frameEnd.poke(false.B)
        dut.io.unary.valid.poke(true.B)
        while (!dut.io.unary.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        if (index == 3) {
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
        }
      }
      dut.io.unary.bits.bit.poke(true.B)
      dut.io.unary.bits.frameStart.poke(false.B)
      dut.io.unary.bits.frameEnd.poke(true.B)
      dut.clock.step()
      dut.io.unary.valid.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  behavior of "CcsdsBasicBlockParser"

  private final class Parsed(
      val raw: Boolean,
      val k: Int,
      val reference: Int,
      val rawCodes: Vector[Int],
      val unary: Vector[(Boolean, Boolean, Boolean)],
      val remainder: Vector[(Boolean, Boolean, Boolean)])

  private def runParser(
      dut: CcsdsBasicBlockParser,
      bits: Vector[Boolean],
      codeCount: Int
  ): Parsed = {
    val random = new Random(0x121DEC0DEL + bits.size)
    dut.io.cfg.bits.frameId.poke(52.U)
    dut.io.cfg.bits.codeCount.poke(codeCount.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var inputIndex = 0
    var header: Option[(Boolean, Int, Int)] = None
    val rawCodes = ArrayBuffer.empty[Int]
    val unary = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
    val remainder = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
    var cycles = 0
    while ((inputIndex < bits.size ||
        dut.io.header.valid.peek().litToBoolean ||
        dut.io.raw.valid.peek().litToBoolean ||
        dut.io.unary.valid.peek().litToBoolean ||
        dut.io.remainder.valid.peek().litToBoolean) && cycles < 20000) {
      val haveInput = inputIndex < bits.size
      dut.io.in.valid.poke(haveInput.B)
      if (haveInput) {
        dut.io.in.bits.bit.poke(bits(inputIndex).B)
        dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((inputIndex == bits.size - 1).B)
      }
      val headerReady = random.nextInt(4) != 0
      val rawReady = random.nextInt(4) != 0
      val unaryReady = random.nextInt(4) != 0
      val remainderReady = random.nextInt(4) != 0
      dut.io.header.ready.poke(headerReady.B)
      dut.io.raw.ready.poke(rawReady.B)
      dut.io.unary.ready.poke(unaryReady.B)
      dut.io.remainder.ready.poke(remainderReady.B)

      if (haveInput && dut.io.in.ready.peek().litToBoolean) inputIndex += 1
      if (dut.io.header.valid.peek().litToBoolean && headerReady) {
        header = Some((
          dut.io.header.bits.raw.peek().litToBoolean,
          dut.io.header.bits.k.peek().litValue.toInt,
          dut.io.header.bits.reference.peek().litValue.toInt))
        dut.io.header.bits.frameId.expect(52.U)
        dut.io.header.bits.codeCount.expect(codeCount.U)
      }
      if (dut.io.raw.valid.peek().litToBoolean && rawReady) {
        rawCodes += dut.io.raw.bits.codes(0).peek().litValue.toInt
      }
      if (dut.io.unary.valid.peek().litToBoolean && unaryReady) {
        unary += ((
          dut.io.unary.bits.bit.peek().litToBoolean,
          dut.io.unary.bits.frameStart.peek().litToBoolean,
          dut.io.unary.bits.frameEnd.peek().litToBoolean))
      }
      if (dut.io.remainder.valid.peek().litToBoolean && remainderReady) {
        remainder += ((
          dut.io.remainder.bits.bit.peek().litToBoolean,
          dut.io.remainder.bits.frameStart.peek().litToBoolean,
          dut.io.remainder.bits.frameEnd.peek().litToBoolean))
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000)
    assert(inputIndex == bits.size)
    val parsedHeader = header.getOrElse(fail("parser did not publish header"))
    new Parsed(
      parsedHeader._1, parsedHeader._2, parsedHeader._3,
      rawCodes.toVector, unary.toVector, remainder.toVector)
  }

  it should "parse the exact split phases and regenerate field framing" in {
    test(new CcsdsBasicBlockParser(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(false.B)
      dut.io.raw.ready.poke(false.B)
      dut.io.unary.ready.poke(false.B)
      dut.io.remainder.ready.poke(false.B)
      dut.clock.step()

      val mapped = Vector(0, 5, 18, 31)
      val k = 2
      val expectedUnary = unaryBits(mapped.map(_ >> k))
      val expectedRemainder =
        mapped.flatMap(value => fixedBits(value & 3, k))
      val bits = fixedBits(k + 1, 4) ++ fixedBits(0xC3, 8) ++
        expectedUnary ++ expectedRemainder
      val parsed = runParser(dut, bits, mapped.size)
      assert(!parsed.raw && parsed.k == k && parsed.reference == 0xC3)
      assert(parsed.rawCodes.isEmpty)
      assert(parsed.unary.map(_._1) == expectedUnary)
      assert(parsed.remainder.map(_._1) == expectedRemainder)
      assert(parsed.unary.head._2 && parsed.unary.last._3)
      assert(parsed.remainder.head._2 && parsed.remainder.last._3)
    }
  }

  it should "parse exact raw values and reject unsupported option zero" in {
    test(new CcsdsBasicBlockParser(8, 4, 5)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(false.B)
      dut.io.raw.ready.poke(false.B)
      dut.io.unary.ready.poke(false.B)
      dut.io.remainder.ready.poke(false.B)
      dut.clock.step()

      val values = Vector(1, 0x25, 0xFF)
      val rawBits = fixedBits(15, 4) ++ fixedBits(0x5A, 8) ++
        values.flatMap(fixedBits(_, 8))
      val parsed = runParser(dut, rawBits, values.size)
      assert(parsed.raw && parsed.k == 0 && parsed.reference == 0x5A)
      assert(parsed.rawCodes == values)
      assert(parsed.unary.isEmpty && parsed.remainder.isEmpty)

      dut.io.cfg.bits.frameId.poke(53.U)
      dut.io.cfg.bits.codeCount.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val unsupported = Vector(false, false, false, false, true)
      for (index <- unsupported.indices) {
        dut.io.in.bits.bit.poke(unsupported(index).B)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == unsupported.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        if (index == 3) {
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        }
      }
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
