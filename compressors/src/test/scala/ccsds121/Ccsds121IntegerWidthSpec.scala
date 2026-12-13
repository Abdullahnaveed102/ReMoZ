/*
 * ReMoZ | ccsds121 | Ccsds121IntegerWidthSpec
 *
 * - Match the independent oracle and invert UInt8.
 * - Match the independent oracle and invert UInt32.
 */

package modularhwcomp.pipelines.ccsds121

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Byte-exact and inverse checks for the low-cost UInt8/UInt32 bindings. */
class Ccsds121IntegerWidthSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the width-parameterized CCSDS-121 unsigned codec"

  private final case class Encoded(bytes: Vector[Int], validBits: Int)

  private def appendBits(
      target: ArrayBuffer[Int], value: BigInt, width: Int): Unit =
    (width - 1 to 0 by -1).foreach(shift =>
      target += ((value >> shift) & 1).toInt)

  /** Independent Basic-profile oracle: RSI=1, raw or split k=0..13. */
  private def encode(samples: Vector[BigInt], sampleBits: Int): Encoded = {
    require(samples.nonEmpty && samples.size % 64 == 0)
    val maximum = (BigInt(1) << sampleBits) - 1
    val bits = ArrayBuffer.empty[Int]
    samples.grouped(64).foreach { block =>
      val codes = block.sliding(2).map { pair =>
        val prediction = pair(0)
        val error = pair(1) - prediction
        val theta = prediction.min(maximum - prediction)
        if (error >= 0 && error <= theta) error << 1
        else if (error < 0 && -error <= theta) (-error << 1) - 1
        else theta + error.abs
      }.toVector
      val rawCost = BigInt(4 + sampleBits + sampleBits * codes.size)
      val (splitCost, k) = (0 to math.min(13, sampleBits - 1)).map { candidate =>
        val cost = BigInt(4 + sampleBits) + codes.map(code =>
          (code >> candidate) + 1 + candidate).sum
        cost -> candidate
      }.minBy { case (cost, candidate) => (cost, candidate) }
      val raw = rawCost <= splitCost
      appendBits(bits, if (raw) 15 else k + 1, 4)
      appendBits(bits, block.head, sampleBits)
      if (raw) codes.foreach(appendBits(bits, _, sampleBits))
      else {
        codes.foreach { code =>
          bits ++= Vector.fill((code >> k).toInt)(0)
          bits += 1
        }
        if (k != 0) {
          val mask = (BigInt(1) << k) - 1
          codes.foreach(code => appendBits(bits, code & mask, k))
        }
      }
    }
    val validBits = bits.size
    bits ++= Vector.fill((-validBits) & 7)(0)
    Encoded(bits.grouped(8).map(_.foldLeft(0)(_ << 1 | _)).toVector,
      validBits)
  }

  private def samples(sampleBits: Int): Vector[BigInt] = {
    val maximum = (BigInt(1) << sampleBits) - 1
    Vector.fill(64)(maximum / 3) ++
      Vector.tabulate(64)(lane => if ((lane & 1) == 0) BigInt(0) else maximum)
  }

  private def checkWidth(sampleBits: Int): Unit = {
    val source = samples(sampleBits)
    val expected = encode(source, sampleBits)
    test(new Ccsds121IntegerCompressor(sampleBits))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke((0x800 + sampleBits).U)
      dut.io.cfg.bits.blockCount.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val encoded = ArrayBuffer.empty[Int]
      var input = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 1000000) {
        dut.io.in.valid.poke((input < source.size).B)
        if (input < source.size) {
          dut.io.in.bits.samples(0).poke(source(input).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((input == 0).B)
          dut.io.in.bits.frameEnd.poke((input + 1 == source.size).B)
        }
        if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
          input += 1
        if (dut.io.out.valid.peekBoolean())
          encoded += dut.io.out.bits.data.peek().litValue.toInt
        if (dut.io.info.valid.peekBoolean()) {
          dut.io.info.bits.bitCount.expect(expected.validBits.U)
          dut.io.info.bits.byteCount.expect(expected.bytes.size.U)
          done = true
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(done && input == source.size)
      assert(encoded.toVector == expected.bytes)
    }

    test(new Ccsds121IntegerDecompressor(sampleBits))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.bits.frameId.poke((0x900 + sampleBits).U)
      dut.io.cfg.bits.blockCount.poke(2.U)
      dut.io.cfg.bits.byteCount.poke(expected.bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val decoded = ArrayBuffer.empty[BigInt]
      var input = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 1000000) {
        dut.io.in.valid.poke((input < expected.bytes.size).B)
        if (input < expected.bytes.size) {
          dut.io.in.bits.data.poke(expected.bytes(input).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((input == 0).B)
          dut.io.in.bits.frameEnd.poke((input + 1 == expected.bytes.size).B)
        }
        if (dut.io.in.valid.peekBoolean() && dut.io.in.ready.peekBoolean())
          input += 1
        if (dut.io.out.valid.peekBoolean())
          decoded += dut.io.out.bits.samples(0).peek().litValue
        if (dut.io.info.valid.peekBoolean()) done = true
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(done && input == expected.bytes.size)
      assert(decoded.toVector == source)
    }
  }

  it should "match the independent oracle and invert UInt8" in checkWidth(8)
  it should "match the independent oracle and invert UInt32" in checkWidth(32)
}
