/*
 * ReMoZ | adapters | FramedBinary32DyadicSpec
 *
 * - Match the frozen canonical formula over every exponent and trailing-zero class.
 * - Match the exact helper for finite normals and preserve every bypass class.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{
  Binary32CanonicalDyadicBeat,
  FloatingDomainSplitBeat,
  SampleBeat
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact domain-record reciprocal used to verify the new adapter pair. */
private class FramedBinary32DyadicRoundTripHarness(lanes: Int) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new FloatingDomainSplitBeat(ScalarFormat.binary32, lanes)))
    val out = Decoupled(
      new FloatingDomainSplitBeat(ScalarFormat.binary32, lanes))
  })

  private val encoder = Module(new FramedBinary32ToCanonicalDyadic(lanes))
  private val decoder = Module(new FramedCanonicalDyadicToBinary32(lanes))
  encoder.io.in <> io.in
  decoder.io.in <> encoder.io.out
  io.out <> decoder.io.out
}

/** Full all-pattern path around the finite-normal numeric boundary. */
private class FramedBinary32DyadicStoredRoundTripHarness(lanes: Int)
    extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, 32)))
    val out = Decoupled(new SampleBeat(lanes, 32))
  })

  private val splitter = Module(
    new FramedFloatingDomainSplitter(ScalarFormat.binary32, lanes))
  private val encoder = Module(new FramedBinary32ToCanonicalDyadic(lanes))
  private val decoder = Module(new FramedCanonicalDyadicToBinary32(lanes))
  private val joiner = Module(
    new FramedFloatingDomainJoiner(ScalarFormat.binary32, lanes))
  splitter.io.in <> io.in
  encoder.io.in <> splitter.io.out
  decoder.io.in <> encoder.io.out
  joiner.io.in <> decoder.io.out
  io.out <> joiner.io.out
}

/**
  * Locks the canonical odd-coefficient formula, exact reciprocal behavior,
  * bypass identity, framing, stalls, and malformed-record rejection.
  */
class FramedBinary32DyadicSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedBinary32Dyadic"

  private val directed = Vector(
    BigInt("00800000", 16) -> Binary32CanonicalDyadic.Value(1, -126),
    BigInt("3f800000", 16) -> Binary32CanonicalDyadic.Value(1, 0),
    BigInt("3fc00000", 16) -> Binary32CanonicalDyadic.Value(3, -1),
    BigInt("bf800000", 16) -> Binary32CanonicalDyadic.Value(-1, 0),
    BigInt("7f7fffff", 16) ->
      Binary32CanonicalDyadic.Value((BigInt(1) << 24) - 1, 104)
  )

  private def normalWord(sign: Int, biasedExponent: Int, significand: BigInt)
      : BigInt = {
    require(sign == 0 || sign == 1)
    require(biasedExponent >= 1 && biasedExponent <= 254)
    require(significand >= (BigInt(1) << 23) &&
      significand < (BigInt(1) << 24))
    (BigInt(sign) << 31) |
      (BigInt(biasedExponent) << 23) |
      (significand & 0x7fffff)
  }

  it should "match the frozen canonical formula over every exponent and trailing-zero class" in {
    directed.foreach { case (word, expected) =>
      assert(Binary32CanonicalDyadic.decodeFiniteNormal(word) == expected)
      assert(Binary32CanonicalDyadic.encodeFiniteNormal(expected) == word)
    }

    for {
      sign <- 0 to 1
      biasedExponent <- 1 to 254
      trailing <- 0 to 23
    } {
      val significand =
        if (trailing == 23) BigInt(1) << 23
        else (BigInt(1) << 23) | (BigInt(1) << trailing)
      val word = normalWord(sign, biasedExponent, significand)
      val decoded = Binary32CanonicalDyadic.decodeFiniteNormal(word)
      assert(decoded.coefficient.abs.testBit(0))
      assert(decoded.coefficient.abs <= ((BigInt(1) << 24) - 1))
      assert(decoded.binaryExponent >= -149 && decoded.binaryExponent <= 127)
      assert(Binary32CanonicalDyadic.encodeFiniteNormal(decoded) == word)
    }

    Vector(
      BigInt("00000000", 16),
      BigInt("00000001", 16),
      BigInt("7f800000", 16),
      BigInt("7fc00000", 16)
    ).foreach { word =>
      assertThrows[IllegalArgumentException] {
        Binary32CanonicalDyadic.decodeFiniteNormal(word)
      }
    }
    Vector(
      () => Binary32CanonicalDyadic.Value(0, 0),
      () => Binary32CanonicalDyadic.Value(2, -1),
      () => Binary32CanonicalDyadic.Value(-(BigInt(1) << 24), 0),
      () => Binary32CanonicalDyadic.Value(1, -149),
      () => Binary32CanonicalDyadic.Value(3, 127)
    ).foreach(make => assertThrows[IllegalArgumentException](make()))
  }

  private def pokeDomainBeat(
      dut: FramedBinary32ToCanonicalDyadic,
      words: Seq[BigInt],
      lanes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    require(words.nonEmpty && words.size <= lanes)
    dut.io.in.bits.nSamples.poke(words.size.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    var bypassMask = BigInt(0)
    for (lane <- 0 until lanes) {
      val active = lane < words.size
      val word = if (active) words(lane) else BigInt(0)
      val normal = active && FloatingStoredPatternClassifier
        .classifyStoredBits(word, ScalarFormat.binary32).isNormal
      dut.io.in.bits.finiteNormalBits(lane).poke(
        (if (normal) word else BigInt(0)).U)
      dut.io.in.bits.bypassBits(lane).poke(
        (if (active && !normal) word else BigInt(0)).U)
      if (active && !normal) bypassMask |= BigInt(1) << lane
    }
    dut.io.in.bits.bypassMask.poke(bypassMask.U)
  }

  it should "match the exact helper for finite normals and preserve every bypass class" in {
    val specials = Vector(
      BigInt("00000000", 16), BigInt("80000000", 16),
      BigInt("00000001", 16), BigInt("007fffff", 16),
      BigInt("7f800000", 16), BigInt("ff800000", 16),
      BigInt("7f800001", 16), BigInt("7fc00000", 16),
      BigInt("ffc12345", 16), BigInt("ffffffff", 16)
    )
    val random = new Random(0x44594144L)
    val normals = Vector.fill(8192) {
      val sign = random.nextInt(2)
      val exponent = 1 + random.nextInt(254)
      val fraction = BigInt(random.nextInt(1 << 23))
      normalWord(sign, exponent, (BigInt(1) << 23) | fraction)
    }
    val words = specials ++ directed.map(_._1) ++ normals

    test(new FramedBinary32ToCanonicalDyadic(lanes = 4)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      words.grouped(4).zipWithIndex.foreach { case (group, index) =>
        pokeDomainBeat(
          dut,
          group,
          lanes = 4,
          start = index == 0,
          end = index + 1 == (words.size + 3) / 4
        )
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.nSamples.expect(group.size.U)
        val observedBypassMask = dut.io.out.bits.bypassMask.peek().litValue
        for (lane <- 0 until 4) {
          if (lane < group.size) {
            val word = group(lane)
            val normal = FloatingStoredPatternClassifier
              .classifyStoredBits(word, ScalarFormat.binary32).isNormal
            if (normal) {
              val expected = Binary32CanonicalDyadic.decodeFiniteNormal(word)
              dut.io.out.bits.coefficient(lane).expect(expected.coefficient.S)
              dut.io.out.bits.binaryExponent(lane)
                .expect(expected.binaryExponent.S)
              dut.io.out.bits.bypassBits(lane).expect(0.U)
              assert(!observedBypassMask.testBit(lane))
            } else {
              dut.io.out.bits.coefficient(lane).expect(0.S)
              dut.io.out.bits.binaryExponent(lane).expect(0.S)
              dut.io.out.bits.bypassBits(lane).expect(word.U)
              assert(observedBypassMask.testBit(lane))
            }
          } else {
            dut.io.out.bits.coefficient(lane).expect(0.S)
            dut.io.out.bits.binaryExponent(lane).expect(0.S)
            dut.io.out.bits.bypassBits(lane).expect(0.U)
            assert(!observedBypassMask.testBit(lane))
          }
        }
        dut.clock.step()
      }
    }
  }

  it should "round-trip every stored-pattern class under arbitrary stalls" in {
    val random = new Random(0x52544459L)
    val directedPatterns = Vector(
      BigInt("00000000", 16), BigInt("80000000", 16),
      BigInt("00000001", 16), BigInt("80000001", 16),
      BigInt("007fffff", 16), BigInt("00800000", 16),
      BigInt("3f800000", 16), BigInt("bf800000", 16),
      BigInt("7f7fffff", 16), BigInt("ff7fffff", 16),
      BigInt("7f800000", 16), BigInt("ff800000", 16),
      BigInt("7f800001", 16), BigInt("7fc00000", 16),
      BigInt("ffc12345", 16), BigInt("ffffffff", 16)
    )
    val beats = Vector.tabulate(257) { index =>
      val count = 1 + random.nextInt(4)
      val values = Vector.tabulate(count) { lane =>
        if (index < directedPatterns.size && lane == 0)
          directedPatterns(index)
        else BigInt(random.nextInt().toLong & 0xffffffffL)
      }
      (values, index == 0, index == 256)
    }

    test(new FramedBinary32DyadicStoredRoundTripHarness(lanes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0

      while (received < beats.size && cycles < 10000) {
        if (!holding && sent < beats.size && random.nextInt(3) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        if (sent < beats.size) {
          val (values, start, end) = beats(sent)
          dut.io.in.bits.nSamples.poke(values.size.U)
          dut.io.in.bits.frameStart.poke(start.B)
          dut.io.in.bits.frameEnd.poke(end.B)
          for (lane <- 0 until 4)
            dut.io.in.bits.samples(lane).poke(
              (if (lane < values.size) values(lane) else BigInt(0)).U)
        }

        val ready = random.nextInt(4) != 0
        dut.io.out.ready.poke(ready.B)
        assert(dut.io.in.ready.peek().litToBoolean == ready)
        val inputFire = holding && ready

        if (dut.io.out.valid.peek().litToBoolean) {
          val (expected, start, end) = beats(received)
          dut.io.out.bits.nSamples.expect(expected.size.U)
          dut.io.out.bits.frameStart.expect(start.B)
          dut.io.out.bits.frameEnd.expect(end.B)
          for (lane <- 0 until 4)
            dut.io.out.bits.samples(lane).expect(
              (if (lane < expected.size) expected(lane) else BigInt(0)).U)
          if (ready) received += 1
        }

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 10000 && sent == beats.size && received == beats.size)
    }
  }

  private def expectEncoderAssertion(
      count: Int = 1,
      normal: BigInt = BigInt("3f800000", 16),
      bypass: BigInt = 0,
      mask: BigInt = 0,
      dirtyInactive: Boolean = false
  ): Unit = {
    intercept[ChiselAssertionError] {
      test(new FramedBinary32ToCanonicalDyadic(lanes = 4)) { dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.in.bits.nSamples.poke(count.U)
        dut.io.in.bits.frameStart.poke(true.B)
        dut.io.in.bits.frameEnd.poke(true.B)
        dut.io.in.bits.bypassMask.poke(mask.U)
        for (lane <- 0 until 4) {
          dut.io.in.bits.finiteNormalBits(lane).poke(
            (if (lane == 0) normal
             else if (dirtyInactive && lane == 3) BigInt(1)
             else BigInt(0)).U)
          dut.io.in.bits.bypassBits(lane).poke(
            (if (lane == 0) bypass else BigInt(0)).U)
        }
        dut.clock.step()
      }
    }
  }

  it should "reject malformed binary32 domain records" in {
    expectEncoderAssertion(count = 0)
    expectEncoderAssertion(count = 1, dirtyInactive = true)
    expectEncoderAssertion(normal = 0)
    expectEncoderAssertion(
      normal = 0, bypass = BigInt("3f800000", 16), mask = 1)
    expectEncoderAssertion(
      normal = BigInt("3f800000", 16),
      bypass = BigInt("7f800000", 16),
      mask = 1)
  }

  private def expectDecoderAssertion(
      coefficient: BigInt = 1,
      exponent: Int = 0,
      bypass: BigInt = 0,
      mask: BigInt = 0,
      count: Int = 1,
      dirtyInactive: Boolean = false
  ): Unit = {
    intercept[ChiselAssertionError] {
      test(new FramedCanonicalDyadicToBinary32(lanes = 4)) { dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.in.bits.nSamples.poke(count.U)
        dut.io.in.bits.frameStart.poke(true.B)
        dut.io.in.bits.frameEnd.poke(true.B)
        dut.io.in.bits.bypassMask.poke(mask.U)
        for (lane <- 0 until 4) {
          val dirty = dirtyInactive && lane == 3
          dut.io.in.bits.coefficient(lane).poke(
            (if (lane == 0) coefficient else if (dirty) BigInt(1) else BigInt(0))
              .S(25.W))
          dut.io.in.bits.binaryExponent(lane).poke(
            (if (lane == 0) exponent else 0).S(9.W))
          dut.io.in.bits.bypassBits(lane).poke(
            (if (lane == 0) bypass else BigInt(0)).U)
        }
        dut.clock.step()
      }
    }
  }

  it should "reject noncanonical or non-finite-normal dyadic records" in {
    expectDecoderAssertion(count = 0)
    expectDecoderAssertion(coefficient = 2, exponent = -1)
    expectDecoderAssertion(coefficient = 0)
    expectDecoderAssertion(coefficient = -(BigInt(1) << 24))
    expectDecoderAssertion(coefficient = 1, exponent = -149)
    expectDecoderAssertion(coefficient = 3, exponent = 127)
    expectDecoderAssertion(
      coefficient = 0,
      exponent = 0,
      bypass = BigInt("3f800000", 16),
      mask = 1)
    expectDecoderAssertion(
      coefficient = 1,
      exponent = 0,
      bypass = BigInt("7f800000", 16),
      mask = 1)
    expectDecoderAssertion(dirtyInactive = true)
  }

  it should "reject nonpositive lane counts at elaboration" in {
    Seq(0, -1).foreach { lanes =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedBinary32ToCanonicalDyadic(lanes))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedCanonicalDyadicToBinary32(lanes))
      }
      assertThrows[IllegalArgumentException] {
        new Binary32CanonicalDyadicBeat(lanes)
      }
    }
  }
}
