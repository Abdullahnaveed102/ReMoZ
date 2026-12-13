/*
 * ReMoZ | adapters | FramedFloatingDomainBoundarySpec
 *
 * - Partition every binary16 and bfloat16 stored pattern exactly.
 * - Partition binary32 special values and seeded random patterns.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{FloatingDomainSplitBeat, SampleBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact reciprocal harness; no arithmetic stage is inserted between the pair. */
private class FramedFloatingDomainRoundTripHarness(
    format: ScalarFormat,
    lanes: Int
) extends Module {
  private val width = format.storageBits
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, width)))
    val out = Decoupled(new SampleBeat(lanes, width))
  })

  private val splitter = Module(new FramedFloatingDomainSplitter(format, lanes))
  private val joiner = Module(new FramedFloatingDomainJoiner(format, lanes))
  splitter.io.in <> io.in
  joiner.io.in <> splitter.io.out
  io.out <> joiner.io.out
}

/**
  * Covers every 16-bit pattern plus binary32 specials/random patterns, exact
  * reciprocal behavior, canonical padding, malformed records, and stalls.
  */
class FramedFloatingDomainBoundarySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedFloatingDomainBoundary"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private def pokeSource(
      dut: FramedFloatingDomainSplitter,
      values: Seq[BigInt],
      lanes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    require(values.nonEmpty && values.size <= lanes)
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    for (lane <- 0 until lanes)
      dut.io.in.bits.samples(lane).poke(
        (if (lane < values.size) values(lane) else BigInt(0)).U)
  }

  private def expectSplit(
      dut: FramedFloatingDomainSplitter,
      values: Seq[BigInt],
      format: ScalarFormat,
      lanes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.out.bits.nSamples.expect(values.size.U)
    dut.io.out.bits.frameStart.expect(start.B)
    dut.io.out.bits.frameEnd.expect(end.B)
    var expectedMask = BigInt(0)
    for (lane <- 0 until lanes) {
      if (lane < values.size) {
        val classification =
          FloatingStoredPatternClassifier.classifyStoredBits(values(lane), format)
        if (classification.isNormal) {
          dut.io.out.bits.finiteNormalBits(lane).expect(values(lane).U)
          dut.io.out.bits.bypassBits(lane).expect(0.U)
        } else {
          dut.io.out.bits.finiteNormalBits(lane).expect(0.U)
          dut.io.out.bits.bypassBits(lane).expect(values(lane).U)
          expectedMask |= BigInt(1) << lane
        }
      } else {
        dut.io.out.bits.finiteNormalBits(lane).expect(0.U)
        dut.io.out.bits.bypassBits(lane).expect(0.U)
      }
    }
    dut.io.out.bits.bypassMask.expect(expectedMask.U)
  }

  private def exerciseExhaustive16(format: ScalarFormat): Unit = {
    test(new FramedFloatingDomainSplitter(format, lanes = 4)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      var raw = 0
      while (raw < (1 << 16)) {
        val values = (0 until 4).map(offset => BigInt(raw + offset))
        val start = raw == 0
        val end = raw == 65532
        pokeSource(dut, values, 4, start, end)
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(true.B)
        expectSplit(dut, values, format, 4, start, end)
        raw += 4
      }
    }
  }

  it should "partition every binary16 and bfloat16 stored pattern exactly" in {
    exerciseExhaustive16(ScalarFormat.binary16)
    exerciseExhaustive16(ScalarFormat.BFloat16)
  }

  it should "partition binary32 special values and seeded random patterns" in {
    val specials = Vector(
      BigInt("00000000", 16), BigInt("80000000", 16),
      BigInt("00000001", 16), BigInt("80000001", 16),
      BigInt("007fffff", 16), BigInt("00800000", 16),
      BigInt("3f800000", 16), BigInt("bf800000", 16),
      BigInt("7f7fffff", 16), BigInt("ff7fffff", 16),
      BigInt("7f800000", 16), BigInt("ff800000", 16),
      BigInt("7f800001", 16), BigInt("7fc00000", 16),
      BigInt("ffc12345", 16), BigInt("ffffffff", 16)
    )
    val random = new Random(0x46444232L)
    val values = (specials ++ Vector.fill(8192)(
      BigInt(random.nextInt().toLong & 0xffffffffL))).distinct

    test(new FramedFloatingDomainSplitter(ScalarFormat.binary32, lanes = 4)) {
      dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        values.grouped(4).foreach { group =>
          pokeSource(dut, group, 4, start = true, end = false)
          expectSplit(
            dut, group, ScalarFormat.binary32, 4, start = true, end = false)
        }
    }
  }

  private def exerciseRoundTrip(
      format: ScalarFormat,
      lanes: Int,
      seed: Long
  ): Unit = {
    val random = new Random(seed)
    val mask = (BigInt(1) << format.storageBits) - 1
    val beats = Vector.tabulate(257) { index =>
      val count = 1 + random.nextInt(lanes)
      val values = Vector.fill(count)(BigInt(random.nextLong()) & mask)
      (values, index % 7 == 0, index % 11 == 0)
    }

    test(new FramedFloatingDomainRoundTripHarness(format, lanes)) { dut =>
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
          for (lane <- 0 until lanes)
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
          for (lane <- 0 until lanes)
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

  it should "round-trip every supported representation under arbitrary stalls" in {
    supported.zipWithIndex.foreach { case (format, index) =>
      Seq(1, 4).foreach { lanes =>
        exerciseRoundTrip(format, lanes, 0x46525400L + index * 17 + lanes)
      }
    }
  }

  private def expectJoinAssertion(
      normal: BigInt,
      bypass: BigInt,
      bypassMask: BigInt,
      count: Int,
      dirtyInactive: Boolean = false
  ): Unit = {
    intercept[ChiselAssertionError] {
      test(new FramedFloatingDomainJoiner(ScalarFormat.binary32, lanes = 4)) {
        dut =>
          dut.io.in.valid.poke(true.B)
          dut.io.out.ready.poke(true.B)
          dut.io.in.bits.nSamples.poke(count.U)
          dut.io.in.bits.frameStart.poke(true.B)
          dut.io.in.bits.frameEnd.poke(true.B)
          dut.io.in.bits.bypassMask.poke(bypassMask.U)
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

  it should "reject malformed split records before accepting a joined beat" in {
    expectJoinAssertion(
      normal = BigInt("3f800000", 16), bypass = 0,
      bypassMask = 0, count = 0)
    expectJoinAssertion(
      normal = BigInt("3f800000", 16), bypass = 0,
      bypassMask = 0, count = 1, dirtyInactive = true)
    expectJoinAssertion(normal = 0, bypass = 0, bypassMask = 0, count = 1)
    expectJoinAssertion(
      normal = 0, bypass = BigInt("3f800000", 16),
      bypassMask = 1, count = 1)
    expectJoinAssertion(
      normal = BigInt("3f800000", 16), bypass = 0,
      bypassMask = 1, count = 1)
  }

  it should "reject invalid source counts and noncanonical inactive lanes" in {
    def expectSourceAssertion(count: Int, dirtyInactive: Boolean): Unit = {
      intercept[ChiselAssertionError] {
        test(new FramedFloatingDomainSplitter(
          ScalarFormat.binary16, lanes = 4)) { dut =>
            dut.io.in.valid.poke(true.B)
            dut.io.out.ready.poke(true.B)
            dut.io.in.bits.nSamples.poke(count.U)
            dut.io.in.bits.frameStart.poke(true.B)
            dut.io.in.bits.frameEnd.poke(true.B)
            for (lane <- 0 until 4)
              dut.io.in.bits.samples(lane).poke(
                (if (dirtyInactive && lane == 3) BigInt(1) else BigInt(0)).U)
            dut.clock.step()
        }
      }
    }
    expectSourceAssertion(count = 0, dirtyInactive = false)
    expectSourceAssertion(count = 5, dirtyInactive = false)
    expectSourceAssertion(count = 1, dirtyInactive = true)
  }

  it should "reject unsupported formats and nonpositive lane counts" in {
    val invalidFormats = Vector[ScalarFormat](
      ScalarFormat.UInt(16), ScalarFormat.SInt(16), ScalarFormat.binary64,
      ScalarFormat.Fixed(16, 8, signed = true), null)
    invalidFormats.foreach { format =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingDomainSplitter(format, lanes = 4))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingDomainJoiner(format, lanes = 4))
      }
    }
    Seq(0, -1).foreach { lanes =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingDomainSplitter(ScalarFormat.binary16, lanes))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingDomainJoiner(ScalarFormat.binary16, lanes))
      }
    }
  }
}
