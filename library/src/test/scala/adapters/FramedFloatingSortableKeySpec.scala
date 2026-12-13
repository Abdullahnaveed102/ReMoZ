/*
 * ReMoZ | adapters | FramedFloatingSortableKeySpec
 *
 * - Exhaustively map every binary16 pattern in both directions.
 * - Exhaustively map every bfloat16 pattern in both directions.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.SampleBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Test-only same-shape wrapper that selects one direction at elaboration. */
private class FramedFloatingSortableKeyDirectedHarness(
    format: ScalarFormat,
    lanes: Int,
    encode: Boolean
) extends Module {
  private val width = FloatingSortableKey.requireParameters(format).width
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, width)))
    val out = Decoupled(new SampleBeat(lanes, width))
  })

  if (encode) {
    val adapter = Module(new FramedFloatingSortableKeyEncoder(format, lanes))
    adapter.io.in <> io.in
    io.out <> adapter.io.out
  } else {
    val adapter = Module(new FramedFloatingSortableKeyDecoder(format, lanes))
    adapter.io.in <> io.in
    io.out <> adapter.io.out
  }
}

/** Exact reciprocal composition used for framed marker/count verification. */
private class FramedFloatingSortableKeyRoundTripHarness(
    format: ScalarFormat,
    lanes: Int,
    encodeFirst: Boolean
) extends Module {
  private val width = FloatingSortableKey.requireParameters(format).width
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, width)))
    val out = Decoupled(new SampleBeat(lanes, width))
  })

  if (encodeFirst) {
    val encoder = Module(new FramedFloatingSortableKeyEncoder(format, lanes))
    val decoder = Module(new FramedFloatingSortableKeyDecoder(format, lanes))
    encoder.io.in <> io.in
    decoder.io.in <> encoder.io.out
    io.out <> decoder.io.out
  } else {
    val decoder = Module(new FramedFloatingSortableKeyDecoder(format, lanes))
    val encoder = Module(new FramedFloatingSortableKeyEncoder(format, lanes))
    decoder.io.in <> io.in
    encoder.io.in <> decoder.io.out
    io.out <> encoder.io.out
  }
}

/**
  * Locks active-prefix mapping, canonical padding, reciprocal exactness, and
  * ready/valid behavior without adding any floating arithmetic interpretation.
  */
class FramedFloatingSortableKeySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedFloatingSortableKey"

  private val supported = Vector[ScalarFormat](
    ScalarFormat.binary16,
    ScalarFormat.BFloat16,
    ScalarFormat.binary32
  )

  private def map(value: BigInt, format: ScalarFormat, encode: Boolean): BigInt =
    if (encode) FloatingSortableKey.encodeStoredBits(value, format)
    else FloatingSortableKey.decodeStoredBits(value, format)

  private def pokeBeat(
      dut: FramedFloatingSortableKeyDirectedHarness,
      values: Seq[BigInt],
      lanes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    require(values.nonEmpty && values.size <= lanes)
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    for (lane <- 0 until lanes) {
      dut.io.in.bits.samples(lane).poke(
        (if (lane < values.size) values(lane) else BigInt(0)).U
      )
    }
  }

  private def expectBeat(
      dut: FramedFloatingSortableKeyDirectedHarness,
      expected: Seq[BigInt],
      lanes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.out.bits.nSamples.expect(expected.size.U)
    dut.io.out.bits.frameStart.expect(start.B)
    dut.io.out.bits.frameEnd.expect(end.B)
    for (lane <- 0 until lanes) {
      dut.io.out.bits.samples(lane).expect(
        (if (lane < expected.size) expected(lane) else BigInt(0)).U
      )
    }
  }

  private def exerciseExhaustive16(format: ScalarFormat, encode: Boolean): Unit = {
    test(new FramedFloatingSortableKeyDirectedHarness(format, lanes = 4, encode)) {
      dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        var raw = 0
        while (raw < (1 << 16)) {
          val values = (0 until 4).map(offset => BigInt(raw + offset))
          pokeBeat(dut, values, 4, start = raw == 0, end = raw == 65532)
          dut.io.in.ready.expect(true.B)
          dut.io.out.valid.expect(true.B)
          expectBeat(
            dut,
            values.map(value => map(value, format, encode)),
            4,
            start = raw == 0,
            end = raw == 65532
          )
          raw += 4
        }
    }
  }

  it should "exhaustively map every binary16 pattern in both directions" in {
    exerciseExhaustive16(ScalarFormat.binary16, encode = true)
    exerciseExhaustive16(ScalarFormat.binary16, encode = false)
  }

  it should "exhaustively map every bfloat16 pattern in both directions" in {
    exerciseExhaustive16(ScalarFormat.BFloat16, encode = true)
    exerciseExhaustive16(ScalarFormat.BFloat16, encode = false)
  }

  it should "map binary32 special and seeded random patterns in both directions" in {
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
    val random = new Random(0x46534b32L)
    val patterns = (specials ++ Vector.fill(8192)(
      BigInt(random.nextInt().toLong & 0xffffffffL))).distinct

    Seq(true, false).foreach { encode =>
      test(new FramedFloatingSortableKeyDirectedHarness(
        ScalarFormat.binary32, lanes = 4, encode)) { dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)
        patterns.grouped(4).foreach { group =>
          pokeBeat(dut, group, 4, start = true, end = false)
          expectBeat(
            dut,
            group.map(value => map(value, ScalarFormat.binary32, encode)),
            4,
            start = true,
            end = false
          )
        }
      }
    }
  }

  it should "transform only the active prefix and canonicalize inactive outputs" in {
    supported.foreach { format =>
      val width = format.storageBits
      val mask = (BigInt(1) << width) - 1
      Seq(true, false).foreach { encode =>
        test(new FramedFloatingSortableKeyDirectedHarness(format, 4, encode)) {
          dut =>
            dut.io.in.valid.poke(true.B)
            dut.io.out.ready.poke(true.B)
            for {
              count <- 1 to 4
              start <- Seq(false, true)
              end <- Seq(false, true)
            } {
              val values = (0 until count).map { lane =>
                (BigInt(0x1357 + count * 17 + lane * 0x1111) & mask)
              }
              pokeBeat(dut, values, 4, start, end)
              expectBeat(
                dut,
                values.map(value => map(value, format, encode)),
                4,
                start,
                end
              )
            }
        }
      }
    }
  }

  private def exerciseRoundTrip(
      format: ScalarFormat,
      lanes: Int,
      encodeFirst: Boolean,
      seed: Long
  ): Unit = {
    val random = new Random(seed)
    val mask = (BigInt(1) << format.storageBits) - 1
    val beats = Vector.tabulate(257) { index =>
      val count = 1 + random.nextInt(lanes)
      val values = Vector.fill(count)(BigInt(random.nextLong()) & mask)
      (values, index % 7 == 0, index % 11 == 0)
    }

    test(new FramedFloatingSortableKeyRoundTripHarness(
      format, lanes, encodeFirst)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      var stalled: Option[(Vector[BigInt], Int, Boolean, Boolean)] = None

      while (received < beats.size && cycles < 10000) {
        if (!holding && sent < beats.size && random.nextInt(3) != 0) holding = true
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
        val outputValid = dut.io.out.valid.peek().litToBoolean

        stalled.foreach { previous =>
          assert(outputValid, "framed adapter withdrew a stalled output")
          val (samples, count, start, end) = previous
          assert(dut.io.out.bits.nSamples.peek().litValue == count)
          assert(dut.io.out.bits.frameStart.peek().litToBoolean == start)
          assert(dut.io.out.bits.frameEnd.peek().litToBoolean == end)
          for (lane <- 0 until lanes)
            assert(dut.io.out.bits.samples(lane).peek().litValue == samples(lane))
        }

        if (outputValid) {
          val (expected, start, end) = beats(received)
          dut.io.out.bits.nSamples.expect(expected.size.U)
          dut.io.out.bits.frameStart.expect(start.B)
          dut.io.out.bits.frameEnd.expect(end.B)
          for (lane <- 0 until lanes)
            dut.io.out.bits.samples(lane).expect(
              (if (lane < expected.size) expected(lane) else BigInt(0)).U)
          if (ready) {
            received += 1
            stalled = None
          } else {
            stalled = Some((
              Vector.tabulate(lanes)(lane =>
                dut.io.out.bits.samples(lane).peek().litValue),
              dut.io.out.bits.nSamples.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            ))
          }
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

  it should "round-trip source patterns and arbitrary key patterns under stalls" in {
    supported.zipWithIndex.foreach { case (format, index) =>
      Seq(1, 4).foreach { lanes =>
        exerciseRoundTrip(format, lanes, encodeFirst = true,
          seed = 0x52544500L + index * 17 + lanes)
        exerciseRoundTrip(format, lanes, encodeFirst = false,
          seed = 0x52544400L + index * 17 + lanes)
      }
    }
  }

  it should "assert on invalid counts and noncanonical inactive input lanes" in {
    def expectAssertion(
        count: Int,
        dirtyInactiveLane: Boolean,
        encode: Boolean
    ): Unit = {
      intercept[ChiselAssertionError] {
        test(new FramedFloatingSortableKeyDirectedHarness(
          ScalarFormat.binary16, lanes = 4, encode)) { dut =>
          dut.io.in.valid.poke(true.B)
          dut.io.out.ready.poke(true.B)
          dut.io.in.bits.nSamples.poke(count.U)
          dut.io.in.bits.frameStart.poke(true.B)
          dut.io.in.bits.frameEnd.poke(true.B)
          for (lane <- 0 until 4) {
            val inactive = lane >= count
            val value =
              if (dirtyInactiveLane && inactive && lane == 3) BigInt(1)
              else BigInt(0)
            dut.io.in.bits.samples(lane).poke(value.U)
          }
          dut.clock.step()
        }
      }
    }

    Seq(true, false).foreach { encode =>
      expectAssertion(count = 0, dirtyInactiveLane = false, encode)
      expectAssertion(count = 5, dirtyInactiveLane = false, encode)
      expectAssertion(count = 1, dirtyInactiveLane = true, encode)
    }
  }

  it should "reject invalid lane counts and unsupported formats at elaboration" in {
    val invalidFormats = Vector[ScalarFormat](
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.binary64,
      ScalarFormat.Fixed(16, 8, signed = true),
      null
    )
    invalidFormats.foreach { format =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingSortableKeyEncoder(format, lanes = 4))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingSortableKeyDecoder(format, lanes = 4))
      }
    }
    Seq(0, -1).foreach { lanes =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingSortableKeyEncoder(ScalarFormat.binary16, lanes))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedFloatingSortableKeyDecoder(ScalarFormat.binary16, lanes))
      }
    }
  }
}
