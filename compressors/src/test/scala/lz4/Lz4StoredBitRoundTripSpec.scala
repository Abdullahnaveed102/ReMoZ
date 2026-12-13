/*
 * ReMoZ | lz4 | Lz4StoredBitRoundTripSpec
 *
 * - Preserve binary16, bfloat16, and binary32 stored bits exactly.
 * - Preserve the six published integer profiles through the same stored-bit path.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class Lz4StoredBitRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4StoredBitRoundTrip"

  private val simulatorAnnotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0")))

  private def checkRoundTrip(
      format: ScalarFormat,
      patterns: Vector[BigInt],
      seed: Long
  ): Unit = {
    test(new Lz4StoredBitRoundTrip(
      scalarFormat = format,
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      tableEntries = 16,
      codecBytes = 4)).withAnnotations(simulatorAnnotations) { dut =>
        val random = new Random(seed)
        val sourceBytes = patterns.size * format.storageBits / 8

        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.result.ready.poke(false.B)

        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits,
          frameId = (seed & 0xffffL).toInt,
          inputItems = patterns.size,
          sourceItems = patterns.size,
          elementBits = format.storageBits,
          signed = ScalarFormat.signedData(format))
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
        var inputIndex = 0
        var inputHolding = false
        var heldOutput: Option[(BigInt, Boolean, Boolean)] = None
        var heldResult: Option[(BigInt, BigInt, BigInt)] = None
        var resultAccepted = false
        var cycles = 0

        while ((!resultAccepted || observed.size < patterns.size) &&
            cycles < 20000) {
          if (!inputHolding && inputIndex < patterns.size &&
              random.nextInt(3) != 0) inputHolding = true

          dut.io.in.valid.poke(inputHolding.B)
          if (inputIndex < patterns.size) {
            ProtocolTestUtils.pokeSampleBeat(
              dut.io.in.bits,
              patterns(inputIndex),
              start = inputIndex == 0,
              end = inputIndex == patterns.size - 1)
          }

          val outputReady = random.nextInt(4) != 0
          val resultReady = random.nextInt(3) != 0
          dut.io.out.ready.poke(outputReady.B)
          dut.io.result.ready.poke(resultReady.B)

          val inputFire = inputHolding &&
            dut.io.in.ready.peek().litToBoolean
          val outputValid = dut.io.out.valid.peek().litToBoolean

          heldOutput.foreach { held =>
            assert(outputValid, "reserved scalar output was withdrawn")
            val current = (
              dut.io.out.bits.samples(0).peek().litValue,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean)
            assert(current == held, "scalar output changed under backpressure")
          }

          if (outputValid) {
            dut.io.out.bits.nSamples.expect(1.U)
            val current = (
              dut.io.out.bits.samples(0).peek().litValue,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean)
            if (outputReady) {
              observed += current
              heldOutput = None
            } else heldOutput = Some(current)
          }

          val resultValid = dut.io.result.valid.peek().litToBoolean
          heldResult.foreach { held =>
            assert(resultValid, "terminal result was withdrawn")
            val current = (
              dut.io.result.bits.inputItems.peek().litValue,
              dut.io.result.bits.outputItems(0).peek().litValue,
              dut.io.result.bits.outputBytes(0).peek().litValue)
            assert(current == held, "terminal result changed under backpressure")
          }
          if (resultValid) {
            assert(observed.size == patterns.size,
              "result preceded acceptance of the final scalar")
            dut.io.result.bits.status.expect(StreamStatus.Success)
            dut.io.result.bits.inputItems.expect(patterns.size.U)
            dut.io.result.bits.outputItems(0).expect(patterns.size.U)
            dut.io.result.bits.outputBytes(0).expect(sourceBytes.U)
            val current = (
              dut.io.result.bits.inputItems.peek().litValue,
              dut.io.result.bits.outputItems(0).peek().litValue,
              dut.io.result.bits.outputBytes(0).peek().litValue)
            if (resultReady) {
              resultAccepted = true
              heldResult = None
            } else heldResult = Some(current)
          }

          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            inputHolding = false
          }
          cycles += 1
        }

        assert(cycles < 20000, s"${format.canonicalName} timed out")
        assert(inputIndex == patterns.size)
        assert(resultAccepted)
        assert(observed.map(_._1).toVector == patterns)
        assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == observed.size - 1)
        })
    }
  }

  it should "preserve binary16, bfloat16, and binary32 stored bits exactly" in {
    checkRoundTrip(
      ScalarFormat.binary16,
      Vector(0x0000, 0x8000, 0x0001, 0x3c00, 0x7c00, 0xfc00,
        0x7e00, 0x7c01, 0xfe55, 0x7fff).map(BigInt(_)),
      0x1600a11L)
    checkRoundTrip(
      ScalarFormat.BFloat16,
      Vector(0x0000, 0x8000, 0x0001, 0x3f80, 0x7f80, 0xff80,
        0x7fc0, 0x7f81, 0xffc5, 0x7fff).map(BigInt(_)),
      0xbf00a11L)
    checkRoundTrip(
      ScalarFormat.binary32,
      Vector("00000000", "80000000", "00000001", "3f800000",
        "7f800000", "ff800000", "7fc00000", "7f800001",
        "ffc12345", "7fffffff").map(BigInt(_, 16)),
      0x3200a11L)
  }

  it should "preserve the six published integer profiles through the same stored-bit path" in {
    val patterns8 = Vector(0x00, 0x01, 0x7f, 0x80, 0xfe, 0xff)
      .map(BigInt(_))
    val patterns16 = Vector(0x0000, 0x0001, 0x00ff, 0x7fff, 0x8000, 0xffff)
      .map(BigInt(_))
    val patterns32 = Vector(
      "00000000", "00000001", "0000ffff", "7fffffff",
      "80000000", "ffffffff", "89abcdef", "fedcba98"
    ).map(BigInt(_, 16))
    checkRoundTrip(ScalarFormat.UInt(8), patterns8, 0x0100a11L)
    checkRoundTrip(ScalarFormat.SInt(8), patterns8, 0x0200a11L)
    checkRoundTrip(ScalarFormat.UInt(16), patterns16, 0x1100a11L)
    checkRoundTrip(ScalarFormat.SInt(16), patterns16, 0x1200a11L)
    checkRoundTrip(ScalarFormat.UInt(32), patterns32, 0x2100a11L)
    checkRoundTrip(ScalarFormat.SInt(32), patterns32, 0x2200a11L)
    checkRoundTrip(ScalarFormat.Fixed(16, 8, signed = true), patterns16,
      0x1300a11L)
    checkRoundTrip(
      ScalarFormat.Opaque(16, "modularhwcomp.test-payload.raw"),
      patterns16,
      0x1400a11L)
  }

  it should "complete an empty scalar frame without inventing an output beat" in {
    test(new Lz4StoredBitRoundTrip(
      ScalarFormat.binary16, maxFrameBytes = 64, tableEntries = 16))
      .withAnnotations(simulatorAnnotations) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.result.ready.poke(true.B)
        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits,
          frameId = 77,
          inputItems = 0,
          sourceItems = 0,
          elementBits = 16,
          signed = false)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean && cycles < 2000) {
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 2000, "empty stored-bit frame timed out")
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(0.U)
        dut.io.result.bits.outputItems(0).expect(0.U)
        dut.io.result.bits.outputBytes(0).expect(0.U)
        dut.io.out.valid.expect(false.B)
    }
  }
}
