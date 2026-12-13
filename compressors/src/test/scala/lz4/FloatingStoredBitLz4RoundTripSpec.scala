/*
 * ReMoZ | lz4 | FloatingStoredBitLz4RoundTripSpec
 *
 * - Preserve binary16, bfloat16, and binary32 special encodings exactly.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.adapters.{
  ScalarFormatLittleEndian,
  ScalarFormatLittleEndianParser,
  ScalarFormatLittleEndianSerializer
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only lossless composition for floating stored bits.
  *
  * No stage performs floating-point arithmetic: the typed boundary serializes
  * an exact representation, LZ4 operates on raw bytes, and the inverse parser
  * restores the same representation including every NaN payload.
  */
private class FloatingStoredBitLz4RoundTripHarness(
    format: ScalarFormat,
    maxFrameBytes: Int = 64
) extends Module {
  private val sampleBits = ScalarFormatLittleEndian.requireSupported(format)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
    val transportError = Output(Bool())
  })

  private val serializer = Module(new ScalarFormatLittleEndianSerializer(format))
  private val compressor = Module(new Lz4SimpleIntCompressor(
    maxFrameBytes = maxFrameBytes,
    tokenLiteralBytes = 8,
    tableEntries = 16,
    outBytes = 4,
    useDirectTokenBlockSerializer = true
  ))
  private val decompressor = Module(new Lz4SimpleIntDecompressor(
    maxFrameBytes = maxFrameBytes,
    tokenLiteralBytes = 8,
    inBytes = 4,
    registerParserInput = true,
    useDirectTokenParser = true
  ))
  private val parser = Module(new ScalarFormatLittleEndianParser(format))

  serializer.io.in <> io.in
  compressor.io.in <> serializer.io.out
  decompressor.io.in <> compressor.io.out
  parser.io.in <> decompressor.io.out
  io.out <> parser.io.out

  compressor.io.cfg.valid := io.cfg.valid && decompressor.io.cfg.ready
  compressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.valid := io.cfg.valid && compressor.io.cfg.ready
  decompressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.bits.inputCountKnown := false.B
  decompressor.io.cfg.bits.inputItemCount := 0.U
  io.cfg.ready := compressor.io.cfg.ready && decompressor.io.cfg.ready

  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
  io.transportError := serializer.io.error.valid || parser.io.error.valid
}

class FloatingStoredBitLz4RoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the typed scalar -> raw-byte LZ4 -> typed scalar path"

  private val binary16Patterns = Vector(
    0x0000, 0x8000, 0x0001, 0x8001, 0x3c00, 0xc000,
    0x7c00, 0xfc00, 0x7e00, 0x7c01, 0xfe55, 0x7fff
  ).map(BigInt(_))

  private val bfloat16Patterns = Vector(
    0x0000, 0x8000, 0x0001, 0x8001, 0x3f80, 0xc000,
    0x7f80, 0xff80, 0x7fc0, 0x7f81, 0xffc5, 0x7fff
  ).map(BigInt(_))

  private val binary32Patterns = Vector(
    "00000000", "80000000", "00000001", "80000001", "3f800000",
    "c0200000", "7f800000", "ff800000", "7fc00000", "7f800001",
    "ffc12345", "7fffffff"
  ).map(BigInt(_, 16))

  private def check(
      format: ScalarFormat,
      patterns: Vector[BigInt],
      seed: Long
  ): Unit = {
    test(new FloatingStoredBitLz4RoundTripHarness(format)).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
        val random = new Random(seed)
        val sourceBytes = patterns.size * (format.storageBits / 8)

        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)

        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits,
          frameId = (seed & 0xffffL).toInt,
          inputItems = sourceBytes,
          sourceItems = sourceBytes,
          elementBits = 8,
          signed = false
        )
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
        var inputIndex = 0
        var sourceHolding = false
        var compressorDone = false
        var decompressorDone = false
        var stalledOutput: Option[(BigInt, Boolean, Boolean)] = None
        var cycles = 0

        while (
          (!compressorDone || !decompressorDone || observed.size < patterns.size) &&
            cycles < 20000
        ) {
          if (!sourceHolding && inputIndex < patterns.size && random.nextInt(3) != 0)
            sourceHolding = true

          dut.io.in.valid.poke(sourceHolding.B)
          if (inputIndex < patterns.size) {
            ProtocolTestUtils.pokeSampleBeat(
              dut.io.in.bits,
              patterns(inputIndex),
              start = inputIndex == 0,
              end = inputIndex == patterns.size - 1
            )
          }

          val sinkReady = random.nextInt(4) != 0
          dut.io.out.ready.poke(sinkReady.B)
          val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
          val outputValid = dut.io.out.valid.peek().litToBoolean

          stalledOutput.foreach { held =>
            assert(outputValid, "stored-bit path withdrew a reserved output")
            val current = (
              dut.io.out.bits.samples(0).peek().litValue,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            )
            assert(current == held, "stored-bit path changed an output under stall")
          }

          if (outputValid) {
            dut.io.out.bits.nSamples.expect(1.U)
            val current = (
              dut.io.out.bits.samples(0).peek().litValue,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            )
            if (sinkReady) {
              observed += current
              stalledOutput = None
            } else stalledOutput = Some(current)
          }

          if (dut.io.compressorResult.valid.peek().litToBoolean) {
            dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.compressorResult.bits.inputItems.expect(sourceBytes.U)
            compressorDone = true
          }
          if (dut.io.decompressorResult.valid.peek().litToBoolean) {
            dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.decompressorResult.bits.outputItems(0).expect(sourceBytes.U)
            decompressorDone = true
          }
          dut.io.transportError.expect(false.B)

          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            sourceHolding = false
          }
          cycles += 1
        }

        assert(cycles < 20000, s"${format.canonicalName} LZ4 round trip timed out")
        assert(inputIndex == patterns.size)
        assert(compressorDone && decompressorDone)
        assert(observed.map(_._1).toVector == patterns)
        assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == observed.size - 1)
        })
    }
  }

  it should "preserve binary16, bfloat16, and binary32 special encodings exactly" in {
    check(ScalarFormat.binary16, binary16Patterns, 0x16124c34L)
    check(ScalarFormat.BFloat16, bfloat16Patterns, 0xbf124c34L)
    check(ScalarFormat.binary32, binary32Patterns, 0x32124c34L)
  }
}
