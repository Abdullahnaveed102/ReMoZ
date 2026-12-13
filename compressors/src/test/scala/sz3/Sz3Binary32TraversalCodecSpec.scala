/*
 * ReMoZ | sz3 | Sz3Binary32TraversalCodecSpec
 *
 * - Match the independent visit/quantization oracle and round trip under stalls.
 * - Reject zero negative and nonfinite binary32 error bounds.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private final class Sz3Binary32TraversalRoundTripHarness(
    val maxSamples: Int = 32
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Sz3Binary32TraversalCodecConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val denseEnable = Input(Bool())
    val rawEnable = Input(Bool())
    val out = Decoupled(new SampleBeat(1, 32))
    val compressorResult = Decoupled(new FrameResult(2))
    val decompressorResult = Decoupled(new FrameResult(1))
    val denseTap = Valid(new Sz3QuantizationIndex)
    val rawTap = Valid(new Sz3UnpredictableValue)
  })

  private val compressor = Module(new Sz3Binary32TraversalCompressor(
    maxSamples = maxSamples,
    useRegisteredVisitHandoff = true
  ))
  private val decompressor = Module(new Sz3Binary32TraversalDecompressor(
    maxSamples = maxSamples,
    useRegisteredVisitHandoff = true
  ))

  compressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.bits := io.cfg.bits
  compressor.io.cfg.valid := io.cfg.valid && decompressor.io.cfg.ready
  decompressor.io.cfg.valid := io.cfg.valid && compressor.io.cfg.ready
  io.cfg.ready := compressor.io.cfg.ready && decompressor.io.cfg.ready
  compressor.io.in <> io.in

  decompressor.io.index.bits := compressor.io.index.bits
  decompressor.io.index.valid := compressor.io.index.valid && io.denseEnable
  compressor.io.index.ready := decompressor.io.index.ready && io.denseEnable
  io.denseTap.valid := compressor.io.index.fire
  io.denseTap.bits := compressor.io.index.bits

  decompressor.io.unpredictable.bits := compressor.io.unpredictable.bits
  decompressor.io.unpredictable.valid :=
    compressor.io.unpredictable.valid && io.rawEnable
  compressor.io.unpredictable.ready :=
    decompressor.io.unpredictable.ready && io.rawEnable
  io.rawTap.valid := compressor.io.unpredictable.fire
  io.rawTap.bits := compressor.io.unpredictable.bits

  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

object Sz3Binary32TraversalOracle {
  final case class Visit(current: Int, first: Int, second: Int, kind: Int)
  final case class Reference(
      reconstructed: Vector[Long],
      indices: Vector[Int],
      raw: Vector[Long]
  )

  def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL
  def float(bits: Long): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)
  private def finite(bits: Long): Boolean =
    ((bits >>> 23) & 0xffL) != 0xffL
  private def ceilLog2(value: Int): Int =
    if (value <= 1) 0 else 32 - Integer.numberOfLeadingZeros(value - 1)

  def visits(sampleCount: Int): Vector[Visit] = {
    val result = ArrayBuffer(Visit(0, 0, 0, 0))
    for (level <- ceilLog2(sampleCount) to 1 by -1) {
      val stride = 1 << (level - 1)
      val blockSpan = 32 * stride
      val blockCount = (sampleCount - 1) / blockSpan + 1
      for (block <- 0 until blockCount) {
        val begin = block * blockSpan
        val end = math.min(begin + blockSpan, sampleCount - 1)
        val points = (end - begin) / stride + 1
        var point = 1
        while (point + 1 < points) {
          val current = begin + point * stride
          result += Visit(current, current - stride, current + stride, 1)
          point += 2
        }
        if (points % 2 == 0) {
          val current = begin + (points - 1) * stride
          if (points < 4) result += Visit(current, current - stride, 0, 2)
          else result += Visit(
            current, current - 3 * stride, current - stride, 3)
        }
      }
    }
    assert(result.size == sampleCount)
    result.toVector
  }

  private def add(a: Long, b: Long): Long = bits(float(a) + float(b))
  private def multiply(a: Long, b: Long): Long = bits(float(a) * float(b))
  private def prediction(visit: Visit, reconstructed: Array[Long]): Long =
    visit.kind match {
      case 0 => 0L
      case 1 => multiply(add(reconstructed(visit.first),
        reconstructed(visit.second)), 0x3f000000L)
      case 2 => reconstructed(visit.first)
      case 3 => add(
        multiply(reconstructed(visit.first), 0xbf000000L),
        multiply(reconstructed(visit.second), 0x3fc00000L)
      )
    }

  private def exponent(bits: Long): Int = ((bits >>> 23) & 0xffL).toInt
  private def magnitude(bits: Long): BigInt = {
    val exp = exponent(bits)
    val fraction = BigInt(bits & 0x7fffffL)
    if (exp == 0) fraction
    else ((BigInt(1) << 23) | fraction) << (exp - 1)
  }
  private def signedValue(bits: Long): BigInt = {
    val mag = magnitude(bits)
    if ((bits & 0x80000000L) != 0) -mag else mag
  }
  private def within(original: Long, candidate: Long, bound: Long): Boolean =
    (signedValue(original) - signedValue(candidate)).abs <= magnitude(bound)

  private def quantize(
      original: Long,
      predicted: Long,
      errorBound: Long
  ): (Int, Long, Option[Long]) = {
    def raw = (0, original & 0xffffffffL, Some(original & 0xffffffffL))
    if (!finite(original) || !finite(predicted)) return raw
    val difference = bits(float(original) - float(predicted))
    if (!finite(difference)) return raw
    val quotientBits = bits(Math.abs(float(difference)) / float(errorBound))
    if (!finite(quotientBits)) return raw
    val quotient = float(quotientBits)
    if (quotient < 0.0f || quotient >= 131072.0f) return raw
    val rawIndex = quotient.toLong + 1L
    if (rawIndex >= 65536L) return raw
    val half = rawIndex >> 1
    val negative = (difference & 0x80000000L) != 0
    val index = if (negative) 32768 - half.toInt else 32768 + half.toInt
    val coefficient = if (negative) -2L * half else 2L * half
    val displacement = bits(coefficient.toFloat * float(errorBound))
    if (!finite(displacement)) return raw
    val candidate = bits(float(predicted) + float(displacement))
    if (!finite(candidate) || !within(original, candidate, errorBound)) raw
    else (index, candidate, None)
  }

  def apply(
      samples: Vector[Long],
      errorBound: Long,
      maxPredictableIndices: Int = 0
  ): Reference = {
    require(maxPredictableIndices >= 0)
    val reconstructed = Array.fill(samples.size)(0L)
    val indices = ArrayBuffer.empty[Int]
    val raw = ArrayBuffer.empty[Long]
    val predictablePalette = ArrayBuffer.empty[Int]
    visits(samples.size).foreach { visit =>
      val original = samples(visit.current)
      val predicted = prediction(visit, reconstructed)
      val quantized = quantize(original, predicted, errorBound)
      val encoded =
        if (quantized._1 == 0 || maxPredictableIndices == 0 ||
            predictablePalette.contains(quantized._1)) {
          quantized
        } else if (predictablePalette.size < maxPredictableIndices) {
          predictablePalette += quantized._1
          quantized
        } else {
          (0, original & 0xffffffffL, Some(original & 0xffffffffL))
        }
      indices += encoded._1
      reconstructed(visit.current) = encoded._2
      encoded._3.foreach(raw += _)
    }
    Reference(reconstructed.toVector, indices.toVector, raw.toVector)
  }
}

class Sz3Binary32TraversalCodecSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the typed binary32 SZ3 traversal pair"

  it should "match the independent visit/quantization oracle and round trip under stalls" in {
    test(new Sz3Binary32TraversalRoundTripHarness(32)).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0"))
    )) { dut =>
      dut.clock.setTimeout(0)
      val bits = Sz3Binary32TraversalOracle.bits _
      val random = new Random(0x533346503332L)
      val frames = Vector(
        (91, bits(0.25f), Vector(bits(1.25f))),
        (92, bits(0.5f), Vector(
          bits(2.0f), bits(3.25f), bits(-1.5f), bits(9.0f), bits(2.25f))),
        (93, bits(1.0f), Vector.tabulate(11)(index =>
          bits((index * index - 13 * index + 7).toFloat / 3.0f))),
        (94, bits(0.125f), Vector(
          bits(1.0f), 0x7fc12345L, bits(-2.0f), 0x80000000L,
          0x00000001L, bits(4.5f))),
        (95, bits(0.25f), Vector(
          bits(2.0f), bits(3.25f), bits(-1.5f), bits(9.0f),
          0x7fc12345L, 0x00000001L))
      )

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.denseEnable.poke(false.B)
      dut.io.rawEnable.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)
      dut.clock.step()

      frames.foreach { case (frameId, bound, samples) =>
        val expected = Sz3Binary32TraversalOracle(samples, bound)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(samples.size.U)
        dut.io.cfg.bits.errorBoundBits.poke(bound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        var sent = 0
        var dense = 0
        var raw = 0
        var received = 0
        var compressorDone = false
        var decompressorDone = false
        var holding = false
        var cycles = 0
        while ((!compressorDone || !decompressorDone ||
            received < samples.size) && cycles < 20000) {
          if (!holding && sent < samples.size && random.nextBoolean())
            holding = true
          dut.io.in.valid.poke(holding.B)
          if (holding) {
            dut.io.in.bits.samples(0).poke(samples(sent).U)
            dut.io.in.bits.nSamples.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
          }
          dut.io.denseEnable.poke(random.nextBoolean().B)
          dut.io.rawEnable.poke(random.nextBoolean().B)
          dut.io.out.ready.poke(random.nextBoolean().B)
          dut.io.compressorResult.ready.poke(random.nextBoolean().B)
          dut.io.decompressorResult.ready.poke(random.nextBoolean().B)

          val sourceFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          val denseFire = dut.io.denseTap.valid.peek().litToBoolean
          val rawFire = dut.io.rawTap.valid.peek().litToBoolean
          val outputFire = dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
          val compressorResultFire =
            dut.io.compressorResult.valid.peek().litToBoolean &&
              dut.io.compressorResult.ready.peek().litToBoolean
          val decompressorResultFire =
            dut.io.decompressorResult.valid.peek().litToBoolean &&
              dut.io.decompressorResult.ready.peek().litToBoolean

          if (denseFire) {
            dut.io.denseTap.bits.quantIndex.expect(expected.indices(dense).U)
            dut.io.denseTap.bits.frameStart.expect((dense == 0).B)
            dut.io.denseTap.bits.frameEnd.expect(
              (dense == expected.indices.size - 1).B)
          }
          if (rawFire)
            dut.io.rawTap.bits.value.expect(expected.raw(raw).U)
          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(expected.reconstructed(received).U)
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect((received == 0).B)
            dut.io.out.bits.frameEnd.expect(
              (received == samples.size - 1).B)
          }
          if (dut.io.compressorResult.valid.peek().litToBoolean) {
            dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.compressorResult.bits.inputItems.expect(samples.size.U)
            dut.io.compressorResult.bits.outputItems(0).expect(samples.size.U)
            dut.io.compressorResult.bits.outputItems(1).expect(expected.raw.size.U)
          }
          if (dut.io.decompressorResult.valid.peek().litToBoolean) {
            dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.decompressorResult.bits.outputItems(0).expect(samples.size.U)
          }

          dut.clock.step()
          if (sourceFire) { sent += 1; holding = false }
          if (denseFire) dense += 1
          if (rawFire) raw += 1
          if (outputFire) received += 1
          if (compressorResultFire) compressorDone = true
          if (decompressorResultFire) decompressorDone = true
          cycles += 1
        }
        assert(cycles < 20000)
        assert(sent == samples.size)
        assert(dense == expected.indices.size)
        assert(raw == expected.raw.size)
        assert(received == samples.size)
        assert(compressorDone && decompressorDone)
        dut.io.in.valid.poke(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject zero negative and nonfinite binary32 error bounds" in {
    test(new Sz3Binary32TraversalCompressor(maxSamples = 8)).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0"))
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.index.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      Vector(0L, 0x80000000L, 0xbf800000L, 0x7f800000L, 0x7fc12345L)
        .foreach { bound =>
          dut.io.cfg.bits.frameId.poke(3.U)
          dut.io.cfg.bits.sampleCount.poke(2.U)
          dut.io.cfg.bits.errorBoundBits.poke(bound.U)
          dut.io.cfg.valid.poke(true.B)
          dut.io.cfg.ready.expect(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
          dut.io.result.valid.expect(true.B)
          dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
          dut.clock.step()
        }
    }
  }
}
