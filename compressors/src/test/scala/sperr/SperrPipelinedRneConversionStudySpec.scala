/*
 * ReMoZ | sperr | SperrPipelinedRneConversionStudySpec
 *
 * - Preserve official bytes and record matched complete cycles.
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Matched complete-compressor evidence for the reusable RNE converter choice. */
class SperrPipelinedRneConversionStudySpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private final case class Observation(
      architecture: String,
      totalCycles: Int,
      firstOutputCycles: Int,
      stream: Vector[Int])

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val sourcePath = root.resolve(
    "compressors/00_original/SPERR/test_data/16x16.float")
  private val oraclePath = root.resolve(
    "evaluation/results/sperr_fp32_2d_reference_20260906/official_16x16_pwe_0p01.sperr")
  private val outputPath = root.resolve(
    "evaluation/results/step2_binary64_rne_converter_architecture_study_20260929/complete_cycle_results.csv")
  private val pweBits = BigInt(java.lang.Double.doubleToRawLongBits(0.01)) &
    ((BigInt(1) << 64) - 1)

  private def words32(path: java.nio.file.Path): Vector[BigInt] = {
    val buffer = ByteBuffer.wrap(Files.readAllBytes(path))
      .order(ByteOrder.LITTLE_ENDIAN)
    Vector.fill(buffer.remaining() / 4)(
      BigInt(buffer.getInt()) & 0xffffffffL)
  }
  private val source = words32(sourcePath)
  private val oracle = Files.readAllBytes(oraclePath).map(_ & 0xff).toVector

  private def run(
      dut: SperrFp32PweCompressor256,
      architecture: String): Observation = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()

    var cycles = 0
    dut.io.cfg.bits.frameId.poke(0x521.U)
    dut.io.cfg.bits.pweBits.poke(pweBits.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) {
      dut.clock.step(); cycles += 1
    }
    dut.clock.step(); cycles += 1
    dut.io.cfg.valid.poke(false.B)

    source.zipWithIndex.foreach { case (word, index) =>
      dut.io.in.bits.samples(0).poke(word.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == source.size - 1).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) {
        dut.clock.step(); cycles += 1
      }
      dut.clock.step(); cycles += 1
      dut.io.in.valid.poke(false.B)
    }

    val observed = ArrayBuffer.empty[Int]
    var firstOutput = 0
    var done = false
    while (!done && cycles < 3000000) {
      if (dut.io.out.valid.peekBoolean()) {
        if (firstOutput == 0) firstOutput = cycles + 1
        observed += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(256.U)
        dut.io.result.bits.outputBytes(0).expect(oracle.size.U)
        done = true
      }
      dut.clock.step(); cycles += 1
    }
    assert(done, s"$architecture complete compressor timed out")
    assert(observed.toVector == oracle,
      s"$architecture did not preserve the official SPERR stream")
    Observation(architecture, cycles, firstOutput, observed.toVector)
  }

  behavior of "complete SPERR pipelined-RNE substitution"

  it should "preserve official bytes and record matched complete cycles" in {
    var baseline: Observation = null
    var pipelined: Observation = null
    test(new SperrFp32PweCompressor256)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      baseline = run(dut, "iterative-baseline")
    }
    test(new SperrFp32PweCompressor256(
      usePipelinedRneConversion = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      pipelined = run(dut, "three-stage-pipelined")
    }

    assert(baseline.stream == pipelined.stream)
    assert(pipelined.totalCycles < baseline.totalCycles,
      s"baseline=${baseline.totalCycles} pipelined=${pipelined.totalCycles}")
    Files.createDirectories(outputPath.getParent)
    val rows = Vector(baseline, pipelined).map { observation =>
      val rate = 256.0 / observation.totalCycles
      s"${observation.architecture},256,${observation.stream.size}," +
        s"${observation.totalCycles},${observation.firstOutputCycles},$rate,true"
    }
    val text =
      "architecture,samples,output_bytes,total_cycles,first_output_cycles," +
      "samples_per_cycle,official_stream_match\n" + rows.mkString("\n") + "\n"
    Files.write(outputPath, text.getBytes(StandardCharsets.UTF_8))
  }
}
