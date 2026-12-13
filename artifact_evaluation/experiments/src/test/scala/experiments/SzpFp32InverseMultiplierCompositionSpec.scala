/*
 * ReMoZ | experiments | SzpFp32InverseMultiplierCompositionSpec
 *
 * - Preserve both retained complete frames and record matched cycles.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.pipelines.szp.SzpFp32Decompressor
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Complete-codec comparison of the two contract-compatible FP32 multiplier
  * architectures available to the selected upstream SZp inverse.
  *
  * Both variants consume the same retained upstream bytes and must reconstruct
  * the same upstream FP32 words. The only elaboration-time difference is the
  * multiplier used by SzpFp32Dequantizer. Two consecutive workloads are run
  * under always-ready and deterministic-stall sink policies so cycle counts,
  * first-output latency, and backpressure exposure are measured at the complete
  * inverse boundary rather than inferred from the standalone arithmetic slot.
  */
class SzpFp32InverseMultiplierCompositionSpec
    extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "complete SZp FP32 inverse multiplier substitution"

  private final case class Workload(
      id: String,
      stream: Vector[Int],
      restored: Vector[Int])

  private final case class Measurement(
      variant: String,
      workload: String,
      sinkPolicy: String,
      samples: Int,
      compressedBytes: Int,
      totalCycles: Int,
      firstOutputCycle: Int,
      sourceStallCycles: Int,
      sinkStallCycles: Int)

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val oracleRoot = root.resolve(
    "evaluation/results/p6_hardware_parity_szp_20260923/oracles")

  private def bytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def words32(path: Path): Vector[Int] = {
    val payload = Files.readAllBytes(path)
    require((payload.length & 3) == 0, s"unaligned FP32 file: $path")
    payload.grouped(4).map(word =>
      (word(0) & 0xff) | ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) | ((word(3) & 0xff) << 24)).toVector
  }

  private val workloads = Vector("cesm", "hurricane").map { id =>
    val stream = bytes(oracleRoot.resolve(s"$id.szp"))
    val restored = words32(oracleRoot.resolve(s"$id.reconstructed.f32"))
    require(restored.size == 4096, s"$id must retain exactly 4096 reconstructed samples")
    Workload(id, stream, restored)
  }

  private def initialize(dut: SzpFp32Decompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SzpFp32Decompressor,
      frameId: Int,
      workload: Workload): Unit = {
    dut.io.cfg.bits.contractVersion.poke(1.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(workload.stream.size.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(workload.restored.size.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def runFrame(
      dut: SzpFp32Decompressor,
      variant: String,
      workload: Workload,
      frameId: Int,
      stalledSink: Boolean): Measurement = {
    configure(dut, frameId, workload)

    var inputPosition = 0
    var outputPosition = 0
    var cycles = 0
    var firstOutputCycle = -1
    var sourceStallCycles = 0
    var sinkStallCycles = 0
    var done = false
    while (!done) {
      val offer = inputPosition < workload.stream.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(workload.stream(inputPosition).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (inputPosition + 1 == workload.stream.size).B)
      }

      val outputReady = !stalledSink ||
        (cycles % 7 != 3 && cycles % 11 != 5)
      dut.io.out.ready.poke(outputReady.B)

      val inputTake = offer && dut.io.in.ready.peekBoolean()
      if (offer && !inputTake) sourceStallCycles += 1
      if (dut.io.out.valid.peekBoolean() && !outputReady) sinkStallCycles += 1

      if (dut.io.out.valid.peekBoolean() && outputReady) {
        assert(outputPosition < workload.restored.size)
        if (firstOutputCycle < 0) firstOutputCycle = cycles
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.samples(0).expect(
          (workload.restored(outputPosition).toLong & 0xffffffffL).U)
        dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
        dut.io.out.bits.frameEnd.expect(
          (outputPosition + 1 == workload.restored.size).B)
        outputPosition += 1
      }

      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.stream.size.U)
        dut.io.result.bits.outputItems(0).expect(workload.restored.size.U)
        dut.io.result.bits.blockCount.expect(64.U)
        done = true
      } else {
        dut.clock.step()
        if (inputTake) inputPosition += 1
        cycles += 1
        assert(cycles < 1000000,
          s"SZp inverse timeout variant=$variant workload=" + workload.id)
      }
    }

    inputPosition shouldBe workload.stream.size
    outputPosition shouldBe workload.restored.size
    firstOutputCycle should be >= 0
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)

    Measurement(
      variant = variant,
      workload = workload.id,
      sinkPolicy = if (stalledSink) "deterministic_stalls" else "always_ready",
      samples = workload.restored.size,
      compressedBytes = workload.stream.size,
      totalCycles = cycles,
      firstOutputCycle = firstOutputCycle,
      sourceStallCycles = sourceStallCycles,
      sinkStallCycles = sinkStallCycles)
  }

  private def runVariant(
      usePipelined: Boolean,
      variant: String): Vector[Measurement] = {
    val measured = ArrayBuffer.empty[Measurement]
    test(new SzpFp32Decompressor(
      maxFrameSamples = 4096,
      inBytes = 1,
      usePipelinedDequantizerMultiplier = usePipelined))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        initialize(dut)
        var nextFrameId = if (usePipelined) 0xd00 else 0xc00
        Seq(false, true).foreach { stalled =>
          workloads.foreach { workload =>
            measured += runFrame(
              dut, variant, workload, nextFrameId, stalled)
            nextFrameId += 1
          }
        }
      }
    measured.toVector
  }

  it should "preserve both retained complete frames and record matched cycles" in {
    val baseline = runVariant(
      usePipelined = false, variant = "iterative_baseline")
    val treatment = runVariant(
      usePipelined = true, variant = "pipelined_treatment")
    val measurements = baseline ++ treatment

    measurements.size shouldBe 8
    measurements.foreach { row =>
      row.samples shouldBe 4096
      row.totalCycles should be > 0
      row.firstOutputCycle should be >= 0
      println(("SZP_FP32_INVERSE_MULTIPLIER_RESULT" +:
        Seq(row.variant, row.workload, row.sinkPolicy, row.samples,
          row.compressedBytes, row.totalCycles, row.firstOutputCycle,
          row.sourceStallCycles, row.sinkStallCycles)).mkString(","))
    }

    val outputPath = Paths.get(sys.env.getOrElse(
      "SZP_FP32_INVERSE_MULTIPLIER_RESULT_PATH",
      "../evaluation/results/" +
        "szp_fp32_inverse_multiplier_comparison_20260923/" +
        "functional_cycles.csv")).toAbsolutePath.normalize()
    Files.createDirectories(outputPath.getParent)
    val header =
      "variant,workload,sink_policy,samples,compressed_bytes,total_cycles," +
      "first_output_cycle,source_stall_cycles,sink_stall_cycles\n"
    val rows = measurements.map { row =>
      Seq(row.variant, row.workload, row.sinkPolicy, row.samples,
        row.compressedBytes, row.totalCycles, row.firstOutputCycle,
        row.sourceStallCycles, row.sinkStallCycles).mkString(",")
    }.mkString("\n")
    Files.write(outputPath,
      (header + rows + "\n").getBytes(StandardCharsets.UTF_8))
  }
}
