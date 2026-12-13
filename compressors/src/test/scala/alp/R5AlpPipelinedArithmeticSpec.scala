/*
 * ReMoZ | alp | R5AlpPipelinedArithmeticSpec
 *
 * - Preserve exact ALP1 bytes and record matched frame cycles.
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * R5 matched whole-frame experiment for ALP's interchangeable exact
  * arithmetic services.
  *
  * Both architectures receive the same two retained scientific frames and
  * must reproduce the independently generated upstream-compatible ALP1 bytes.
  * The cycle count starts with command acceptance and ends when FrameResult is
  * observed; no output or input stalls are injected into this rate comparison.
  */
class R5AlpPipelinedArithmeticSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "ALP's matched iterative and pipelined arithmetic alternatives"

  private final case class Workload(
      id: String,
      dataset: Path,
      oracle: Path,
      frameId: Int)
  private final case class Record(
      architecture: String,
      workload: String,
      sourceBytes: Int,
      outputBytes: Int,
      cycles: Long)

  private def root: Path = Paths.get("..").toAbsolutePath.normalize()

  private def loadWords(path: Path): Vector[Int] = {
    val bytes = Files.readAllBytes(path)
    require(bytes.length == 4096 * 4,
      s"expected one 4096-sample FP32 frame: $path")
    bytes.grouped(4).map { word =>
      (word(0) & 0xff) |
        ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) |
        ((word(3) & 0xff) << 24)
    }.toVector
  }

  private def loadBytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def initialize(dut: AlpFp32FrameCompressor4096): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def runFrame(
      dut: AlpFp32FrameCompressor4096,
      workload: Workload,
      samples: Vector[Int],
      oracle: Vector[Int]): Long = {
    var cycles = 0L
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(workload.frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(4096.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) {
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    cycles += 1
    dut.io.cfg.valid.poke(false.B)

    var inputPosition = 0
    while (inputPosition < samples.size) {
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke(
        (samples(inputPosition).toLong & 0xffffffffL).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
      dut.io.in.bits.frameEnd.poke((inputPosition == samples.size - 1).B)
      val accepted = dut.io.in.ready.peekBoolean()
      dut.clock.step()
      cycles += 1
      if (accepted) inputPosition += 1
      assert(cycles < 4000000L)
    }
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    val observed = ArrayBuffer.empty[Int]
    var done = false
    while (!done) {
      if (dut.io.out.valid.peekBoolean()) {
        val position = observed.size
        observed += dut.io.out.bits.data.peek().litValue.toInt
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((position == 0).B)
        dut.io.out.bits.frameEnd.expect((position == oracle.size - 1).B)
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(4096.U)
        dut.io.result.bits.outputBytes(0).expect(oracle.size.U)
        dut.io.result.bits.blockCount.expect(4.U)
        done = true
      }
      dut.clock.step()
      cycles += 1
      assert(cycles < 4000000L)
    }
    observed.toVector shouldBe oracle
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    dut.io.cfg.ready.expect(true.B)
    cycles
  }

  it should "preserve exact ALP1 bytes and record matched frame cycles" in {
    val oracleDirectory = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_ALP_ORACLE_DIR",
      "../evaluation/results/p6_hardware_parity_alp_20260923/oracle_streams"))
      .toAbsolutePath.normalize()
    val outputPath = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_R5_ALP_OUTPUT",
      "../evaluation/work/r5_alp_matched_cycles.csv"))
      .toAbsolutePath.normalize()
    val workloads = Vector(
      Workload(
        "cesm.cldhgh.center4096",
        root.resolve(
          "data_files/Public_datasets/single_frames/cesm_atm_cldhgh_frame0000.dat"),
        oracleDirectory.resolve("cesm.alp1"),
        0x7b0),
      Workload(
        "hurricane.cloudf48.center4096",
        root.resolve(
          "data_files/Public_datasets/single_frames/hurricane_isabel_cloud_f48_frame0000.dat"),
        oracleDirectory.resolve("hurricane.alp1"),
        0x7b1))
    val records = workloads.map(workload =>
      (workload, loadWords(workload.dataset), loadBytes(workload.oracle)))
    val results = ArrayBuffer.empty[Record]

    Vector(
      ("iterative", false),
      ("pipelined-multiply", true)).foreach { case (architecture, pipelined) =>
      test(new AlpFp32FrameCompressor4096(
        usePipelinedArithmetic = pipelined,
        usePipelinedAddSubtract = false))
        .withAnnotations(Seq(
          VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(0)
        initialize(dut)
        records.foreach { case (workload, samples, oracle) =>
          val cycles = runFrame(dut, workload, samples, oracle)
          results += Record(
            architecture,
            workload.id,
            samples.size * 4,
            oracle.size,
            cycles)
          println(
            s"R5_ALP_RESULT|architecture=$architecture|workload=${workload.id}" +
              s"|bytes=${oracle.size}|cycles=$cycles|exact=true")
        }
      }
    }

    Files.createDirectories(outputPath.getParent)
    val header =
      "architecture,workload_id,source_bytes,output_bytes,cycles,exact_stream\n"
    val rows = results.map { record =>
      Seq(
        record.architecture,
        record.workload,
        record.sourceBytes,
        record.outputBytes,
        record.cycles,
        true).mkString(",")
    }.mkString("\n")
    Files.write(outputPath, (header + rows + "\n").getBytes(StandardCharsets.UTF_8))
  }
}
