/*
 * ReMoZ | alp | AlpFp32WorkloadParitySpec
 *
 * - Match independent bytes and invert both frozen FP32 frames.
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

/** Complete selected-profile parity on the two frozen FP32 workloads.
  *
  * Oracle streams are generated outside this test by the independent Python
  * ALP profile.  The emitted compressor must reproduce every oracle byte and
  * the emitted inverse must recover every original binary32 bit pattern.
  */
class AlpFp32WorkloadParitySpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "the selected ALP FP32 workload profile"

  private final case class Workload(
      id: String,
      dataset: Path,
      oracle: Path,
      frameId: Int)

  private def root: Path = Paths.get("..").toAbsolutePath.normalize()

  private def loadWords(path: Path): Vector[Int] = {
    val bytes = Files.readAllBytes(path)
    require(bytes.length == 4096 * 4, s"expected one 4096-sample FP32 frame: $path")
    bytes.grouped(4).map { word =>
      (word(0) & 0xff) |
        ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) |
        ((word(3) & 0xff) << 24)
    }.toVector
  }

  private def loadBytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def issueConfig(
      dut: AlpFp32FrameCompressor4096,
      frameId: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(4096.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def issueConfig(
      dut: AlpFp32FrameDecompressor4096,
      frameId: Int,
      byteCount: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(byteCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(4096.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def initialize(dut: AlpFp32FrameCompressor4096): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def initialize(dut: AlpFp32FrameDecompressor4096): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def compress(
      dut: AlpFp32FrameCompressor4096,
      samples: Vector[Int],
      oracle: Vector[Int],
      frameId: Int): Vector[Int] = {
    issueConfig(dut, frameId)
    dut.io.out.ready.poke(false.B)
    var inputPosition = 0
    var cycles = 0
    while (inputPosition < samples.size) {
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke((samples(inputPosition).toLong & 0xffffffffL).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
      dut.io.in.bits.frameEnd.poke((inputPosition == samples.size - 1).B)
      val take = dut.io.in.ready.peekBoolean()
      dut.clock.step()
      if (take) inputPosition += 1
      cycles += 1
      assert(cycles < 100000)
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
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(4096.U)
        dut.io.result.bits.outputItems(0).expect(oracle.size.U)
        dut.io.result.bits.outputBytes(0).expect(oracle.size.U)
        dut.io.result.bits.blockCount.expect(4.U)
        done = true
      }
      dut.clock.step()
      cycles += 1
      assert(cycles < 3000000)
    }
    observed.toVector shouldBe oracle
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    dut.io.cfg.ready.expect(true.B)
    observed.toVector
  }

  private def decompress(
      dut: AlpFp32FrameDecompressor4096,
      bytes: Vector[Int],
      expected: Vector[Int],
      frameId: Int): Unit = {
    issueConfig(dut, frameId, bytes.size)
    dut.io.out.ready.poke(true.B)
    var inputPosition = 0
    var outputPosition = 0
    var cycles = 0
    var done = false
    while (!done) {
      val offer = inputPosition < bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(bytes(inputPosition).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke((inputPosition == bytes.size - 1).B)
      }
      val inputTake = offer && dut.io.in.ready.peekBoolean()
      if (dut.io.out.valid.peekBoolean()) {
        assert(outputPosition < expected.size)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.samples(0).expect(
          (expected(outputPosition).toLong & 0xffffffffL).U)
        dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
        dut.io.out.bits.frameEnd.expect((outputPosition == expected.size - 1).B)
        outputPosition += 1
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(4096.U)
        dut.io.result.bits.outputBytes(0).expect(16384.U)
        dut.io.result.bits.blockCount.expect(4.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += 1
      cycles += 1
      assert(cycles < 4000000)
    }
    inputPosition shouldBe bytes.size
    outputPosition shouldBe expected.size
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    dut.io.cfg.ready.expect(true.B)
  }

  it should "match independent bytes and invert both frozen FP32 frames" in {
    val oracleDirectory = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_ALP_ORACLE_DIR",
      "../evaluation/work/alp_fp32_oracles")).toAbsolutePath.normalize()
    val outputPath = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_ALP_OUTPUT",
      "../evaluation/work/alp_fp32_workload_parity.csv")).toAbsolutePath.normalize()
    val workloads = Vector(
      Workload(
        "cesm.cldhgh.center4096",
        root.resolve("data_files/Public_datasets/single_frames/cesm_atm_cldhgh_frame0000.dat"),
        oracleDirectory.resolve("cesm.alp1"),
        0x7a0),
      Workload(
        "hurricane.cloudf48.center4096",
        root.resolve("data_files/Public_datasets/single_frames/hurricane_isabel_cloud_f48_frame0000.dat"),
        oracleDirectory.resolve("hurricane.alp1"),
        0x7a1))
    val records = workloads.map(workload =>
      (workload, loadWords(workload.dataset), loadBytes(workload.oracle)))

    val streams = ArrayBuffer.empty[Vector[Int]]
    test(new AlpFp32FrameCompressor4096)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      records.foreach { case (workload, samples, oracle) =>
        streams += compress(dut, samples, oracle, workload.frameId)
      }
    }

    test(new AlpFp32FrameDecompressor4096)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      records.zip(streams).foreach {
        case ((workload, samples, _), stream) =>
          decompress(dut, stream, samples, workload.frameId + 0x10)
      }
    }

    Files.createDirectories(outputPath.getParent)
    val rows = records.zip(streams).map {
      case ((workload, samples, oracle), stream) =>
        Seq(workload.id, workload.dataset.toString, samples.size, samples.size * 4,
          oracle.size, stream.size, true, true).mkString(",")
    }
    val text =
      "workload_id,dataset_path,sample_count,source_bytes,oracle_bytes,hardware_bytes," +
      "hardware_stream_matches_oracle,inverse_exact\n" + rows.mkString("\n") + "\n"
    Files.write(outputPath, text.getBytes(StandardCharsets.UTF_8))
  }
}
