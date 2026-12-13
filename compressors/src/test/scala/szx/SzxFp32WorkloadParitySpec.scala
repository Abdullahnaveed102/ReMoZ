/*
 * ReMoZ | szx | SzxFp32WorkloadParitySpec
 *
 * - Match upstream bytes and reconstruction on both complete frames.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Complete selected-profile SZx parity on both frozen FP32 workloads.
  *
  * Each 4,096-sample input is one serial 128-sample-block frame. Hardware must
  * reproduce the selected SZx 1.1 stream and its reconstructed FP32 words.
  */
class SzxFp32WorkloadParitySpec
    extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "the selected SZx FP32 workload profile"

  private final case class Workload(
      id: String,
      key: String,
      source: Vector[Int],
      stream: Vector[Int],
      restored: Vector[Int],
      dataset: Path)

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val errorBound = sys.env.get("MODULARHWCOMP_SZX_ERROR_BOUND")
    .map(_.toFloat).getOrElse(0.001f)
  require(java.lang.Float.isFinite(errorBound) && errorBound > 0.0f,
    s"SZx FP32 error bound must be positive and finite: $errorBound")
  private val errorBoundBits =
    BigInt(java.lang.Float.floatToRawIntBits(errorBound)) & 0xffffffffL

  private def words32(path: Path): Vector[Int] = {
    val payload = Files.readAllBytes(path)
    require((payload.length & 3) == 0, s"unaligned FP32 file: $path")
    payload.grouped(4).map(word =>
      (word(0) & 0xff) | ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) | ((word(3) & 0xff) << 24)).toVector
  }

  private def bytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def initialize(dut: SzxFp32Compressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def initialize(dut: SzxFp32Decompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configureCompressor(
      dut: SzxFp32Compressor,
      frameId: Int,
      count: Int): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(1.U)
    dut.io.cfg.bits.frame.frameId.poke(frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(count.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(count.U)
    dut.io.cfg.bits.frame.elementBits.poke(32.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.errorBoundBits.poke(errorBoundBits.U)
  }

  private def compress(
      dut: SzxFp32Compressor,
      workload: Workload,
      frameId: Int): Vector[Int] = {
    configureCompressor(dut, frameId, workload.source.size)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    val observed = ArrayBuffer.empty[Int]
    var inputPosition = 0
    var frameEndCount = 0
    var frameEndIndex = -1
    var cycles = 0
    var done = false
    while (!done) {
      val offer = inputPosition < workload.source.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(
          (workload.source(inputPosition).toLong & 0xffffffffL).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (inputPosition == workload.source.size - 1).B)
      }
      val inputTake = offer && dut.io.in.ready.peekBoolean()
      dut.io.error.valid.expect(false.B)
      if (dut.io.out.valid.peekBoolean()) {
        val index = observed.size
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        observed += dut.io.out.bits.data.peek().litValue.toInt
        if (dut.io.out.bits.frameEnd.peekBoolean()) {
          frameEndCount += 1
          frameEndIndex = index
        }
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.source.size.U)
        dut.io.result.bits.outputBytes(0).expect(observed.size.U)
        dut.io.result.bits.blockCount.expect(32.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += 1
      cycles += 1
      assert(cycles < 3000000, s"SZx compressor timeout frame=$frameId")
    }
    inputPosition shouldBe workload.source.size
    frameEndCount shouldBe 1
    frameEndIndex shouldBe observed.size - 1
    val actual = observed.toVector
    val mismatch = actual.zip(workload.stream).indexWhere {
      case (left, right) => left != right
    }
    assert(actual.size == workload.stream.size,
      s"SZx length mismatch frame=$frameId hardware=${actual.size} oracle=${workload.stream.size}")
    val details = if (mismatch < 0) "none" else
      s"hardware=${actual(mismatch)} oracle=${workload.stream(mismatch)}"
    assert(mismatch < 0,
      s"SZx byte mismatch frame=$frameId index=$mismatch $details")
    val hardwareRoot = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZX_HARDWARE_DIR",
      "../evaluation/work/szx_fp32_hardware_streams")).toAbsolutePath.normalize()
    Files.createDirectories(hardwareRoot)
    Files.write(hardwareRoot.resolve(s"${workload.key}.szx"),
      actual.map(_.toByte).toArray)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    actual
  }

  private def configureInverse(
      dut: SzxFp32Decompressor,
      frameId: Int,
      streamBytes: Int,
      sampleCount: Int): Unit = {
    dut.io.cfg.bits.contractVersion.poke(1.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(streamBytes.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sampleCount.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
  }

  private def decompress(
      dut: SzxFp32Decompressor,
      workload: Workload,
      stream: Vector[Int],
      frameId: Int): Unit = {
    configureInverse(dut, frameId, stream.size, workload.restored.size)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    var inputPosition = 0
    var outputPosition = 0
    var cycles = 0
    var done = false
    while (!done) {
      val offer = inputPosition < stream.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(stream(inputPosition).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke((inputPosition == stream.size - 1).B)
      }
      val inputTake = offer && dut.io.in.ready.peekBoolean()
      dut.io.error.valid.expect(false.B)
      if (dut.io.out.valid.peekBoolean()) {
        assert(outputPosition < workload.restored.size)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.samples(0).expect(
          (workload.restored(outputPosition).toLong & 0xffffffffL).U)
        dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
        dut.io.out.bits.frameEnd.expect(
          (outputPosition == workload.restored.size - 1).B)
        outputPosition += 1
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(stream.size.U)
        dut.io.result.bits.outputItems(0).expect(workload.restored.size.U)
        dut.io.result.bits.outputBytes(0).expect((workload.restored.size * 4).U)
        dut.io.result.bits.blockCount.expect(32.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += 1
      cycles += 1
      assert(cycles < 3000000, s"SZx inverse timeout frame=$frameId")
    }
    inputPosition shouldBe stream.size
    outputPosition shouldBe workload.restored.size
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "match upstream bytes and reconstruction on both complete frames" in {
    val oracleRoot = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZX_ORACLE_DIR",
      "../evaluation/work/szx_fp32_workload_oracles")).toAbsolutePath.normalize()
    val outputPath = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZX_OUTPUT",
      "../evaluation/work/szx_fp32_workload_parity.csv")).toAbsolutePath.normalize()
    val inputs = Vector(
      ("cesm.cldhgh.center4096", "cesm", "cesm_atm_cldhgh_frame0000.dat"),
      ("hurricane.cloudf48.center4096", "hurricane",
        "hurricane_isabel_cloud_f48_frame0000.dat"))
    val workloads = inputs.map { case (id, key, file) =>
      val dataset = root.resolve("data_files/Public_datasets/single_frames").resolve(file)
      val source = words32(dataset)
      val stream = bytes(oracleRoot.resolve(s"$key.szx"))
      val restored = words32(oracleRoot.resolve(s"$key.reconstructed.f32"))
      require(source.size == 4096 && restored.size == 4096)
      Workload(id, key, source, stream, restored, dataset)
    }

    val streams = ArrayBuffer.empty[Vector[Int]]
    test(new SzxFp32Compressor(4096))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      workloads.zipWithIndex.foreach { case (workload, index) =>
        streams += compress(dut, workload, 0xc00 + index)
      }
    }

    test(new SzxFp32Decompressor(4096))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      workloads.zip(streams).zipWithIndex.foreach {
        case ((workload, stream), index) =>
          decompress(dut, workload, stream, 0xd00 + index)
      }
    }

    Files.createDirectories(outputPath.getParent)
    val rows = workloads.zip(streams).map { case (workload, observed) =>
      Seq(workload.id, workload.dataset.toString, 4096, 16384,
        workload.stream.size, observed.size, true, true).mkString(",")
    }
    val text =
      "workload_id,dataset_path,sample_count,source_bytes,oracle_bytes," +
      "hardware_bytes,hardware_stream_matches_oracle,inverse_matches_oracle\n" +
      rows.mkString("\n") + "\n"
    Files.write(outputPath, text.getBytes(StandardCharsets.UTF_8))
  }
}
