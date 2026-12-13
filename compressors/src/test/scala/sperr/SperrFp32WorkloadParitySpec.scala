/*
 * ReMoZ | sperr | SperrFp32WorkloadParitySpec
 *
 * - Match upstream bytes and reconstruction for all thirty-two tiles.
 */

package modularhwcomp.pipelines.sperr

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Complete selected SPERR hardware parity on both frozen FP32 workloads.
  *
  * Each workload is the frozen sequence of sixteen independent 16x16 tiles.
  * Every compressor tile must match the pinned upstream v0.8.5 stream, and
  * every hardware inverse tile must match the upstream reconstruction bits.
  */
class SperrFp32WorkloadParitySpec
    extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "the selected SPERR FP32 workload profile"

  private final case class Workload(id: String, key: String, dataset: Path)
  private final case class Tile(source: Vector[Int], stream: Vector[Int], restored: Vector[Int])

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val pwe = sys.env.getOrElse("MODULARHWCOMP_SPERR_PWE", "0.01").toDouble
  require(java.lang.Double.isFinite(pwe) && pwe > 0.0,
    s"MODULARHWCOMP_SPERR_PWE must be positive and finite, found $pwe")
  private val pweBits = BigInt(java.lang.Double.doubleToRawLongBits(pwe)) &
    ((BigInt(1) << 64) - 1)

  private def words32(path: Path): Vector[Int] = {
    val bytes = Files.readAllBytes(path)
    require((bytes.length & 3) == 0, s"unaligned FP32 file: $path")
    bytes.grouped(4).map(word =>
      (word(0) & 0xff) | ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) | ((word(3) & 0xff) << 24)).toVector
  }

  private def bytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def initialize(dut: SperrFp32PweCompressor256): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def initialize(dut: SperrFp32PweDecompressor256): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def compress(
      dut: SperrFp32PweCompressor256,
      tile: Tile,
      frameId: Int): Vector[Int] = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.pweBits.poke(pweBits.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    tile.source.zipWithIndex.foreach { case (word, index) =>
      dut.io.in.bits.samples(0).poke((word.toLong & 0xffffffffL).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 255).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
    dut.io.out.ready.poke(true.B)
    val observed = ArrayBuffer.empty[Int]
    var frameEndCount = 0
    var frameEndIndex = -1
    var done = false
    var cycles = 0
    while (!done) {
      if (dut.io.out.valid.peekBoolean()) {
        val index = observed.size
        observed += dut.io.out.bits.data.peek().litValue.toInt
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        if (dut.io.out.bits.frameEnd.peekBoolean()) {
          frameEndCount += 1
          frameEndIndex = index
        }
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(256.U)
        dut.io.result.bits.blockCount.expect(1.U)
        done = true
      }
      dut.clock.step()
      cycles += 1
      assert(cycles < 3000000, s"SPERR compressor timeout frame=$frameId")
    }
    val actual = observed.toVector
    val mismatch = actual.zip(tile.stream).indexWhere {
      case (left, right) => left != right
    }
    val debugDirectory = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SPERR_HARDWARE_DIR",
      "../evaluation/work/sperr_fp32_hardware_streams")).toAbsolutePath.normalize()
    Files.createDirectories(debugDirectory)
    Files.write(debugDirectory.resolve(f"frame_$frameId%04x.sperr"),
      actual.map(_.toByte).toArray)
    assert(frameEndCount == 1 && frameEndIndex == actual.size - 1,
      s"SPERR frameEnd mismatch frame=$frameId count=$frameEndCount index=$frameEndIndex bytes=${actual.size}")
    assert(actual.size == tile.stream.size,
      s"SPERR stream length mismatch frame=$frameId hardware=${actual.size} upstream=${tile.stream.size}")
    val mismatchDetails = if (mismatch < 0) "none" else
      s"hardware=${actual(mismatch)} upstream=${tile.stream(mismatch)}"
    assert(mismatch < 0,
      s"SPERR byte mismatch frame=$frameId index=$mismatch $mismatchDetails")
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    actual
  }

  private def decompress(
      dut: SperrFp32PweDecompressor256,
      stream: Vector[Int],
      expected: Vector[Int],
      frameId: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputBytes.poke(stream.size.U)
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
      if (dut.io.out.valid.peekBoolean()) {
        assert(outputPosition < expected.size)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.samples(0).expect(
          (expected(outputPosition).toLong & 0xffffffffL).U)
        dut.io.out.bits.frameStart.expect((outputPosition == 0).B)
        dut.io.out.bits.frameEnd.expect((outputPosition == 255).B)
        outputPosition += 1
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(stream.size.U)
        dut.io.result.bits.outputItems(0).expect(256.U)
        dut.io.result.bits.outputBytes(0).expect(1024.U)
        dut.io.result.bits.blockCount.expect(1.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += 1
      cycles += 1
      assert(cycles < 3000000, s"SPERR inverse timeout frame=$frameId")
    }
    inputPosition shouldBe stream.size
    outputPosition shouldBe expected.size
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "match upstream bytes and reconstruction for all thirty-two tiles" in {
    val oracleRoot = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SPERR_ORACLE_DIR",
      "../evaluation/work/sperr_fp32_workload_oracles")).toAbsolutePath.normalize()
    val outputPath = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SPERR_OUTPUT",
      "../evaluation/work/sperr_fp32_workload_parity.csv")).toAbsolutePath.normalize()
    val workloads = Vector(
      Workload("cesm.cldhgh.center4096", "cesm",
        root.resolve("data_files/Public_datasets/single_frames/cesm_atm_cldhgh_frame0000.dat")),
      Workload("hurricane.cloudf48.center4096", "hurricane",
        root.resolve("data_files/Public_datasets/single_frames/hurricane_isabel_cloud_f48_frame0000.dat")))
    val records = workloads.map { workload =>
      val source = words32(workload.dataset)
      require(source.size == 4096)
      val tiles = Vector.tabulate(16) { index =>
        val prefix = oracleRoot.resolve(workload.key).resolve(f"tile_$index%02d")
        Tile(source.slice(index * 256, index * 256 + 256),
          bytes(Paths.get(prefix.toString + ".sperr")),
          words32(Paths.get(prefix.toString + ".reconstructed.f32")))
      }
      workload -> tiles
    }

    val streams = ArrayBuffer.empty[Vector[Vector[Int]]]
    test(new SperrFp32PweCompressor256)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      records.zipWithIndex.foreach { case ((_, tiles), workloadIndex) =>
        streams += tiles.zipWithIndex.map { case (tile, tileIndex) =>
          compress(dut, tile, 0x800 + workloadIndex * 16 + tileIndex)
        }
      }
    }

    test(new SperrFp32PweDecompressor256)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      records.zip(streams).zipWithIndex.foreach {
        case (((_, tiles), workloadStreams), workloadIndex) =>
          tiles.zip(workloadStreams).zipWithIndex.foreach {
            case ((tile, stream), tileIndex) =>
              decompress(dut, stream, tile.restored,
                0x900 + workloadIndex * 16 + tileIndex)
          }
      }
    }

    Files.createDirectories(outputPath.getParent)
    val rows = records.zip(streams).map { case ((workload, tiles), observed) =>
      val oracleBytes = tiles.map(_.stream.size).sum
      val hardwareBytes = observed.map(_.size).sum
      Seq(workload.id, workload.dataset.toString, pwe, tiles.size, 4096, 16384,
        oracleBytes, hardwareBytes, true, true).mkString(",")
    }
    val text =
      "workload_id,dataset_path,configured_error_bound,tile_count,sample_count,source_bytes,oracle_bytes," +
      "hardware_bytes,hardware_stream_matches_oracle,inverse_matches_upstream\n" +
      rows.mkString("\n") + "\n"
    Files.write(outputPath, text.getBytes(StandardCharsets.UTF_8))
  }
}
