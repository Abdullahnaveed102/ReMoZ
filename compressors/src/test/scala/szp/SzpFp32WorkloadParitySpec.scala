/*
 * ReMoZ | szp | SzpFp32WorkloadParitySpec
 *
 * - Match upstream bytes and reconstruction on both complete frames.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/** Complete selected-profile SZp parity on both frozen FP32 workloads.
  *
  * Each 4,096-sample workload is one non-random-access upstream frame. The
  * hardware compressor must emit the pinned software bytes exactly, and the
  * hardware inverse must reproduce every upstream-reconstructed FP32 bit.
  */
class SzpFp32WorkloadParitySpec
    extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "the selected SZp FP32 workload profile"

  private final case class Workload(
      id: String,
      key: String,
      source: Vector[Int],
      stream: Vector[Int],
      restored: Vector[Int],
      dataset: Path)

  private final case class Measurement(
      configurationCycles: Int,
      operationCycles: Int,
      firstOutputCycle: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      sourceGapCycles: Int,
      sourceBackpressureCycles: Int,
      sinkStallCycles: Int,
      inputAcceptanceIntervals: Vector[Int]) {
    val totalFrameCycles: Int = configurationCycles + operationCycles
    val configToFirstOutputCycles: Int = configurationCycles + firstOutputCycle
    val inputIntervalHistogram: String = inputAcceptanceIntervals
      .groupMapReduce(identity)(_ => 1)(_ + _)
      .toVector.sortBy(_._1)
      .map { case (interval, count) => s"$interval:$count" }
      .mkString(";")
  }

  private final case class Encoded(
      bytes: Vector[Int],
      measurement: Measurement)

  private val root = Paths.get("..").toAbsolutePath.normalize()
  private val errorBound = sys.env.get("MODULARHWCOMP_SZP_ERROR_BOUND")
    .map(_.toFloat).getOrElse(0.001f)
  require(java.lang.Float.isFinite(errorBound) && errorBound > 0.0f,
    s"SZp FP32 error bound must be positive and finite: $errorBound")
  private val errorBoundBits =
    BigInt(java.lang.Float.floatToRawIntBits(errorBound)) & 0xffffffffL
  private val stallPolicy = sys.env.getOrElse(
    "MODULARHWCOMP_SZP_STALL_POLICY", "always_ready")
  require(Set("always_ready", "deterministic_stalls").contains(stallPolicy),
    s"unsupported SZp FP32 stall policy: $stallPolicy")
  private val useDeterministicStalls = stallPolicy == "deterministic_stalls"
  private val useSingleStageConverter = sys.env
    .get("MODULARHWCOMP_SZP_SINGLE_STAGE_CONVERTER")
    .contains("1")
  // Default preserves historical scalar-byte experiments. R81 explicitly
  // selects four lanes to exercise the exact production route constructors.
  private val byteLanes = sys.env.get("MODULARHWCOMP_SZP_BYTE_LANES")
    .map(_.toInt).getOrElse(1)
  require(Set(1, 4).contains(byteLanes))

  private def words32(path: Path): Vector[Int] = {
    val bytes = Files.readAllBytes(path)
    require((bytes.length & 3) == 0, s"unaligned FP32 file: $path")
    bytes.grouped(4).map(word =>
      (word(0) & 0xff) | ((word(1) & 0xff) << 8) |
        ((word(2) & 0xff) << 16) | ((word(3) & 0xff) << 24)).toVector
  }

  private def bytes(path: Path): Vector[Int] =
    Files.readAllBytes(path).toVector.map(_ & 0xff)

  private def initialize(dut: SzpFp32Compressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def initialize(dut: SzpFp32Decompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def configureCompressor(
      dut: SzpFp32Compressor,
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
      dut: SzpFp32Compressor,
      workload: Workload,
      frameId: Int): Encoded = {
    configureCompressor(dut, frameId, workload.source.size)
    dut.io.cfg.valid.poke(true.B)
    var configurationCycles = 0
    while (!dut.io.cfg.ready.peekBoolean()) {
      dut.clock.step()
      configurationCycles += 1
    }
    dut.clock.step()
    configurationCycles += 1
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    val observed = ArrayBuffer.empty[Int]
    var inputPosition = 0
    var frameEndCount = 0
    var frameEndIndex = -1
    var cycles = 0
    var done = false
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var sourceGapCycles = 0
    var sourceBackpressureCycles = 0
    var sinkStallCycles = 0
    val inputAcceptanceCycles = ArrayBuffer.empty[Int]
    while (!done) {
      val sourceHasData = inputPosition < workload.source.size
      val offerAllowed = !useDeterministicStalls || cycles % 5 != 1
      val offer = sourceHasData && offerAllowed
      val outputReady = !useDeterministicStalls ||
        (cycles % 7 != 3 && cycles % 11 != 5)
      dut.io.out.ready.poke(outputReady.B)
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(
          (workload.source(inputPosition).toLong & 0xffffffffL).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (inputPosition == workload.source.size - 1).B)
      }
      val inputReady = dut.io.in.ready.peekBoolean()
      val inputTake = offer && inputReady
      val transferCycle = cycles + 1
      if (sourceHasData && !offerAllowed) sourceGapCycles += 1
      if (offer && !inputReady) sourceBackpressureCycles += 1
      if (inputTake) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
        inputAcceptanceCycles += transferCycle
      }
      val outputValid = dut.io.out.valid.peekBoolean()
      val outputTake = outputValid && outputReady
      if (outputValid && !outputReady) sinkStallCycles += 1
      if (outputTake) {
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        val index = observed.size
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        assert(count >= 1 && count <= byteLanes)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        val data = dut.io.out.bits.data.peek().litValue
        for (lane <- 0 until count) observed += ((data >> (lane * 8)) & 255).toInt
        assert((data >> (count * 8)) == 0, "inactive byte lanes must be zero")
        if (dut.io.out.bits.frameEnd.peekBoolean()) {
          frameEndCount += 1
          frameEndIndex = observed.size - 1
        }
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.source.size.U)
        dut.io.result.bits.outputBytes(0).expect(observed.size.U)
        dut.io.result.bits.blockCount.expect(64.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += 1
      cycles += 1
      assert(cycles < 3000000, s"SZp compressor timeout frame=$frameId")
    }
    inputPosition shouldBe workload.source.size
    frameEndCount shouldBe 1
    frameEndIndex shouldBe observed.size - 1
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    val actual = observed.toVector
    val mismatch = actual.zip(workload.stream).indexWhere {
      case (left, right) => left != right
    }
    assert(actual.size == workload.stream.size,
      s"SZp length mismatch frame=$frameId hardware=${actual.size} oracle=${workload.stream.size}")
    val details = if (mismatch < 0) "none" else
      s"hardware=${actual(mismatch)} oracle=${workload.stream(mismatch)}"
    assert(mismatch < 0,
      s"SZp byte mismatch frame=$frameId index=$mismatch $details")
    val hardwareRoot = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZP_HARDWARE_DIR",
      "../evaluation/work/szp_fp32_hardware_streams")).toAbsolutePath.normalize()
    Files.createDirectories(hardwareRoot)
    Files.write(hardwareRoot.resolve(s"${workload.key}.szp"),
      actual.map(_.toByte).toArray)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    Encoded(actual, Measurement(
      configurationCycles,
      cycles,
      firstOutputCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1,
      sourceGapCycles,
      sourceBackpressureCycles,
      sinkStallCycles,
      inputAcceptanceCycles.sliding(2).map(pair => pair(1) - pair(0)).toVector
    ))
  }

  private def configureInverse(
      dut: SzpFp32Decompressor,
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
      dut: SzpFp32Decompressor,
      workload: Workload,
      stream: Vector[Int],
      frameId: Int): Measurement = {
    configureInverse(dut, frameId, stream.size, workload.restored.size)
    dut.io.cfg.valid.poke(true.B)
    var configurationCycles = 0
    while (!dut.io.cfg.ready.peekBoolean()) {
      dut.clock.step()
      configurationCycles += 1
    }
    dut.clock.step()
    configurationCycles += 1
    dut.io.cfg.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    var inputPosition = 0
    var outputPosition = 0
    var cycles = 0
    var done = false
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var sourceGapCycles = 0
    var sourceBackpressureCycles = 0
    var sinkStallCycles = 0
    val inputAcceptanceCycles = ArrayBuffer.empty[Int]
    while (!done) {
      val sourceHasData = inputPosition < stream.size
      val offerAllowed = !useDeterministicStalls || cycles % 5 != 1
      val offer = sourceHasData && offerAllowed
      val count = math.min(byteLanes, stream.size - inputPosition)
      val outputReady = !useDeterministicStalls ||
        (cycles % 7 != 3 && cycles % 11 != 5)
      dut.io.out.ready.poke(outputReady.B)
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        val packed = (0 until count).foldLeft(BigInt(0)) { (word, lane) =>
          word | (BigInt(stream(inputPosition + lane)) << (lane * 8))
        }
        dut.io.in.bits.data.poke(packed.U)
        dut.io.in.bits.nBytes.poke(count.U)
        dut.io.in.bits.frameStart.poke((inputPosition == 0).B)
        dut.io.in.bits.frameEnd.poke((inputPosition + count == stream.size).B)
      }
      val inputReady = dut.io.in.ready.peekBoolean()
      val inputTake = offer && inputReady
      val transferCycle = cycles + 1
      if (sourceHasData && !offerAllowed) sourceGapCycles += 1
      if (offer && !inputReady) sourceBackpressureCycles += 1
      if (inputTake) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
        inputAcceptanceCycles += transferCycle
      }
      val outputValid = dut.io.out.valid.peekBoolean()
      val outputTake = outputValid && outputReady
      if (outputValid && !outputReady) sinkStallCycles += 1
      if (outputTake) {
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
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
        dut.io.result.bits.blockCount.expect(64.U)
        done = true
      }
      dut.clock.step()
      if (inputTake) inputPosition += count
      cycles += 1
      assert(cycles < 3000000, s"SZp inverse timeout frame=$frameId")
    }
    inputPosition shouldBe stream.size
    outputPosition shouldBe workload.restored.size
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    Measurement(
      configurationCycles,
      cycles,
      firstOutputCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1,
      sourceGapCycles,
      sourceBackpressureCycles,
      sinkStallCycles,
      inputAcceptanceCycles.sliding(2).map(pair => pair(1) - pair(0)).toVector
    )
  }

  it should "match upstream bytes and reconstruction on both complete frames" in {
    val oracleRoot = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZP_ORACLE_DIR",
      "../evaluation/results/exp2_szp_fp32_always_ready_20260923/oracles")).toAbsolutePath.normalize()
    val outputPath = Paths.get(sys.env.getOrElse(
      "MODULARHWCOMP_SZP_OUTPUT",
      "../evaluation/work/szp_fp32_workload_parity.csv")).toAbsolutePath.normalize()
    val inputs = Vector(
      ("cesm.cldhgh.center4096", "cesm", "cesm_atm_cldhgh_frame0000.dat"),
      ("hurricane.cloudf48.center4096", "hurricane",
        "hurricane_isabel_cloud_f48_frame0000.dat"))
    val workloads = inputs.map { case (id, key, file) =>
      val dataset = root.resolve("data_files/Public_datasets/single_frames").resolve(file)
      val source = words32(dataset)
      val stream = bytes(oracleRoot.resolve(s"$key.szp"))
      val restored = words32(oracleRoot.resolve(s"$key.reconstructed.f32"))
      require(source.size == 4096 && restored.size == 4096)
      Workload(id, key, source, stream, restored, dataset)
    }

    val streams = ArrayBuffer.empty[Encoded]
    test(new SzpFp32Compressor(
      maxFrameSamples = 4096,
      outBytes = byteLanes,
      useSingleStageQuantizerConverter = useSingleStageConverter))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      workloads.zipWithIndex.foreach { case (workload, index) =>
        streams += compress(dut, workload, 0xa00 + index)
      }
    }

    val inverseMeasurements = ArrayBuffer.empty[Measurement]
    test(new SzpFp32Decompressor(maxFrameSamples = 4096, inBytes = byteLanes))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      workloads.zip(streams).zipWithIndex.foreach {
        case ((workload, encoded), index) =>
          inverseMeasurements += decompress(dut, workload, encoded.bytes, 0xb00 + index)
      }
    }

    Files.createDirectories(outputPath.getParent)
    val rows = workloads.zip(streams).zip(inverseMeasurements).map {
      case ((workload, encoded), inverse) =>
        val forward = encoded.measurement
        Seq(
          workload.id, workload.dataset.toString, 4096, 16384,
          workload.stream.size, encoded.bytes.size, true, true, stallPolicy,
          forward.configurationCycles, forward.operationCycles, forward.totalFrameCycles,
          forward.configToFirstOutputCycles, forward.inputSpanCycles, forward.outputSpanCycles,
          forward.sourceGapCycles, forward.sourceBackpressureCycles, forward.sinkStallCycles,
          forward.inputIntervalHistogram,
          inverse.configurationCycles, inverse.operationCycles, inverse.totalFrameCycles,
          inverse.configToFirstOutputCycles, inverse.inputSpanCycles, inverse.outputSpanCycles,
          inverse.sourceGapCycles, inverse.sourceBackpressureCycles, inverse.sinkStallCycles,
          inverse.inputIntervalHistogram, byteLanes, useSingleStageConverter
        ).mkString(",")
    }
    val text =
      "workload_id,dataset_path,sample_count,source_bytes,oracle_bytes," +
      "hardware_bytes,hardware_stream_matches_oracle,inverse_matches_oracle,stall_policy," +
      "compressor_configuration_cycles,compressor_operation_cycles,compressor_total_frame_cycles," +
      "compressor_config_to_first_output_cycles,compressor_input_span_cycles,compressor_output_span_cycles," +
      "compressor_source_gap_cycles,compressor_source_backpressure_cycles,compressor_sink_stall_cycles," +
      "compressor_input_interval_histogram," +
      "inverse_configuration_cycles,inverse_operation_cycles,inverse_total_frame_cycles," +
      "inverse_config_to_first_output_cycles,inverse_input_span_cycles,inverse_output_span_cycles," +
      "inverse_source_gap_cycles,inverse_source_backpressure_cycles,inverse_sink_stall_cycles," +
      "inverse_input_interval_histogram,byte_lanes,single_stage_quantizer_converter\n" +
      rows.mkString("\n") + "\n"
    Files.write(outputPath, text.getBytes(StandardCharsets.UTF_8))
  }
}
