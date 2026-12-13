/*
 * ReMoZ | boh | BlockOffsetHuffmanCycleCharacterizationSpec
 *
 * - Measure exact representative-frame chunks.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import modularhwcomp.testutil.RepresentativeFrameData
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Gated cycle/rate evidence for the selected lossless `BOH1` production pair.
  *
  * The independent Python reference writes one expected stream per requested
  * dataset chunk before this test starts. The compressor must match those
  * bytes exactly, including its compressed-versus-raw decision, serialized
  * tree, and entropy padding. Only then are the bytes supplied to a separately
  * instantiated validating hardware inverse and checked sample for sample.
  *
  * Inputs are continuously offered and outputs are never stalled, so the
  * reported spans characterize the selected implementation rather than a
  * randomized testbench. Dataset chunks are loaded by index to keep each JVM
  * bounded while still permitting complete-frame aggregation.
  */
class BlockOffsetHuffmanCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected BlockOffsetHuffman compressor and decompressor"

  private val MaxValues = 4096
  private val SampleBits = 16
  private val BlockSize = 64
  private val MaxLeaves = 128
  private val MaxCodeBits = 32
  private val BusBytes = 4
  private val StallPolicy = sys.env.getOrElse(
    "BLOCKOFFSETHUFFMAN_STALL_POLICY", "always_ready")
  require(Set("always_ready", "deterministic_stalls").contains(StallPolicy),
    s"unsupported BOH1 stall policy: $StallPolicy")
  private val UseDeterministicStalls = StallPolicy == "deterministic_stalls"
  private val HistogramArchitecture = sys.env.getOrElse(
    "BLOCKOFFSETHUFFMAN_HISTOGRAM_ARCHITECTURE", "grouped16")
  require(Set("iterative", "pipelined", "grouped4", "grouped8", "grouped16")
      .contains(HistogramArchitecture),
    s"unsupported BOH1 histogram architecture: $HistogramArchitecture")
  private val UseIterativeHistogram = HistogramArchitecture == "iterative"
  private val UseGroupedHistogram = HistogramArchitecture.startsWith("grouped")
  private val HistogramGroupSize =
    if (UseGroupedHistogram) HistogramArchitecture.stripPrefix("grouped").toInt
    else 8

  private case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      expectedBytes: Vector[Int],
      datasetChunkIndex: Int,
      datasetChunkCount: Int,
      sourceStartElement: Long
  )

  private case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      sourceGapCycles: Int,
      sourceBackpressureCycles: Int,
      sinkStallCycles: Int,
      phaseCycles: Vector[Int] = Vector.empty
  )

  private case class Encoded(
      workload: Workload,
      bytes: Vector[Int],
      measurement: Measurement
  )

  private def littleEndian(bytes: Vector[Int], start: Int, count: Int): Long =
    (0 until count).foldLeft(0L) { case (value, index) =>
      value | ((bytes(start + index).toLong & 0xffL) << (8 * index))
    }

  private lazy val workloads: Seq[Workload] = {
    val datasetPath = sys.env.getOrElse(
      "BLOCKOFFSETHUFFMAN_DATASET_PATH",
      throw new IllegalArgumentException(
        "BLOCKOFFSETHUFFMAN_DATASET_PATH is required"))
    val oracleDir = Paths.get(sys.env.getOrElse(
      "BLOCKOFFSETHUFFMAN_ORACLE_DIR",
      throw new IllegalArgumentException(
        "BLOCKOFFSETHUFFMAN_ORACLE_DIR is required")))
    val chunkValues = sys.env.get("BLOCKOFFSETHUFFMAN_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues <= MaxValues,
      s"dataset chunks must contain at most $MaxValues values")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("BLOCKOFFSETHUFFMAN_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "BLOCKOFFSETHUFFMAN_DATASET_CHUNK_INDICES is required")))

    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      datasetPath, chunkValues, indices).map { chunk =>
      val oraclePath: Path = oracleDir.resolve(f"chunk_${chunk.index}%06d.boh")
      require(Files.isRegularFile(oraclePath),
        s"missing BOH1 oracle stream: $oraclePath")
      Workload(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        6000 + chunk.index,
        chunk.values,
        Files.readAllBytes(oraclePath).iterator.map(_ & 0xff).toVector,
        chunk.index,
        chunk.chunkCount,
        chunk.startElement
      )
    }
  }

  private def initializeCompressor(
      dut: BlockOffsetHuffmanCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: BlockOffsetHuffmanCompressor,
      workload: Workload
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits.frame,
      workload.frameId,
      workload.values.size,
      workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.bits.blockSize.poke(BlockSize.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: BlockOffsetHuffmanCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val observed = ArrayBuffer.empty[Int]
    val expected = workload.expectedBytes
    val blockCount =
      (workload.values.size + BlockSize - 1) / BlockSize
    val timeout = 2000000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    var sourceGapCycles = 0
    var sourceBackpressureCycles = 0
    var sinkStallCycles = 0
    val phaseCycles =
      Array.fill(BlockOffsetHuffmanCompressorPhase.Count)(0)

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val sourceHasData = sent < workload.values.size
      val offerAllowed = !UseDeterministicStalls || elapsed % 5 != 1
      val offer = sourceHasData && offerAllowed
      val outputReady = !UseDeterministicStalls ||
        (elapsed % 7 != 3 && elapsed % 11 != 5)
      dut.io.out.ready.poke(outputReady.B)
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeSampleBeat(
          dut.io.in.bits,
          workload.values(sent),
          start = sent == 0,
          end = sent == workload.values.size - 1
        )
      }

      val inputReady = dut.io.in.ready.peek().litToBoolean
      val inputFire = offer && inputReady
      if (sourceHasData && !offerAllowed) sourceGapCycles += 1
      if (offer && !inputReady) sourceBackpressureCycles += 1
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      val outputValid = dut.io.out.valid.peek().litToBoolean
      val outputFire = outputValid && outputReady
      if (outputValid && !outputReady) sinkStallCycles += 1
      if (outputFire) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        assert(count >= 1 && count <= BusBytes)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        for (lane <- 0 until count)
          observed += ((data >> (8 * lane)) & 0xff).toInt
      }

      val phase = dut.characterizationPhase.get.peek().litValue.toInt
      assert(phase >= 0 && phase < phaseCycles.length,
        s"${workload.label}: invalid characterization phase $phase")
      phaseCycles(phase) += 1

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.values.size.U)
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.bits.blockCount.expect(blockCount.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${workload.label}: compressor timed out")
    assert(sent == workload.values.size)
    assert(observed.toVector == expected,
      s"${workload.label}: hardware bytes differ from the independent BOH1 oracle")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(phaseCycles.sum == resultCycle,
      s"${workload.label}: phase attribution does not cover the measured frame")

    Encoded(
      workload,
      observed.toVector,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1,
        sourceGapCycles,
        sourceBackpressureCycles,
        sinkStallCycles,
        phaseCycles.toVector
      )
    )
  }

  private def initializeDecompressor(
      dut: BlockOffsetHuffmanDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: BlockOffsetHuffmanDecompressor,
      encoded: Encoded
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      encoded.workload.frameId,
      encoded.bytes.size,
      encoded.workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def decode(
      dut: BlockOffsetHuffmanDecompressor,
      encoded: Encoded
  ): Measurement = {
    configureDecompressor(dut, encoded)
    val beats = encoded.bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    // The validating inverse reports the serialized BOH1 block count. It is
    // zero in canonical raw fallback even though the compressor analyzed the
    // source as physical blocks before making that exact fallback decision.
    val blockCount = littleEndian(encoded.bytes, 12, 2)
    val timeout = 2000000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    var sourceGapCycles = 0
    var sourceBackpressureCycles = 0
    var sinkStallCycles = 0

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val sourceHasData = sent < beats.size
      val offerAllowed = !UseDeterministicStalls || elapsed % 5 != 1
      val offer = sourceHasData && offerAllowed
      val outputReady = !UseDeterministicStalls ||
        (elapsed % 7 != 3 && elapsed % 11 != 5)
      dut.io.out.ready.poke(outputReady.B)
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) =>
            value | (BigInt(byte) << (8 * lane))
        }
        pokeByteBeat(
          dut.io.in.bits,
          packed,
          beat.size,
          start = sent == 0,
          end = sent == beats.size - 1
        )
      }

      val inputReady = dut.io.in.ready.peek().litToBoolean
      val inputFire = offer && inputReady
      if (sourceHasData && !offerAllowed) sourceGapCycles += 1
      if (offer && !inputReady) sourceBackpressureCycles += 1
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      val outputValid = dut.io.out.valid.peek().litToBoolean
      val outputFire = outputValid && outputReady
      if (outputValid && !outputReady) sinkStallCycles += 1
      if (outputFire) {
        dut.io.out.bits.nSamples.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += dut.io.out.bits.samples(0).peek().litValue
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(encoded.workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(encoded.workload.values.size.U)
        dut.io.result.bits.blockCount.expect(blockCount.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${encoded.workload.label}: inverse timed out")
    assert(sent == beats.size)
    assert(observed.toVector == encoded.workload.values,
      s"${encoded.workload.label}: hardware inverse values differ")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1,
      sourceGapCycles,
      sourceBackpressureCycles,
      sinkStallCycles
    )
  }

  it should "measure exact representative-frame chunks" in {
    assume(
      sys.env.get("RUN_BLOCKOFFSETHUFFMAN_CYCLE_CHARACTERIZATION")
        .contains("1"),
      "run through scripts/run_blockoffsethuffman_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(new BlockOffsetHuffmanCompressor(
      sampleBits = SampleBits,
      maxFrameSamples = MaxValues,
      maxBlockSize = BlockSize,
      maxLeaves = MaxLeaves,
      maxCodeBits = MaxCodeBits,
      outBytes = BusBytes,
      signedData = false,
      useExplicitBlockRam = true,
      useIterativeHistogram = UseIterativeHistogram,
      usePipelinedHistogram = !UseGroupedHistogram,
      useParentTableConverter = true,
      exposeCharacterization = true,
      useGroupedHistogram = UseGroupedHistogram,
      histogramGroupSize = HistogramGroupSize
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(new BlockOffsetHuffmanDecompressor(
      sampleBits = SampleBits,
      maxFrameSamples = MaxValues,
      maxBlockSize = BlockSize,
      maxLeaves = MaxLeaves,
      maxCodeBits = MaxCodeBits,
      inBytes = BusBytes,
      signedData = false,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => inverse += decode(dut, frame))
    }

    encoded.zip(inverse).foreach { case (result, decoded) =>
      val forward = result.measurement
      val bytes = result.bytes
      val rawMode = (bytes(4) & 1) != 0
      val adjacent = result.workload.values.sliding(2).toVector
      val equalCount = adjacent.count(pair => pair(0) == pair(1))
      val absoluteDeltaSum = adjacent.map(pair => (pair(1) - pair(0)).abs).sum
      val phaseFields = BlockOffsetHuffmanCompressorPhase.Names
        .zip(forward.phaseCycles)
        .map { case (name, cycles) => s"phase_${name}_cycles=$cycles" }
        .mkString("|")
      println(
        "BLOCKOFFSETHUFFMAN_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|adjacent_equal_count=$equalCount" +
          s"|absolute_delta_sum=$absoluteDeltaSum" +
          s"|unique_count=${result.workload.values.distinct.size}" +
          s"|compressed_bytes=${bytes.size}" +
          s"|sample_bits=$SampleBits" +
          s"|block_size=${bytes(6)}" +
          s"|stall_policy=$StallPolicy" +
          s"|histogram_architecture=$HistogramArchitecture" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|raw_mode=$rawMode" +
          s"|block_count=${littleEndian(bytes, 12, 2)}" +
          s"|leaf_count=${littleEndian(bytes, 14, 2)}" +
          s"|tree_bytes=${littleEndian(bytes, 16, 2)}" +
          s"|entropy_bits=${littleEndian(bytes, 20, 4)}" +
          s"|payload_bytes=${littleEndian(bytes, 24, 4)}" +
          s"|config_to_first_output_cycles=${forward.configToFirstOutputCycles}" +
          s"|config_to_result_cycles=${forward.configToResultCycles}" +
          s"|input_span_cycles=${forward.inputSpanCycles}" +
          s"|output_span_cycles=${forward.outputSpanCycles}" +
          s"|source_gap_cycles=${forward.sourceGapCycles}" +
          s"|source_backpressure_cycles=${forward.sourceBackpressureCycles}" +
          s"|sink_stall_cycles=${forward.sinkStallCycles}" +
          s"|$phaseFields" +
          s"|inverse_config_to_first_output_cycles=${decoded.configToFirstOutputCycles}" +
          s"|inverse_config_to_result_cycles=${decoded.configToResultCycles}" +
          s"|inverse_input_span_cycles=${decoded.inputSpanCycles}" +
          s"|inverse_output_span_cycles=${decoded.outputSpanCycles}" +
          s"|inverse_source_gap_cycles=${decoded.sourceGapCycles}" +
          s"|inverse_source_backpressure_cycles=${decoded.sourceBackpressureCycles}" +
          s"|inverse_sink_stall_cycles=${decoded.sinkStallCycles}"
      )
    }
  }
}
