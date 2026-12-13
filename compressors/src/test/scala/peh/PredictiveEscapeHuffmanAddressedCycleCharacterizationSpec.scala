/*
 * ReMoZ | peh | PredictiveEscapeHuffmanAddressedCycleCharacterizationSpec
 *
 * - Measure exact production files and bounded inverse reconstruction.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import modularhwcomp.testutil.{PredictiveEscapeGolden, RepresentativeFrameData}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Gated full-depth cycle and quality evidence for the addressed PEH1 pair.
  *
  * Only explicitly selected little-endian UInt16 chunks are loaded. The
  * production 4,096-sample compressor must match an independently generated
  * PEH1 file byte for byte before that file is supplied to the separately
  * elaborated production inverse. Inputs are continuously offered and outputs
  * remain ready, so the reported cycles are deterministic non-overlapped frame
  * costs rather than a backpressure stress result.
  */
class PredictiveEscapeHuffmanAddressedCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production-depth addressed PEH1 pair"

  private val MaxValues = 4096
  private val SampleBits = 16
  private val MaxCodeEntries = 128
  private val MaxCodeBits = 127
  private val BusBytes = 1
  private val ErrorBound = sys.env.get("PEH1_PRODUCTION_ERROR_BOUND")
    .map(_.toInt).getOrElse(1)
  private val MapperQuotientBitsPerCycle =
    sys.env.get("PEH1_MAPPER_QUOTIENT_BITS_PER_CYCLE").map(_.toInt).getOrElse(3)
  private val OverlapArtifactHistogramWithMapping = sys.env
    .get("PEH1_OVERLAP_ARTIFACT_HISTOGRAM_WITH_MAPPING").contains("1")
  private val UseDenseCounterHistogram = sys.env
    .get("PEH1_USE_DENSE_COUNTER_HISTOGRAM").contains("1")
  private val RestartInterval = sys.env.get("PEH1_PRODUCTION_RESTART_INTERVAL")
    .map(_.toInt).getOrElse(64)

  private final case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      expectedBytes: Vector[Int],
      datasetChunkIndex: Int,
      datasetChunkCount: Int,
      sourceStartElement: Long
  )

  private final case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      phaseCycles: Vector[Int] = Vector.empty
  )

  private final case class Encoded(
      workload: Workload,
      bytes: Vector[Int],
      reconstructed: Vector[BigInt],
      measurement: Measurement
  )

  private final case class Decoded(
      measurement: Measurement,
      maximumAbsoluteError: BigInt,
      absoluteErrorSum: BigInt,
      squaredErrorSum: BigInt
  )

  private lazy val datasetPath = sys.env.getOrElse(
    "PEH1_PRODUCTION_DATASET_PATH",
    throw new IllegalArgumentException(
      "PEH1_PRODUCTION_DATASET_PATH is required"))
  private lazy val oracleDir = Paths.get(sys.env.getOrElse(
    "PEH1_PRODUCTION_ORACLE_DIR",
    throw new IllegalArgumentException(
      "PEH1_PRODUCTION_ORACLE_DIR is required")))

  private def oracle(index: Int): Vector[Int] = {
    val path = oracleDir.resolve(f"chunk_$index%06d.peh")
    require(Files.isRegularFile(path),
      "missing production PEH1 oracle stream: " + path)
    Files.readAllBytes(path).iterator.map(_ & 0xff).toVector
  }

  private lazy val workloads: Vector[Workload] = {
    val chunkValues = sys.env.get("PEH1_PRODUCTION_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues > 0 && chunkValues <= MaxValues,
      "production PEH1 chunk size must be in 1.." + MaxValues)
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse(
        "PEH1_PRODUCTION_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "PEH1_PRODUCTION_DATASET_CHUNK_INDICES is required")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      datasetPath, chunkValues, indices).map { chunk =>
      require(RestartInterval >= 1 && RestartInterval <= chunk.values.size,
        "restart interval is invalid for chunk " + chunk.index)
      Workload(
        "dataset_chunk_" + chunk.index + "_of_" + chunk.chunkCount,
        12000 + chunk.index,
        chunk.values,
        oracle(chunk.index),
        chunk.index,
        chunk.chunkCount,
        chunk.startElement
      )
    }
  }

  private def littleEndian(bytes: Vector[Int], start: Int, count: Int): Long =
    (0 until count).foldLeft(0L) { case (value, index) =>
      value | ((bytes(start + index).toLong & 0xffL) << (8 * index))
    }

  private def initializeCompressor(
      dut: PredictiveEscapeHuffmanCompressorAddressed): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def encode(
      dut: PredictiveEscapeHuffmanCompressorAddressed,
      workload: Workload): Encoded = {
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits.frame,
      workload.frameId,
      workload.values.size,
      workload.values.size,
      elementBits = SampleBits,
      signed = false)
    dut.io.cfg.bits.errorBound.poke(ErrorBound.U)
    dut.io.cfg.bits.restartInterval.poke(RestartInterval.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[Int]
    val timeout =
      workload.values.size * 1000 + workload.expectedBytes.size * 100 + 2000000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    val phaseCycles = Array.fill(
      PredictiveEscapeHuffmanCompressorAddressedPhase.Count)(0)

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val offer = sent < workload.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeSampleBeat(
          dut.io.in.bits,
          workload.values(sent),
          start = sent == 0,
          end = sent == workload.values.size - 1)
      }
      val inputFire = offer && dut.io.in.ready.peekBoolean()
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peekBoolean()) {
        dut.io.out.bits.nBytes.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += (dut.io.out.bits.data.peek().litValue & 0xff).toInt
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.values.size.U)
        dut.io.result.bits.outputBytes(0).expect(
          workload.expectedBytes.size.U)
        resultCycle = transferCycle
      }
      val phase = dut.characterizationPhase.get.peek().litValue.toInt
      assert(phase >= 0 && phase < phaseCycles.length,
        workload.label + ": invalid characterization phase " + phase)
      phaseCycles(phase) += 1

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      workload.label + ": production compressor timed out")
    assert(sent == workload.values.size)
    assert(observed.toVector == workload.expectedBytes,
      workload.label + ": production bytes differ from Python oracle")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(phaseCycles.sum == resultCycle,
      workload.label + ": phase attribution does not cover the frame")

    val mode = workload.expectedBytes(4) & 3
    require(mode >= 0 && mode <= 2,
      workload.label + ": Python oracle selected an invalid PEH1 mode")
    // Raw fallback stores original samples rather than the mapped semantic
    // stream, so its inverse is exact. Fixed and Huffman payloads store the
    // mapper's code/side representation and reconstruct its bounded
    // representatives. This branch mirrors the frozen PEH1 format contract,
    // not an implementation-specific inverse behavior.
    val reconstructed =
      if (mode == 0) workload.values
      else PredictiveEscapeGolden.encode(
        workload.values,
        SampleBits,
        signed = false,
        errorBound = ErrorBound,
        restartInterval = RestartInterval
      ).map(_.reconstructed).toVector
    Encoded(
      workload,
      observed.toVector,
      reconstructed,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1,
        phaseCycles.toVector))
  }

  private def initializeDecompressor(
      dut: PredictiveEscapeHuffmanDecompressorAddressed): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decode(
      dut: PredictiveEscapeHuffmanDecompressorAddressed,
      encoded: Encoded): Decoded = {
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      encoded.workload.frameId,
      encoded.bytes.size,
      encoded.workload.values.size,
      elementBits = SampleBits,
      signed = false)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[BigInt]
    val timeout =
      encoded.bytes.size * 200 + encoded.workload.values.size * 500 + 2000000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val offer = sent < encoded.bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeByteBeat(
          dut.io.in.bits,
          encoded.bytes(sent),
          1,
          start = sent == 0,
          end = sent == encoded.bytes.size - 1)
      }
      val inputFire = offer && dut.io.in.ready.peekBoolean()
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peekBoolean()) {
        dut.io.out.bits.nSamples.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      if (dut.io.result.valid.peekBoolean()) {
        dut.io.result.bits.frameId.expect(encoded.workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(
          encoded.workload.values.size.U)
        resultCycle = transferCycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      encoded.workload.label + ": production inverse timed out")
    assert(sent == encoded.bytes.size)
    assert(observed.toVector == encoded.reconstructed,
      encoded.workload.label +
        ": production inverse differs from independent reconstruction")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    val errors = encoded.workload.values.zip(observed).map {
      case (source, reconstructed) => (source - reconstructed).abs
    }
    assert(errors.forall(_ <= ErrorBound),
      encoded.workload.label + ": production inverse violates error bound")
    Decoded(
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1),
      errors.maxOption.getOrElse(BigInt(0)),
      errors.sum,
      errors.map(error => error * error).sum)
  }

  it should "measure exact production files and bounded inverse reconstruction" in {
    assume(
      sys.env.get("RUN_PEH1_PRODUCTION_CHARACTERIZATION").contains("1"),
      "run through the production PEH1 characterization script")

    val encoded = ArrayBuffer.empty[Encoded]
    test(new PredictiveEscapeHuffmanCompressorAddressed(
      sampleBits = SampleBits,
      signedData = false,
      maxFrameSamples = MaxValues,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      outBytes = BusBytes,
      useExplicitBlockRam = true,
      exposeCharacterization = true,
      mapperQuotientBitsPerCycle = MapperQuotientBitsPerCycle,
      registerArtifactCodebookWrites = MapperQuotientBitsPerCycle == 3,
      overlapArtifactHistogramWithMapping = OverlapArtifactHistogramWithMapping,
      useDenseCounterHistogram = UseDenseCounterHistogram
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val decoded = ArrayBuffer.empty[Decoded]
    test(new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = SampleBits,
      signedData = false,
      maxFrameSamples = MaxValues,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      inBytes = BusBytes,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => decoded += decode(dut, frame))
    }

    encoded.zip(decoded).foreach { case (result, inverse) =>
      val bytes = result.bytes
      val mode = bytes(4) & 3
      val modeName = Vector("raw", "fixed", "huffman")(mode)
      val forward = result.measurement
      val phaseFields = PredictiveEscapeHuffmanCompressorAddressedPhase.Names
        .zip(forward.phaseCycles)
        .map { case (name, cycles) => "phase_" + name + "_cycles=" + cycles }
        .mkString("|")
      val backward = inverse.measurement
      println(
        "PEH1_PRODUCTION_CYCLE_RESULT" +
          "|name=" + result.workload.label +
          "|top_implementation=" +
            (if (UseDenseCounterHistogram)
              "addressed_explicit_blockram_4096_mapping_dense_histogram_overlap"
            else if (OverlapArtifactHistogramWithMapping)
              "addressed_explicit_blockram_4096_mapping_histogram_overlap"
            else "addressed_explicit_blockram_4096") +
          "|mapper_quotient_bits_per_cycle=" +
            MapperQuotientBitsPerCycle +
          "|sample_count=" + result.workload.values.size +
          "|unique_count=" + result.workload.values.distinct.size +
          "|sample_bits=" + SampleBits +
          "|error_bound=" + ErrorBound +
          "|restart_interval=" + RestartInterval +
          "|mode=" + modeName +
          "|compressed_bytes=" + bytes.size +
          "|side_count=" + littleEndian(bytes, 24, 4) +
          "|leaf_count=" + littleEndian(bytes, 28, 2) +
          "|tree_bytes=" + littleEndian(bytes, 30, 2) +
          "|entropy_bits=" + littleEndian(bytes, 32, 4) +
          "|payload_bytes=" + littleEndian(bytes, 36, 4) +
          "|maximum_absolute_error=" + inverse.maximumAbsoluteError +
          "|absolute_error_sum=" + inverse.absoluteErrorSum +
          "|squared_error_sum=" + inverse.squaredErrorSum +
          "|dataset_chunk_index=" + result.workload.datasetChunkIndex +
          "|dataset_chunk_count=" + result.workload.datasetChunkCount +
          "|source_start_element=" + result.workload.sourceStartElement +
          "|is_final_chunk=" +
            (result.workload.datasetChunkIndex ==
              result.workload.datasetChunkCount - 1) +
          "|config_to_first_output_cycles=" +
            forward.configToFirstOutputCycles +
          "|" + phaseFields +
          "|config_to_result_cycles=" + forward.configToResultCycles +
          "|input_span_cycles=" + forward.inputSpanCycles +
          "|output_span_cycles=" + forward.outputSpanCycles +
          "|inverse_config_to_first_output_cycles=" +
            backward.configToFirstOutputCycles +
          "|inverse_config_to_result_cycles=" +
            backward.configToResultCycles +
          "|inverse_input_span_cycles=" + backward.inputSpanCycles +
          "|inverse_output_span_cycles=" + backward.outputSpanCycles)
    }
  }
}
