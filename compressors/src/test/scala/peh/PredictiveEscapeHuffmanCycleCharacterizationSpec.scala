/*
 * ReMoZ | peh | PredictiveEscapeHuffmanCycleCharacterizationSpec
 *
 * - Measure byte-exact modes and bounded inverse reconstruction.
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
  * Gated cycle, format, and reconstruction evidence for the complete PEH1 pair.
  *
  * The independent Python reference creates one expected complete file for
  * every workload before this suite starts. The compressor must match all
  * bytes exactly, including the raw/fixed/Huffman decision, tree, padding, and
  * side values. A separately instantiated validating hardware inverse must
  * then reproduce the independent predictor model within the configured bound.
  * Inputs are continuously offered and outputs are never stalled, making the
  * phase counts a deterministic baseline rather than a stress-test result.
  */
class PredictiveEscapeHuffmanCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete PEH1 compressor and decompressor"

  private val MaxValues = 64
  private val SampleBits = 16
  private val MaxCodeEntries = 64
  private val MaxCodeBits = 63
  private val BusBytes = 1
  private val ErrorBound = 1
  private val UseIterativeMapper =
    sys.env.get("PEH1_USE_ITERATIVE_MAPPER").contains("1")
  private val UseAddressedPrefixEncoder =
    sys.env.get("PEH1_USE_ADDRESSED_PREFIX_ENCODER").contains("1")
  private val UseAddressedEntropyAnalyzer =
    sys.env.get("PEH1_USE_ADDRESSED_ENTROPY_ANALYZER").contains("1")
  private val UseAddressedFrameReader =
    sys.env.get("PEH1_USE_ADDRESSED_FRAME_READER").contains("1")
  private val UseScheduledFixedPayload =
    sys.env.get("PEH1_USE_SCHEDULED_FIXED_PAYLOAD").contains("1")

  private case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      expectedBytes: Vector[Int],
      restartInterval: Int,
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartElement: Long = 0L
  )

  private case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      phaseCycles: Vector[Int] = Vector.empty
  )

  private case class Encoded(
      workload: Workload,
      bytes: Vector[Int],
      reconstructed: Vector[BigInt],
      measurement: Measurement
  )

  private case class Decoded(
      measurement: Measurement,
      maximumAbsoluteError: BigInt,
      absoluteErrorSum: BigInt,
      squaredErrorSum: BigInt
  )

  // Keep opt-in inputs lazy so an ordinary `sbt test` reaches the test-body
  // assumption and records a clean cancellation instead of constructing the
  // characterization environment eagerly.
  private lazy val oracleDir = Paths.get(sys.env.getOrElse(
    "PEH1_ORACLE_DIR",
    throw new IllegalArgumentException("PEH1_ORACLE_DIR is required")))

  private def oracle(name: String): Vector[Int] = {
    val path = oracleDir.resolve(name)
    require(Files.isRegularFile(path), s"missing PEH1 oracle stream: $path")
    Files.readAllBytes(path).iterator.map(_ & 0xff).toVector
  }

  private def fixedDominantValues: Vector[BigInt] = {
    val quotients = (1 to 31).flatMap(value => Seq(value, -value)) :+ 0
    quotients.scanLeft(BigInt(32768)) { case (previous, quotient) =>
      previous + quotient * 3
    }.toVector
  }

  private def syntheticWorkloads: Vector[Workload] = Vector(
    Workload(
      "synthetic_raw",
      7200,
      Vector.tabulate(MaxValues)(index =>
        if ((index & 1) == 0) BigInt(0) else BigInt(65535)),
      oracle("synthetic_raw.peh"),
      MaxValues
    ),
    Workload(
      "synthetic_fixed",
      7201,
      fixedDominantValues,
      oracle("synthetic_fixed.peh"),
      MaxValues
    ),
    Workload(
      "synthetic_huffman",
      7202,
      Vector.fill(MaxValues)(BigInt(100)),
      oracle("synthetic_huffman.peh"),
      MaxValues
    )
  )

  private def datasetWorkloads: Vector[Workload] =
    sys.env.get("PEH1_DATASET_PATH").map { path =>
      val chunkValues = sys.env.get("PEH1_DATASET_CHUNK_VALUES")
        .map(_.toInt).getOrElse(MaxValues)
      require(chunkValues <= MaxValues,
        s"dataset chunks must contain at most $MaxValues values")
      val indices = RepresentativeFrameData.parseChunkIndices(
        sys.env.getOrElse("PEH1_DATASET_CHUNK_INDICES",
          throw new IllegalArgumentException(
            "PEH1_DATASET_CHUNK_INDICES is required with PEH1_DATASET_PATH")))
      RepresentativeFrameData.loadLittleEndianUInt16Chunks(
        path, chunkValues, indices).map { chunk =>
        val restart = math.min(MaxValues, chunk.values.size)
        Workload(
          s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
          8000 + chunk.index,
          chunk.values,
          oracle(f"chunk_${chunk.index}%06d.peh"),
          restart,
          chunk.index,
          chunk.chunkCount,
          chunk.startElement
        )
      }.toVector
    }.getOrElse(Vector.empty)

  private lazy val workloads = {
    val available = syntheticWorkloads ++ datasetWorkloads
    sys.env.get("PEH1_WORKLOAD_FILTER")
      .map(filter => available.filter(_.label == filter))
      .getOrElse(available)
  }

  private def littleEndian(bytes: Vector[Int], start: Int, count: Int): Long =
    (0 until count).foldLeft(0L) { case (value, index) =>
      value | ((bytes(start + index).toLong & 0xffL) << (8 * index))
    }

  private def initializeCompressor(
      dut: PredictiveEscapeHuffmanCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: PredictiveEscapeHuffmanCompressor,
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
    dut.io.cfg.bits.errorBound.poke(ErrorBound.U)
    dut.io.cfg.bits.restartInterval.poke(workload.restartInterval.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: PredictiveEscapeHuffmanCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val observed = ArrayBuffer.empty[Int]
    val timeout = 1000000
    val phaseCycles =
      Array.fill(PredictiveEscapeHuffmanCompressorPhase.Count)(0)
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val offer = sent < workload.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeSampleBeat(
          dut.io.in.bits,
          workload.values(sent),
          start = sent == 0,
          end = sent == workload.values.size - 1
        )
      }
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nBytes.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += (dut.io.out.bits.data.peek().litValue & 0xff).toInt
      }
      val phase = dut.characterizationPhase.get.peek().litValue.toInt
      assert(phase >= 0 && phase < phaseCycles.length,
        s"${workload.label}: invalid characterization phase $phase")
      phaseCycles(phase) += 1
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.values.size.U)
        dut.io.result.bits.outputBytes(0).expect(workload.expectedBytes.size.U)
        resultCycle = transferCycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    val finalPhase = dut.characterizationPhase.get.peek().litValue.toInt
    val phaseSummary = PredictiveEscapeHuffmanCompressorPhase.Names
      .zip(phaseCycles).map { case (name, cycles) => s"$name=$cycles" }
      .mkString(",")
    assert(resultCycle > 0,
      s"${workload.label}: compressor timed out; sent=$sent, " +
        s"observedBytes=${observed.size}, phase=$finalPhase, $phaseSummary")
    assert(sent == workload.values.size)
    assert(observed.toVector == workload.expectedBytes,
      s"${workload.label}: hardware bytes differ from independent PEH1 oracle")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(phaseCycles.sum == resultCycle,
      s"${workload.label}: phase attribution does not cover the frame")

    val reconstructed = PredictiveEscapeGolden.encode(
      workload.values,
      SampleBits,
      signed = false,
      errorBound = ErrorBound,
      restartInterval = workload.restartInterval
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
        phaseCycles.toVector
      )
    )
  }

  private def initializeDecompressor(
      dut: PredictiveEscapeHuffmanDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decode(
      dut: PredictiveEscapeHuffmanDecompressor,
      encoded: Encoded
  ): Decoded = {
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

    val observed = ArrayBuffer.empty[BigInt]
    val timeout = 1000000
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
          end = sent == encoded.bytes.size - 1
        )
      }
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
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
        resultCycle = transferCycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${encoded.workload.label}: inverse timed out")
    assert(sent == encoded.bytes.size)
    assert(observed.toVector == encoded.reconstructed,
      s"${encoded.workload.label}: inverse differs from independent reconstruction")
    val errors = encoded.workload.values.zip(observed).map {
      case (source, reconstructed) => (source - reconstructed).abs
    }
    assert(errors.forall(_ <= ErrorBound))
    Decoded(
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      ),
      errors.maxOption.getOrElse(BigInt(0)),
      errors.sum,
      errors.map(error => error * error).sum
    )
  }

  it should "measure byte-exact modes and bounded inverse reconstruction" in {
    assume(
      sys.env.get("RUN_PEH1_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_predictive_escape_huffman_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = SampleBits,
      signedData = false,
      maxFrameSamples = MaxValues,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      outBytes = BusBytes,
      exposeCharacterization = true,
      useIterativeMapper = UseIterativeMapper,
      useAddressedPrefixEncoder = UseAddressedPrefixEncoder,
      useAddressedEntropyAnalyzer = UseAddressedEntropyAnalyzer,
      useExplicitEntropyFrameBlockRam = UseAddressedEntropyAnalyzer,
      useAddressedHuffmanFrameReader = UseAddressedFrameReader,
      useExplicitHuffmanFrameBlockRam = UseAddressedFrameReader,
      useScheduledFixedPayload = UseScheduledFixedPayload,
      useExplicitFixedPayloadBlockRam = UseScheduledFixedPayload,
      trustInternalFormatBoundaries = UseScheduledFixedPayload,
      useRegisteredChildErrorBoundary = UseScheduledFixedPayload
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val decoded = ArrayBuffer.empty[Decoded]
    test(new PredictiveEscapeHuffmanDecompressor(
      sampleBits = SampleBits,
      signedData = false,
      maxFrameSamples = MaxValues,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      inBytes = BusBytes,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true,
      usePipelinedReconstructor = true,
      useRegisteredChildErrorBoundary = true,
      trustInternalFormatBoundaries = true,
      useScheduledFixedPayloadParser = true,
      useRegisteredPayloadBoundary = true,
      useRegisteredConfigBoundary = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => decoded += decode(dut, frame))
    }

    encoded.zip(decoded).foreach { case (result, inverse) =>
      val forward = result.measurement
      val measured = inverse.measurement
      val bytes = result.bytes
      val mode = bytes(4) & 3
      val modeName = Vector("raw", "fixed", "huffman")(mode)
      val phaseFields = PredictiveEscapeHuffmanCompressorPhase.Names
        .zip(forward.phaseCycles)
        .map { case (name, cycles) => s"phase_${name}_cycles=$cycles" }
        .mkString("|")
      println(
        "PEH1_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|mapper_implementation=${if (UseIterativeMapper) "iterative_radix4" else "direct_divide"}" +
          s"|prefix_implementation=${if (UseAddressedPrefixEncoder) "addressed_blockram" else "parallel_codebook"}" +
          s"|analyzer_storage_implementation=${if (UseAddressedEntropyAnalyzer) "addressed_explicit_blockram" else "parallel_register"}" +
          s"|frame_storage_implementation=${if (UseAddressedFrameReader) "addressed_explicit_blockram" else "parallel_register"}" +
          s"|fixed_payload_implementation=${if (UseScheduledFixedPayload) "scheduled_explicit_blockram" else "packed_register"}" +
          s"|internal_format_boundaries=${if (UseScheduledFixedPayload) "trusted_producer" else "strict"}" +
          s"|child_error_boundary=${if (UseScheduledFixedPayload) "registered" else "combinational"}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|unique_count=${result.workload.values.distinct.size}" +
          s"|sample_bits=$SampleBits" +
          s"|error_bound=$ErrorBound" +
          s"|restart_interval=${result.workload.restartInterval}" +
          s"|mode=$modeName" +
          s"|compressed_bytes=${bytes.size}" +
          s"|side_count=${littleEndian(bytes, 24, 4)}" +
          s"|leaf_count=${littleEndian(bytes, 28, 2)}" +
          s"|tree_bytes=${littleEndian(bytes, 30, 2)}" +
          s"|entropy_bits=${littleEndian(bytes, 32, 4)}" +
          s"|payload_bytes=${littleEndian(bytes, 36, 4)}" +
          s"|maximum_absolute_error=${inverse.maximumAbsoluteError}" +
          s"|absolute_error_sum=${inverse.absoluteErrorSum}" +
          s"|squared_error_sum=${inverse.squaredErrorSum}" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex >= 0 && result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|config_to_first_output_cycles=${forward.configToFirstOutputCycles}" +
          s"|config_to_result_cycles=${forward.configToResultCycles}" +
          s"|input_span_cycles=${forward.inputSpanCycles}" +
          s"|output_span_cycles=${forward.outputSpanCycles}" +
          s"|$phaseFields" +
          s"|inverse_config_to_first_output_cycles=${measured.configToFirstOutputCycles}" +
          s"|inverse_config_to_result_cycles=${measured.configToResultCycles}" +
          s"|inverse_input_span_cycles=${measured.inputSpanCycles}" +
          s"|inverse_output_span_cycles=${measured.outputSpanCycles}"
      )
    }
  }
}
