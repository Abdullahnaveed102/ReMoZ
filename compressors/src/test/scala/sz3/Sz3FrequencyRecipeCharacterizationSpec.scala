/*
 * ReMoZ | sz3 | Sz3FrequencyRecipeCharacterizationSpec
 *
 * - Measure representative frames and invert every result.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{
  VerilatorBackendAnnotation,
  VerilatorFlags
}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.RepresentativeFrameData
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Measures the closed SZ3 frequency recipe under an explicitly unstalled
  * interface while retaining functional checks.
  *
  * These are frame-level measurements: this bounded implementation accepts
  * one frame command at a time, so config-to-result cycles are not a claim
  * that every internal module has the same initiation interval. Each measured
  * staged frame is decoded by the matching hardware inverse path, and every
  * reconstructed integer must remain within the configured absolute bound.
  */
class Sz3FrequencyRecipeCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete SZ3 frequency recipe"

  private val DatasetPath = sys.env.get("SZ3_DATASET_PATH")
  private val MaxSamples = sys.env.get("SZ3_CYCLE_SAMPLE_COUNT")
    .map(_.toInt).getOrElse(64)
  require(MaxSamples >= 1 && MaxSamples <= 4096,
    "SZ3 characterization supports 1..4096 samples per frame")
  private val MaxCodeEntries = sys.env.get("SZ3_MAX_CODE_ENTRIES")
    .map(_.toInt).getOrElse(16)
  require(MaxCodeEntries >= 2 && MaxCodeEntries <= 64)
  private val MaxCodeBits = sys.env.get("SZ3_MAX_CODE_BITS")
    .map(_.toInt).getOrElse(16)
  require(MaxCodeBits >= 1)
  private val MaxEntropyBytes =
    (MaxSamples * MaxCodeBits + 7) / 8
  private val MaxStagedBytes = sys.env.get("SZ3_MAX_STAGED_BYTES")
    .map(_.toInt).getOrElse(if (MaxSamples > 64) 32768 else 8192)
  require(MaxStagedBytes >= 8192 && MaxStagedBytes <= 65536)
  private val DatasetAbsErrorBound =
    sys.env.get("SZ3_DATASET_ABS_ERROR_BOUND").map(_.toInt).getOrElse(1)
  require(DatasetAbsErrorBound >= 1)
  private val CycleLimit = sys.env.get("SZ3_CYCLE_LIMIT")
    .map(_.toInt).getOrElse(if (DatasetPath.isDefined) 2000000 else 100000)
  require(CycleLimit >= 100000)
  private val StagedArtifactDirectory =
    sys.env.get("SZ3_STAGED_ARTIFACT_DIR").map(Paths.get(_))

  private case class Frame(
      label: String,
      frameId: Int,
      values: Seq[Int],
      absErrorBound: Int,
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartElement: Long = 0L
  )

  private case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      maxAbsError: Long = 0L
  )

  private case class Encoded(
      frame: Frame,
      bytes: Seq[Int],
      measurement: Measurement
  )

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def signed(value: BigInt): Int =
    value.toLong.toInt

  private def initializeForward(
      dut: Sz3SampleToStagedCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def frequencyRecipe(
      useSynchronousReconstructedBuffer: Boolean,
      useExplicitDenseSideStorage: Boolean,
      useExplicitEntropyByteStorage: Boolean,
      useExplicitEntropySymbolStorage: Boolean,
      useExplicitForwardReconstructedStorage: Boolean,
      useParallelForwardReconstructedReads: Boolean,
      useDualPortForwardReconstructedReads: Boolean
  ): Sz3SampleToStagedCompressor =
    new Sz3SampleToStagedCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      moduleId = 472,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSideHandoff = false,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = useExplicitDenseSideStorage,
      useExplicitBlockRamDenseSideStorage = useExplicitDenseSideStorage,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer =
        useSynchronousReconstructedBuffer ||
          useExplicitForwardReconstructedStorage,
      useExplicitBlockRamReconstructedBuffer =
        useExplicitForwardReconstructedStorage,
      useExplicitBlockRamEntropyByteStorage = useExplicitEntropyByteStorage,
      useExplicitBlockRamEntropySymbolStorage =
        useExplicitEntropySymbolStorage,
      useParallelReconstructedBufferReads =
        useParallelForwardReconstructedReads,
      useDualPortReconstructedBufferReads =
        useDualPortForwardReconstructedReads
    )

  private def encode(
      dut: Sz3SampleToStagedCompressor,
      frame: Frame
  ): Encoded = {
    dut.io.cfg.bits.frameId.poke(frame.frameId.U)
    dut.io.cfg.bits.sampleCount.poke(frame.values.size.U)
    dut.io.cfg.bits.absErrorBound.poke(frame.absErrorBound.U)
    dut.io.cfg.valid.poke(true.B)

    var configWait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean &&
        configWait < 100) {
      dut.clock.step()
      configWait += 1
    }
    assert(configWait < 100, s"${frame.label}: config timed out")
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val bytes = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var sent = 0
    var elapsed = 0
    var infoSeen = false
    var reportedBytes = -1
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < CycleLimit) {
      val transferCycle = elapsed + 1
      val offer = sent < frame.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(bits(frame.values(sent)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sent == frame.values.size - 1).B)
      }

      val inputFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(frame.frameId.U)
        dut.io.info.bits.sampleCount.expect(frame.values.size.U)
        reportedBytes =
          dut.io.info.bits.stagedByteCount.peek().litValue.toInt
        infoSeen = true
      }

      if (dut.io.out.valid.peek().litToBoolean) {
        assert(infoSeen,
          s"${frame.label}: info must precede staged bytes")
        dut.io.out.bits.nBytes.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        bytes += ((
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(frame.values.size.U)
        dut.io.result.bits.outputItems(0).expect(bytes.size.U)
        dut.io.result.bits.outputBytes(0).expect(bytes.size.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      s"${frame.label}: result timed out after $elapsed cycles")
    assert(sent == frame.values.size)
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(reportedBytes == bytes.size)
    assert(bytes.nonEmpty)
    assert(bytes.zipWithIndex.forall {
      case ((_, start, end), index) =>
        start == (index == 0) && end == (index == bytes.size - 1)
    })

    Encoded(
      frame,
      bytes.map(_._1).toSeq,
      Measurement(
        configToFirstOutputCycles = firstOutputCycle,
        configToResultCycles = resultCycle,
        inputSpanCycles = lastInputCycle - firstInputCycle + 1,
        outputSpanCycles = lastOutputCycle - firstOutputCycle + 1
      )
    )
  }

  private def initializeInverse(
      dut: Sz3StagedToSampleDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decodeAndCheck(
      dut: Sz3StagedToSampleDecompressor,
      encoded: Encoded
  ): Measurement = {
    val frame = encoded.frame
    dut.io.cfg.bits.frameId.poke(frame.frameId.U)
    dut.io.cfg.bits.stagedByteCount.poke(encoded.bytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    var configWait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean &&
        configWait < 100) {
      dut.clock.step()
      configWait += 1
    }
    assert(configWait < 100,
      s"${frame.label}: inverse config timed out")
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var resultSeen = false
    var infoSeen = false
    var cycles = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    while (!resultSeen && cycles < CycleLimit) {
      val transferCycle = cycles + 1
      val offer = sent < encoded.bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(encoded.bytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sent == encoded.bytes.size - 1).B)
      }
      val inputFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(frame.frameId.U)
        dut.io.info.bits.sampleCount.expect(frame.values.size.U)
        dut.io.info.bits.absErrorBound.expect(frame.absErrorBound.U)
        infoSeen = true
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nSamples.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += signed(
          dut.io.out.bits.samples(0).peek().litValue)
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(frame.values.size.U)
        dut.io.result.bits.outputBytes(0).expect(
          (frame.values.size * 4).U)
        resultCycle = transferCycle
        resultSeen = true
      }

      dut.clock.step()
      if (inputFire) sent += 1
      cycles += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultSeen,
      s"${frame.label}: inverse timed out after $cycles cycles")
    assert(sent == encoded.bytes.size)
    assert(infoSeen)
    assert(observed.size == frame.values.size)
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    var maximumObservedError = 0L
    observed.zip(frame.values).zipWithIndex.foreach {
      case ((reconstructed, original), index) =>
        val error =
          math.abs(reconstructed.toLong - original.toLong)
        maximumObservedError = math.max(maximumObservedError, error)
        assert(
          error <= frame.absErrorBound.toLong,
          s"${frame.label}: sample $index error $error exceeds " +
            s"bound ${frame.absErrorBound}"
        )
    }
    Measurement(
      configToFirstOutputCycles = firstOutputCycle,
      configToResultCycles = resultCycle,
      inputSpanCycles = lastInputCycle - firstInputCycle + 1,
      outputSpanCycles = lastOutputCycle - firstOutputCycle + 1,
      maxAbsError = maximumObservedError
    )
  }

  it should "measure representative frames and invert every result" in {
    assume(
      sys.env.get("RUN_SZ3_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_sz3_cycle_characterization.py"
    )

    val useSynchronousReconstructedBuffer =
      sys.env
        .get("SZ3_SYNCHRONOUS_RECONSTRUCTED_BUFFER")
        .contains("1")
    val useExplicitDenseSideStorage =
      sys.env
        .get("SZ3_EXPLICIT_DENSE_SIDE_STORAGE")
        .contains("1")
    val useExplicitEntropyByteStorage =
      sys.env
        .get("SZ3_EXPLICIT_ENTROPY_BYTE_STORAGE")
        .contains("1")
    val useExplicitEntropySymbolStorage =
      sys.env
        .get("SZ3_EXPLICIT_ENTROPY_SYMBOL_STORAGE")
        .contains("1")
    val useExplicitForwardReconstructedStorage =
      sys.env
        .get("SZ3_EXPLICIT_FORWARD_RECONSTRUCTED_STORAGE")
        .contains("1")
    val useParallelForwardReconstructedReads =
      sys.env
        .get("SZ3_PARALLEL_FORWARD_RECONSTRUCTED_READS")
        .contains("1")
    val useDualPortForwardReconstructedReads =
      sys.env
        .get("SZ3_DUAL_PORT_FORWARD_RECONSTRUCTED_READS")
        .contains("1")
    val usePipelinedReconstructor =
      sys.env
        .get("SZ3_PIPELINED_RECONSTRUCTOR")
        .contains("1")
    val useRegisteredInverseVisitHandoff =
      sys.env
        .get("SZ3_REGISTERED_INVERSE_VISIT_HANDOFF")
        .contains("1")
    val useSharedInverseValueStore =
      sys.env
        .get("SZ3_SHARED_INVERSE_VALUE_STORE")
        .contains("1")
    val usePrefetchedSharedInverseValueStore =
      sys.env
        .get("SZ3_PREFETCHED_SHARED_INVERSE_VALUE_STORE")
        .contains("1")
    val useSelectedInverseRecipe =
      sys.env
        .get("SZ3_SELECTED_INVERSE_RECIPE")
        .contains("1")
    val usePipelinedCollectionDecode =
      sys.env
        .get("SZ3_PIPELINED_COLLECTION_DECODE")
        .contains("1")
    val useExplicitUnpredictableQueue =
      sys.env
        .get("SZ3_EXPLICIT_UNPREDICTABLE_QUEUE")
        .contains("1")

    val datasetFrames = DatasetPath.map { path =>
      val chunkValues = sys.env.get("SZ3_DATASET_CHUNK_VALUES")
        .map(_.toInt).getOrElse(MaxSamples)
      require(chunkValues == MaxSamples,
        "SZ3 dataset chunk size must match the elaborated capacity")
      val indices = RepresentativeFrameData.parseChunkIndices(
        sys.env.getOrElse("SZ3_DATASET_CHUNK_INDICES",
          throw new IllegalArgumentException(
            "SZ3_DATASET_CHUNK_INDICES is required with SZ3_DATASET_PATH")))
      RepresentativeFrameData.loadLittleEndianUInt16Chunks(
        path, chunkValues, indices).map { chunk =>
        Frame(s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
          3000 + chunk.index, chunk.values.map(_.toInt),
          DatasetAbsErrorBound, chunk.index, chunk.chunkCount, chunk.startElement)
      }
    }
    val syntheticFrames = Seq(
      Frame("predictable_8", 500, Seq.fill(8)(0), 3),
      Frame(
        "smooth_32",
        501,
        Seq.tabulate(32)(index => index * 4),
        2
      ),
      Frame(
        "mixed_32",
        502,
        Seq.tabulate(32)(index =>
          if (index % 8 == 0) Int.MaxValue - index
          else index * 3),
        1
      ),
      Frame(
        "alternating_extremes_64",
        503,
        Seq.tabulate(64)(index =>
          if (index % 2 == 0) Int.MaxValue
          else Int.MinValue + 1),
        1
      )
    )

    val frames = datasetFrames.getOrElse(syntheticFrames)
    val encoded = ArrayBuffer.empty[Encoded]
    test(frequencyRecipe(
      useSynchronousReconstructedBuffer,
      useExplicitDenseSideStorage,
      useExplicitEntropyByteStorage,
      useExplicitEntropySymbolStorage,
      useExplicitForwardReconstructedStorage,
      useParallelForwardReconstructedReads,
      useDualPortForwardReconstructedReads
    ))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0"))
      )) { dut =>
      initializeForward(dut)
      frames.foreach(frame => encoded += encode(dut, frame))
    }

    assert(encoded.size == frames.size)
    StagedArtifactDirectory.foreach { directory =>
      Files.createDirectories(directory)
      encoded.foreach { result =>
        require(
          result.frame.datasetChunkIndex >= 0,
          "SZ3_STAGED_ARTIFACT_DIR is only valid for indexed dataset chunks"
        )
        val fileName = f"chunk_${result.frame.datasetChunkIndex}%06d.staged.bin"
        Files.write(
          directory.resolve(fileName),
          result.bytes.map(_.toByte).toArray
        )
      }
    }
    val inverseMeasurements = ArrayBuffer.empty[Measurement]
    test(new Sz3StagedToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      useSynchronousReconstructedBuffer =
        useSelectedInverseRecipe ||
          useSynchronousReconstructedBuffer,
      usePipelinedReconstructor =
        useSelectedInverseRecipe || usePipelinedReconstructor,
      useRegisteredVisitHandoff =
        useSelectedInverseRecipe ||
          useRegisteredInverseVisitHandoff,
      useSharedInverseValueStore =
        useSelectedInverseRecipe || useSharedInverseValueStore,
      usePrefetchedSharedInverseValueStore =
        useSelectedInverseRecipe ||
          usePrefetchedSharedInverseValueStore,
      useDualBankSharedInverseValueStore =
        useSelectedInverseRecipe,
      useRegisteredTreeByteHandoff =
        useSelectedInverseRecipe,
      useSynchronousStagedPayloadStorage =
        useSelectedInverseRecipe,
      useDirectTreeDecoder = useSelectedInverseRecipe,
      useStreamingTreeParser = useSelectedInverseRecipe,
      useRegisteredCollectionDecode = useSelectedInverseRecipe,
      usePipelinedCollectionDecode =
        usePipelinedCollectionDecode,
      useSynchronousUnpredictableQueue =
        useExplicitUnpredictableQueue,
      useExplicitBlockRamUnpredictableQueue =
        useExplicitUnpredictableQueue
    ))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0"))
      )) { dut =>
      initializeInverse(dut)
      encoded.foreach(frame =>
        inverseMeasurements += decodeAndCheck(dut, frame))
    }

    assert(inverseMeasurements.size == encoded.size)
    encoded.zip(inverseMeasurements).foreach {
      case (result, inverseMeasurement) =>
        val measurement = result.measurement
        println(
          "SZ3_CYCLE_RESULT" +
            s"|name=${result.frame.label}" +
            s"|sample_count=${result.frame.values.size}" +
            s"|sample_bits=32" +
            s"|source_sample_bits=${if (result.frame.datasetChunkIndex >= 0) 16 else 32}" +
            s"|dataset_chunk_index=${result.frame.datasetChunkIndex}" +
            s"|dataset_chunk_count=${result.frame.datasetChunkCount}" +
            s"|source_start_element=${result.frame.sourceStartElement}" +
            s"|is_final_chunk=${result.frame.datasetChunkIndex >= 0 && result.frame.datasetChunkIndex == result.frame.datasetChunkCount - 1}" +
            s"|abs_error_bound=${result.frame.absErrorBound}" +
            s"|max_abs_error=${inverseMeasurement.maxAbsError}" +
            s"|staged_bytes=${result.bytes.size}" +
            s"|config_to_first_output_cycles=" +
              s"${measurement.configToFirstOutputCycles}" +
            s"|config_to_result_cycles=" +
              s"${measurement.configToResultCycles}" +
            s"|input_span_cycles=${measurement.inputSpanCycles}" +
            s"|output_span_cycles=${measurement.outputSpanCycles}" +
            s"|inverse_config_to_first_output_cycles=" +
              s"${inverseMeasurement.configToFirstOutputCycles}" +
            s"|inverse_config_to_result_cycles=" +
              s"${inverseMeasurement.configToResultCycles}" +
            s"|inverse_input_span_cycles=" +
              s"${inverseMeasurement.inputSpanCycles}" +
            s"|inverse_output_span_cycles=" +
              s"${inverseMeasurement.outputSpanCycles}"
        )
    }
  }
}
