/*
 * ReMoZ | sz3 | Sz3ExternalFileCodecSpec
 *
 * - Assemble exact file bytes and invert them through the backend boundary.
 * - Drain a mismatched backend response and accept a clean frame.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.formats.sz3.{
  Sz3LocalContainerConstants,
  Sz3LocalSavedConfigConstants
}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Verifies the complete SZ3 file recipes with a transparent external service.
  *
  * Identity bytes are intentional here: the controllers treat the backend as
  * opaque, so these tests can exhaustively check transaction ordering, exact
  * SZ3 file bytes, cross-metadata validation, failure draining, and reuse
  * without embedding a non-synthesizable Zstd model inside either DUT.
  */
class Sz3ExternalFileCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete SZ3 external-file codec pair"

  private val MaxSamples = 2
  private val MaxCodeEntries = 2
  private val MaxCodeBits = 2
  private val MaxEntropyBytes = 1
  private val MaxStagedBytes = 128
  private val MaxCompressedBytes = 128
  private val ErrorBoundBits = BigInt("3ff0000000000000", 16)
  private val Values = Seq(0, Int.MaxValue)

  private case class ExternalTransaction(
      frameId: Int,
      staged: Seq[Int],
      file: Seq[Int]
  )

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def driveByte(
      beat: ByteBeat,
      data: Seq[Int],
      index: Int
  ): Unit = {
    beat.data.poke(data.lift(index).getOrElse(0).U)
    beat.nBytes.poke(1.U)
    beat.frameStart.poke((index == 0).B)
    beat.frameEnd.poke((index == data.size - 1).B)
  }

  private def expectedSavedConfig: Seq[Int] =
    Seq(33, 1, 2, 2) ++ le(2, 8) ++
      Seq(
        Sz3LocalSavedConfigConstants.CompressionAlgorithmInterpolation,
        Sz3LocalSavedConfigConstants.ErrorBoundModeAbsolute
      ) ++
      le(ErrorBoundBits, 8) ++ Seq(0xa0,
        Sz3LocalSavedConfigConstants.DataTypeFloat) ++
      le(65536, 4) ++ le(128, 4) ++
      Seq(Sz3LocalSavedConfigConstants.DimensionCount)

  private def expectedFile(staged: Seq[Int]): Seq[Int] = {
    val payload = le(staged.size, 8) ++ staged
    le(Sz3LocalContainerConstants.Magic, 4) ++
      le(Sz3LocalContainerConstants.Version, 4) ++
      le(payload.size, 8) ++ payload ++ expectedSavedConfig
  }

  private def initializeForward(
      dut: Sz3SampleToExternalFileCompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def runForward(
      dut: Sz3SampleToExternalFileCompressor,
      frameId: Int,
      stagedCountDelta: Int,
      expectedStatus: StreamStatus.Type
  ): ExternalTransaction = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(Values.size.U)
    dut.io.cfg.bits.absErrorBound.poke(1.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var sampleIndex = 0
    var requestSeen = false
    var requestStagedCount = 0
    val staged = ArrayBuffer.empty[Int]
    var stagedComplete = false
    var cycles = 0
    while (!stagedComplete && cycles < 8000) {
      val offer = sampleIndex < Values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(bits(Values(sampleIndex)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sampleIndex == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sampleIndex == Values.size - 1).B)
      }
      val sampleFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        dut.io.zstdRequest.bits.frameId.expect(frameId.U)
        dut.io.zstdRequest.bits.sampleCount.expect(Values.size.U)
        requestStagedCount =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
        requestSeen = true
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        staged += dut.io.zstdInput.bits.data.peek().litValue.toInt
        stagedComplete =
          dut.io.zstdInput.bits.frameEnd.peek().litToBoolean
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        val earlyStatus = dut.io.result.bits.status.peek().litValue
        fail(
          s"forward core ended before the external response: " +
            s"status=$earlyStatus staged=${staged.size}/" +
            s"$requestStagedCount")
      }
      dut.clock.step()
      if (sampleFire) sampleIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(requestSeen)
    assert(staged.nonEmpty)
    assert(staged.size == requestStagedCount)

    val responseStagedCount =
      requestStagedCount + stagedCountDelta
    dut.io.zstdResponse.bits.descriptor.frameId.poke(frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount
      .poke(responseStagedCount.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(staged.size.U)
    dut.io.zstdResponse.bits.status.poke(StreamStatus.Success)
    dut.io.zstdResponse.valid.poke(true.B)
    cycles = 0
    while (!dut.io.zstdResponse.ready.peek().litToBoolean &&
        cycles < 200) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 200)
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    val file = ArrayBuffer.empty[Int]
    var send = 0
    var resultSeen = false
    cycles = 0
    while (!resultSeen && cycles < 4000) {
      val offer = send < staged.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) {
        driveByte(dut.io.zstdOutput.bits, staged.toSeq, send)
      }
      val outputFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        file += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(expectedStatus)
        dut.io.result.bits.inputItems.expect(Values.size.U)
        if (expectedStatus == StreamStatus.Success) {
          dut.io.result.bits.outputBytes(0).expect(file.size.U)
        } else {
          dut.io.result.bits.outputBytes(0).expect(0.U)
        }
        resultSeen = true
      }
      dut.clock.step()
      if (outputFire) send += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 4000)
    assert(resultSeen)
    assert(send == staged.size)

    ExternalTransaction(frameId, staged.toSeq, file.toSeq)
  }

  private def initializeInverse(
      dut: Sz3ExternalFileToSampleDecompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def runInverse(
      dut: Sz3ExternalFileToSampleDecompressor,
      transaction: ExternalTransaction,
      file: Seq[Int],
      expectedStatus: StreamStatus.Type,
      expectedValues: Seq[Int]
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(transaction.frameId.U)
    dut.io.cfg.bits.fileByteCount.poke(file.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var send = 0
    var requestSeen = false
    var requestedStaged = 0
    var requestedCompressed = 0
    val compressed = ArrayBuffer.empty[Int]
    var cycles = 0
    while ((send < file.size || !requestSeen ||
        compressed.size < transaction.staged.size) &&
        cycles < 4000) {
      val offer = send < file.size
      dut.io.in.valid.poke(offer.B)
      if (offer) driveByte(dut.io.in.bits, file, send)
      val inputFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        dut.io.zstdRequest.bits.frameId.expect(transaction.frameId.U)
        requestedStaged =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
        requestedCompressed =
          dut.io.zstdRequest.bits.compressedByteCount.peek().litValue.toInt
        requestSeen = true
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        compressed += dut.io.zstdInput.bits.data.peek().litValue.toInt
      }
      dut.clock.step()
      if (inputFire) send += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 4000)
    assert(send == file.size)
    assert(requestSeen)
    assert(requestedStaged == transaction.staged.size)
    assert(requestedCompressed == transaction.staged.size)
    assert(compressed.toSeq == transaction.staged)

    dut.io.zstdResponse.bits.descriptor.frameId
      .poke(transaction.frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount
      .poke(requestedStaged.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(requestedCompressed.U)
    dut.io.zstdResponse.bits.status.poke(StreamStatus.Success)
    dut.io.zstdResponse.valid.poke(true.B)
    while (!dut.io.zstdResponse.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    val observed = ArrayBuffer.empty[BigInt]
    var stagedSend = 0
    var resultSeen = false
    cycles = 0
    while (!resultSeen && cycles < 2000) {
      val offer = stagedSend < transaction.staged.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) {
        driveByte(
          dut.io.zstdOutput.bits,
          transaction.staged,
          stagedSend
        )
      }
      val stagedFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(transaction.frameId.U)
        dut.io.result.bits.status.expect(expectedStatus)
        dut.io.result.bits.inputItems.expect(file.size.U)
        dut.io.result.bits.outputItems(0).expect(expectedValues.size.U)
        resultSeen = true
      }
      dut.clock.step()
      if (stagedFire) stagedSend += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 2000)
    assert(resultSeen)
    assert(stagedSend == transaction.staged.size)
    assert(observed.toSeq == expectedValues.map(bits))
  }

  it should "assemble exact file bytes and invert them through the backend boundary" in {
    var transaction: ExternalTransaction = null
    test(new Sz3SampleToExternalFileCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      MaxCompressedBytes
    )) { dut =>
      initializeForward(dut)
      transaction = runForward(
        dut,
        frameId = 70,
        stagedCountDelta = 0,
        expectedStatus = StreamStatus.Success
      )
      assert(transaction.file == expectedFile(transaction.staged))
    }

    test(new Sz3ExternalFileToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      MaxCompressedBytes,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true
    )) { dut =>
      initializeInverse(dut)
      runInverse(
        dut,
        transaction,
        transaction.file,
        StreamStatus.Success,
        Values
      )
    }
  }

  it should "drain a mismatched backend response and accept a clean frame" in {
    test(new Sz3SampleToExternalFileCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      MaxCompressedBytes
    )) { dut =>
      initializeForward(dut)
      val rejected = runForward(
        dut,
        frameId = 71,
        stagedCountDelta = -1,
        expectedStatus = StreamStatus.LengthMismatch
      )
      assert(rejected.file.isEmpty)

      val clean = runForward(
        dut,
        frameId = 72,
        stagedCountDelta = 0,
        expectedStatus = StreamStatus.Success
      )
      assert(clean.file == expectedFile(clean.staged))
    }
  }

  it should "reject outer/inner metadata disagreement before output and recover" in {
    var transaction: ExternalTransaction = null
    test(new Sz3SampleToExternalFileCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      MaxCompressedBytes
    )) { dut =>
      initializeForward(dut)
      transaction = runForward(
        dut,
        frameId = 73,
        stagedCountDelta = 0,
        expectedStatus = StreamStatus.Success
      )
    }

    val configStart =
      transaction.file.size - expectedSavedConfig.size
    val absoluteErrorStart = configStart + 14
    val mismatchedFile =
      transaction.file.patch(
        absoluteErrorStart,
        le(BigInt("4000000000000000", 16), 8),
        8
      )

    test(new Sz3ExternalFileToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      MaxCompressedBytes,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useIncrementalTreeValidation = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true,
      useRegisteredFileErrorHandoff = true,
      useRegisteredResultPreparation = true,
      useRegisteredDescriptorHandoff = true,
      useRegisteredDecodedDescriptorHandoff = true,
      useRegisteredTraversalErrorHandoff = true,
      useRegisteredStagedInfoValidation = true,
      useRegisteredConfigValidation = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq(
        "--output-split", "0", "--output-split-cfuncs", "0"))
    )) { dut =>
      initializeInverse(dut)
      runInverse(
        dut,
        transaction,
        mismatchedFile,
        StreamStatus.ProtocolViolation,
        Seq.empty
      )
      runInverse(
        dut,
        transaction.copy(frameId = 74),
        transaction.file,
        StreamStatus.Success,
        Values
      )
    }
  }

  it should "preserve complete file bytes across isolated timing boundaries" in {
    test(new Sz3SampleToExternalFileCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      MaxCompressedBytes,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSidePrevalidation = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredStagedCompletionHandoff = true,
      useIsolatedStagedOutputReady = true,
      useIsolatedFileOutputReady = true,
      useRegisteredFileErrorHandoff = true,
      useRegisteredFileCompletionHandoff = true,
      useBoundedFileCounters = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredChildErrorHandoff = true
    )) { dut =>
      initializeForward(dut)
      val transaction = runForward(
        dut,
        frameId = 175,
        stagedCountDelta = 0,
        expectedStatus = StreamStatus.Success
      )
      assert(transaction.file == expectedFile(transaction.staged))
    }
  }

  it should "preserve staged and complete file bytes across timing recipes" in {
    var baseline: ExternalTransaction = null
    var iterative: ExternalTransaction = null
    var pipelinedHistogram: ExternalTransaction = null
    var parentTable: ExternalTransaction = null
    var eagerDenseSide: ExternalTransaction = null
    var iterativeQuantizer: ExternalTransaction = null
    var trustedCodebook: ExternalTransaction = null
    var registeredDenseSide: ExternalTransaction = null
    var prevalidation: ExternalTransaction = null
    var denseIndex: ExternalTransaction = null
    var trustedTree: ExternalTransaction = null
    var finalFrequency: ExternalTransaction = null
    var registeredReplay: ExternalTransaction = null
    var registeredMetadata: ExternalTransaction = null
    var registeredEntropyTree: ExternalTransaction = null
    var registeredStagedOutput: ExternalTransaction = null

    Seq(
      (false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false),
      (true, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false),
      (true, true, false, false, false, false, false, false, false, false, false, false, false, false, false, false),
      (true, true, true, false, false, false, false, false, false, false, false, false, false, false, false, false),
      (true, true, true, true, false, false, false, false, false, false, false, false, false, false, false, false),
      (true, true, true, true, true, false, false, false, false, false, false, false, false, false, false, false),
      (true, true, true, true, true, true, true, false, false, false, false, false, false, false, false, false),
      (true, true, true, true, true, true, true, true, false, false, false, false, false, false, false, false),
      (true, true, true, true, true, true, true, false, true, false, false, false, false, false, false, false),
      (true, true, true, true, true, true, true, false, true, true, false, false, false, false, false, false),
      (true, true, true, true, true, true, true, false, true, true, true, false, false, false, false, false),
      (true, true, true, true, true, true, true, false, true, true, true, true, false, false, false, false),
      (true, true, true, true, true, true, true, false, true, true, true, true, true, false, false, false),
      (true, true, true, true, true, true, true, false, true, true, true, true, true, true, false, false),
      (true, true, true, true, true, true, true, false, true, true, true, true, true, true, true, false),
      (true, true, true, true, true, true, true, false, true, true, true, true, true, true, true, true)
    ).foreach {
      case (
          useIterativeHuffmanBuilder,
          usePipelinedSparseHistogram,
          useParentTableCodebookConverter,
          useEagerCaptureDenseSideReader,
          useIterativeQuantizer,
          useRegisteredVisitHandoff,
          useTrustedCodebookHandoff,
          useRegisteredDenseSideHandoff,
          useRegisteredDenseSidePrevalidation,
          useRegisteredDenseIndexHandoff,
          useTrustedTreeSerialization,
          useEarlySuccessResultPreparation,
          useRegisteredEntropyReplayHandoff,
          useRegisteredStorageMetadataHandoff,
          useRegisteredEntropyTreeHandoff,
          useRegisteredStagedOutputHandoff
      ) =>
      test(new Sz3SampleToExternalFileCompressor(
        MaxSamples,
        MaxCodeEntries,
        MaxCodeBits,
        MaxStagedBytes,
        MaxCompressedBytes,
        moduleId = 474,
        useIterativeHuffmanBuilder = useIterativeHuffmanBuilder,
        usePipelinedSparseHistogram = usePipelinedSparseHistogram,
        useParentTableCodebookConverter = useParentTableCodebookConverter,
        useEagerCaptureDenseSideReader = useEagerCaptureDenseSideReader,
        useIterativeQuantizer = useIterativeQuantizer,
        useRegisteredVisitHandoff = useRegisteredVisitHandoff,
        useTrustedCodebookHandoff = useTrustedCodebookHandoff,
        useRegisteredDenseSideHandoff = useRegisteredDenseSideHandoff,
        useRegisteredDenseSidePrevalidation =
          useRegisteredDenseSidePrevalidation,
        useRegisteredDenseIndexHandoff = useRegisteredDenseIndexHandoff,
        useTrustedTreeSerialization = useTrustedTreeSerialization,
        useEarlySuccessResultPreparation =
          useEarlySuccessResultPreparation,
        useRegisteredEntropyReplayHandoff =
          useRegisteredEntropyReplayHandoff,
        useRegisteredStorageMetadataHandoff =
          useRegisteredStorageMetadataHandoff,
        useRegisteredEntropyTreeHandoff =
          useRegisteredEntropyTreeHandoff,
        useRegisteredStagedOutputHandoff =
          useRegisteredStagedOutputHandoff
      )) { dut =>
        initializeForward(dut)
        val transaction = runForward(
          dut,
          frameId = 75,
          stagedCountDelta = 0,
          expectedStatus = StreamStatus.Success
        )
        assert(transaction.file == expectedFile(transaction.staged))
        if (useRegisteredStagedOutputHandoff) registeredStagedOutput = transaction
        else if (useRegisteredEntropyTreeHandoff) registeredEntropyTree = transaction
        else if (useRegisteredStorageMetadataHandoff) registeredMetadata = transaction
        else if (useRegisteredEntropyReplayHandoff) registeredReplay = transaction
        else if (useEarlySuccessResultPreparation) finalFrequency = transaction
        else if (useTrustedTreeSerialization) trustedTree = transaction
        else if (useRegisteredDenseIndexHandoff) denseIndex = transaction
        else if (useRegisteredDenseSidePrevalidation) prevalidation = transaction
        else if (useRegisteredDenseSideHandoff) registeredDenseSide = transaction
        else if (useTrustedCodebookHandoff) trustedCodebook = transaction
        else if (useIterativeQuantizer) iterativeQuantizer = transaction
        else if (useEagerCaptureDenseSideReader) eagerDenseSide = transaction
        else if (useParentTableCodebookConverter) parentTable = transaction
        else if (usePipelinedSparseHistogram) pipelinedHistogram = transaction
        else if (useIterativeHuffmanBuilder) iterative = transaction
        else baseline = transaction
      }
    }

    assert(baseline != null)
    assert(iterative != null)
    assert(pipelinedHistogram != null)
    assert(parentTable != null)
    assert(eagerDenseSide != null)
    assert(iterativeQuantizer != null)
    assert(trustedCodebook != null)
    assert(registeredDenseSide != null)
    assert(prevalidation != null)
    assert(denseIndex != null)
    assert(trustedTree != null)
    assert(finalFrequency != null)
    assert(registeredReplay != null)
    assert(registeredMetadata != null)
    assert(registeredEntropyTree != null)
    assert(registeredStagedOutput != null)
    assert(baseline.staged == iterative.staged)
    assert(baseline.file == iterative.file)
    assert(baseline.staged == pipelinedHistogram.staged)
    assert(baseline.file == pipelinedHistogram.file)
    assert(baseline.staged == parentTable.staged)
    assert(baseline.file == parentTable.file)
    assert(baseline.staged == eagerDenseSide.staged)
    assert(baseline.file == eagerDenseSide.file)
    assert(baseline.staged == iterativeQuantizer.staged)
    assert(baseline.file == iterativeQuantizer.file)
    assert(baseline.staged == trustedCodebook.staged)
    assert(baseline.file == trustedCodebook.file)
    assert(baseline.staged == registeredDenseSide.staged)
    assert(baseline.file == registeredDenseSide.file)
    assert(baseline.staged == prevalidation.staged)
    assert(baseline.file == prevalidation.file)
    assert(baseline.staged == denseIndex.staged)
    assert(baseline.file == denseIndex.file)
    assert(baseline.staged == trustedTree.staged)
    assert(baseline.file == trustedTree.file)
    assert(baseline.staged == finalFrequency.staged)
    assert(baseline.file == finalFrequency.file)
    assert(baseline.staged == registeredReplay.staged)
    assert(baseline.file == registeredReplay.file)
    assert(baseline.staged == registeredMetadata.staged)
    assert(baseline.file == registeredMetadata.file)
    assert(baseline.staged == registeredEntropyTree.staged)
    assert(baseline.file == registeredEntropyTree.file)
    assert(baseline.staged == registeredStagedOutput.staged)
    assert(baseline.file == registeredStagedOutput.file)
  }
}
