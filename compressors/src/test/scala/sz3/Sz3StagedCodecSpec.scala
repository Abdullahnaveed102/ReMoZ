/*
 * ReMoZ | sz3 | Sz3StagedCodecSpec
 *
 * - Round-trip predictable, mixed, and all-unpredictable frames.
 * - Emit byte-identical staged frames across timing recipes.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Verifies the complete bounded SZ3 sample/staged boundaries.
  *
  * The two directions are simulated separately and connected by the exact
  * bytes emitted by the forward DUT. This keeps failures attributable to one
  * boundary while still exercising a genuine compression/decompression
  * round trip. It also avoids requiring a particular simulator backend for
  * this comparatively large composition.
  */
class Sz3StagedCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete bounded SZ3 staged codec pair"

  private case class SourceFrame(
      frameId: Int,
      values: Seq[Int],
      absErrorBound: Int
  )

  private case class StagedFrame(
      frameId: Int,
      values: Seq[Int],
      absErrorBound: Int,
      bytes: Seq[Int]
  )

  private val MaxSamples = 2
  private val MaxCodeEntries = 2
  private val MaxCodeBits = 2
  private val MaxEntropyBytes =
    (MaxSamples * MaxCodeBits + 7) / 8
  private val MaxStagedBytes = 128

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def initializeForward(
      dut: Sz3SampleToStagedCompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def produceFrame(
      dut: Sz3SampleToStagedCompressor,
      source: SourceFrame
  ): StagedFrame = {
    dut.io.cfg.bits.frameId.poke(source.frameId.U)
    dut.io.cfg.bits.sampleCount.poke(source.values.size.U)
    dut.io.cfg.bits.absErrorBound.poke(source.absErrorBound.U)
    dut.io.cfg.valid.poke(true.B)

    var startCycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean &&
        startCycles < 100) {
      dut.clock.step()
      startCycles += 1
    }
    assert(startCycles < 100)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val bytes = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var send = 0
    var infoSeen = false
    var reportedCount = -1
    var resultSeen = false
    var cycles = 0

    val cycleLimit = math.max(4000, source.values.size * 128 + 32768)
    while (!resultSeen && cycles < cycleLimit) {
      val offerInput = send < source.values.size
      dut.io.in.valid.poke(offerInput.B)
      if (offerInput) {
        dut.io.in.bits.samples(0).poke(bits(source.values(send)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (send == source.values.size - 1).B)
      }

      val inputFire =
        offerInput && dut.io.in.ready.peek().litToBoolean
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(source.frameId.U)
        dut.io.info.bits.sampleCount.expect(source.values.size.U)
        reportedCount =
          dut.io.info.bits.stagedByteCount.peek().litValue.toInt
        infoSeen = true
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        assert(infoSeen, "frame info must precede the first staged byte")
        dut.io.out.bits.nBytes.expect(1.U)
        bytes += ((
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(source.frameId.U)
        val status = dut.io.result.bits.status.peek().litValue
        assert(
          status == StreamStatus.Success.litValue,
          s"forward frame ${source.frameId} failed with status=$status, " +
            s"sent=$send/${source.values.size}, bytes=${bytes.size}, " +
            s"reportedCount=$reportedCount, infoSeen=$infoSeen"
        )
        dut.io.result.bits.inputItems.expect(source.values.size.U)
        dut.io.result.bits.outputItems(0).expect(bytes.size.U)
        dut.io.result.bits.outputBytes(0).expect(bytes.size.U)
        resultSeen = true
      }

      dut.clock.step()
      if (inputFire) send += 1
      cycles += 1
    }

    assert(cycles < cycleLimit)
    assert(resultSeen)
    assert(send == source.values.size)
    assert(infoSeen)
    assert(reportedCount == bytes.size)
    assert(bytes.nonEmpty)
    assert(bytes.zipWithIndex.forall {
      case ((_, start, end), index) =>
        start == (index == 0) &&
          end == (index == bytes.size - 1)
    })
    dut.io.in.valid.poke(false.B)

    StagedFrame(
      source.frameId,
      source.values,
      source.absErrorBound,
      bytes.map(_._1).toSeq
    )
  }

  private def initializeInverse(
      dut: Sz3StagedToSampleDecompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def consumeFrame(
      dut: Sz3StagedToSampleDecompressor,
      frame: StagedFrame,
      expectedStatus: StreamStatus.Type,
      expectedValues: Seq[Int]
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frame.frameId.U)
    dut.io.cfg.bits.stagedByteCount.poke(frame.bytes.size.U)
    dut.io.cfg.valid.poke(true.B)

    var startCycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean &&
        startCycles < 100) {
      dut.clock.step()
      startCycles += 1
    }
    assert(startCycles < 100)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
    var send = 0
    var infoSeen = false
    var resultSeen = false
    var cycles = 0

    val cycleLimit = math.max(
      800,
      frame.values.size * 128 + frame.bytes.size * 8 + 32768)
    while (!resultSeen && cycles < cycleLimit) {
      val inputAllowed = cycles % 4 != 1
      val outputAllowed = cycles % 3 != 1
      val offerInput = send < frame.bytes.size && inputAllowed
      dut.io.in.valid.poke(offerInput.B)
      if (send < frame.bytes.size) {
        dut.io.in.bits.data.poke(frame.bytes(send).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (send == frame.bytes.size - 1).B)
      }
      dut.io.out.ready.poke(outputAllowed.B)

      val inputFire =
        offerInput && dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean && outputAllowed) {
        dut.io.out.bits.nSamples.expect(1.U)
        observed += ((
          dut.io.out.bits.samples(0).peek().litValue,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(frame.frameId.U)
        dut.io.info.bits.sampleCount.expect(frame.values.size.U)
        dut.io.info.bits.absErrorBound.expect(frame.absErrorBound.U)
        infoSeen = true
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(expectedStatus)
        dut.io.result.bits.inputItems.expect(frame.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(expectedValues.size.U)
        dut.io.result.bits.outputBytes(0).expect(
          (expectedValues.size * 4).U)
        resultSeen = true
      }

      dut.clock.step()
      if (inputFire) send += 1
      cycles += 1
    }

    assert(
      cycles < cycleLimit,
      s"inverse frame ${frame.frameId} timed out: " +
        s"sent=$send/${frame.bytes.size}, observed=${observed.size}"
    )
    assert(resultSeen)
    assert(send == frame.bytes.size)
    if (expectedStatus == StreamStatus.Success) {
      assert(infoSeen)
    }
    assert(observed.map(_._1).toSeq == expectedValues.map(bits))
    assert(observed.zipWithIndex.forall {
      case ((_, start, end), index) =>
        start == (index == 0) &&
          end == (index == expectedValues.size - 1)
    })
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
  }

  it should "round-trip predictable, mixed, and all-unpredictable frames" in {
    val sources = Seq(
      SourceFrame(
        frameId = 60,
        values = Seq.fill(2)(0),
        absErrorBound = 3
      ),
      SourceFrame(
        frameId = 61,
        values = Seq(0, Int.MaxValue),
        absErrorBound = 1
      ),
      SourceFrame(
        frameId = 62,
        values = Seq(Int.MaxValue, Int.MinValue + 1),
        absErrorBound = 1
      )
    )

    val staged = ArrayBuffer.empty[StagedFrame]
    test(new Sz3SampleToStagedCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes
    )) { dut =>
      initializeForward(dut)
      sources.foreach(source =>
        staged += produceFrame(dut, source)
      )
    }

    assert(staged.size == sources.size)
    assert(
      staged(2).bytes.slice(65, 73) ==
        Seq(0xff, 0xff, 0xff, 0x7f, 0x01, 0x00, 0x00, 0x80)
    )
    assert(
      staged(1).bytes.slice(65, 69) ==
        Seq(0xff, 0xff, 0xff, 0x7f)
    )
    assert(
      staged(1).bytes.slice(69, 77) ==
        Seq(0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x03)
    )
    assert(
      staged(1).bytes.slice(96, 100) ==
        Seq(0x00, 0x80, 0x00, 0x00)
    )

    test(new Sz3StagedToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true
    )) { dut =>
      initializeInverse(dut)
      staged.reverse.foreach(frame =>
        consumeFrame(
          dut,
          frame,
          StreamStatus.Success,
          frame.values
        )
      )

      // Byte 36 is the least-significant byte of fixed beta = 1.0.
      val malformedBytes = staged.head.bytes.updated(
        36,
        staged.head.bytes(36) ^ 1
      )
      consumeFrame(
        dut,
        StagedFrame(63, staged.head.values,
          staged.head.absErrorBound, malformedBytes),
        StreamStatus.ProtocolViolation,
        Seq.empty
      )

      // A clean frame immediately following the rejection proves recovery.
      consumeFrame(
        dut,
        staged.head.copy(frameId = 64),
        StreamStatus.Success,
        staged.head.values
      )
    }
  }

  it should "emit byte-identical staged frames across timing recipes" in {
    val source = SourceFrame(
      frameId = 65,
      values = Seq(0, Int.MaxValue),
      absErrorBound = 1
    )

    var baselineBytes = Seq.empty[Int]
    var iterativeBytes = Seq.empty[Int]
    var pipelinedHistogramBytes = Seq.empty[Int]
    var parentTableBytes = Seq.empty[Int]
    var eagerDenseSideBytes = Seq.empty[Int]
    var iterativeQuantizerBytes = Seq.empty[Int]
    var trustedCodebookBytes = Seq.empty[Int]
    var registeredDenseSideBytes = Seq.empty[Int]
    var prevalidationBytes = Seq.empty[Int]
    var denseIndexBytes = Seq.empty[Int]
    var trustedTreeBytes = Seq.empty[Int]
    var finalFrequencyBytes = Seq.empty[Int]
    var registeredReplayBytes = Seq.empty[Int]
    var registeredMetadataBytes = Seq.empty[Int]
    var registeredEntropyTreeBytes = Seq.empty[Int]
    var registeredStagedOutputBytes = Seq.empty[Int]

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
      test(new Sz3SampleToStagedCompressor(
        MaxSamples,
        MaxCodeEntries,
        MaxCodeBits,
        MaxStagedBytes,
        moduleId = 472,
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
        val bytes = produceFrame(dut, source).bytes
        if (useRegisteredStagedOutputHandoff) registeredStagedOutputBytes = bytes
        else if (useRegisteredEntropyTreeHandoff) registeredEntropyTreeBytes = bytes
        else if (useRegisteredStorageMetadataHandoff) registeredMetadataBytes = bytes
        else if (useRegisteredEntropyReplayHandoff) registeredReplayBytes = bytes
        else if (useEarlySuccessResultPreparation) finalFrequencyBytes = bytes
        else if (useTrustedTreeSerialization) trustedTreeBytes = bytes
        else if (useRegisteredDenseIndexHandoff) denseIndexBytes = bytes
        else if (useRegisteredDenseSidePrevalidation) prevalidationBytes = bytes
        else if (useRegisteredDenseSideHandoff) registeredDenseSideBytes = bytes
        else if (useTrustedCodebookHandoff) trustedCodebookBytes = bytes
        else if (useIterativeQuantizer) iterativeQuantizerBytes = bytes
        else if (useEagerCaptureDenseSideReader) eagerDenseSideBytes = bytes
        else if (useParentTableCodebookConverter) parentTableBytes = bytes
        else if (usePipelinedSparseHistogram) pipelinedHistogramBytes = bytes
        else if (useIterativeHuffmanBuilder) iterativeBytes = bytes
        else baselineBytes = bytes
      }
    }

    var synchronousBufferBytes = Seq.empty[Int]
    test(new Sz3SampleToStagedCompressor(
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
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useSynchronousReconstructedBuffer = true
    )) { dut =>
      initializeForward(dut)
      synchronousBufferBytes =
        produceFrame(dut, source).bytes
    }

    var explicitProductionStorageBytes = Seq.empty[Int]
    test(new Sz3SampleToStagedCompressor(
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
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeForward(dut)
      explicitProductionStorageBytes = produceFrame(dut, source).bytes
    }

    assert(baselineBytes.nonEmpty)
    assert(baselineBytes == iterativeBytes)
    assert(baselineBytes == pipelinedHistogramBytes)
    assert(baselineBytes == parentTableBytes)
    assert(baselineBytes == eagerDenseSideBytes)
    assert(baselineBytes == iterativeQuantizerBytes)
    assert(baselineBytes == trustedCodebookBytes)
    assert(baselineBytes == registeredDenseSideBytes)
    assert(baselineBytes == prevalidationBytes)
    assert(baselineBytes == denseIndexBytes)
    assert(baselineBytes == trustedTreeBytes)
    assert(baselineBytes == finalFrequencyBytes)
    assert(baselineBytes == registeredReplayBytes)
    assert(baselineBytes == registeredMetadataBytes)
    assert(baselineBytes == registeredEntropyTreeBytes)
    assert(baselineBytes == registeredStagedOutputBytes)
    assert(baselineBytes == synchronousBufferBytes)
    assert(baselineBytes == explicitProductionStorageBytes)
  }
  it should "delay a child capacity error and recover the selected BRAM recipe" in {
    test(new Sz3SampleToStagedCompressor(
      maxSamples = 4,
      maxCodeEntries = 1,
      maxCodeBits = 1,
      maxStagedBytes = 128,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useRegisteredChildErrorHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeForward(dut)

      val failing = SourceFrame(700, Seq(0, 2, 4, 6), 1)
      dut.io.cfg.bits.frameId.poke(failing.frameId.U)
      dut.io.cfg.bits.sampleCount.poke(failing.values.size.U)
      dut.io.cfg.bits.absErrorBound.poke(failing.absErrorBound.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sent = 0
      var cycles = 0
      var failed = false
      while (!failed && cycles < 2000) {
        val offer = sent < failing.values.size
        dut.io.in.valid.poke(offer.B)
        if (offer) {
          dut.io.in.bits.samples(0).poke(bits(failing.values(sent)).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == failing.values.size - 1).B)
        }
        val fire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.frameId.expect(failing.frameId.U)
          dut.io.result.bits.status.expect(StreamStatus.CapacityExceeded)
          failed = true
        }
        dut.clock.step()
        if (fire) sent += 1
        cycles += 1
      }
      assert(failed)
      dut.io.in.valid.poke(false.B)

      val recovered = produceFrame(dut, SourceFrame(701, Seq(0), 1))
      assert(recovered.bytes.nonEmpty)
    }
  }

  it should "emit a complete frame through explicit dense-side storage" in {
    val source = SourceFrame(
      frameId = 70,
      values = Seq(0, Int.MaxValue),
      absErrorBound = 1
    )
    test(new Sz3SampleToStagedCompressor(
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
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeForward(dut)
      assert(produceFrame(dut, source).bytes.nonEmpty)
    }
  }

  it should "decode staged frames with the streaming-tree inverse recipe" in {
    val source = SourceFrame(
      frameId = 68,
      values = Seq.tabulate(MaxSamples)(index =>
        if (index % 2 == 0) Int.MaxValue
        else Int.MinValue + 1
      ),
      absErrorBound = 1
    )

    var staged = Option.empty[StagedFrame]
    test(new Sz3SampleToStagedCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes
    )) { dut =>
      initializeForward(dut)
      staged = Some(produceFrame(dut, source))
    }

    test(new Sz3StagedToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeInverse(dut)
      val frame = staged.get
      consumeFrame(
        dut,
        frame,
        StreamStatus.Success,
        frame.values
      )

      val malformedBytes = frame.bytes.updated(
        36,
        frame.bytes(36) ^ 1
      )
      consumeFrame(
        dut,
        StagedFrame(69, frame.values,
          frame.absErrorBound, malformedBytes),
        StreamStatus.ProtocolViolation,
        Seq.empty
      )
      consumeFrame(
        dut,
        frame.copy(frameId = 70),
        StreamStatus.Success,
        frame.values
      )
    }
  }

  it should "round-trip a full all-unpredictable production-depth frame" in {
    val capacity = 4096
    val amplitude = 500000000
    val adversarialValues = Array.fill(capacity)(0)
    adversarialValues(0) = -amplitude
    val maximumLevel =
      32 - Integer.numberOfLeadingZeros(capacity - 1)
    for (level <- maximumLevel to 1 by -1) {
      val stride = 1 << (level - 1)
      val blockSpan = 32 * stride
      val blockCount = (capacity - 1) / blockSpan + 1
      for (block <- 0 until blockCount) {
        val begin = block * blockSpan
        val end = math.min(begin + blockSpan, capacity - 1)
        val points = (end - begin) / stride + 1
        var point = 1
        while (point + 1 < points) {
          val current = begin + point * stride
          val prediction =
            (adversarialValues(current - stride).toLong +
              adversarialValues(current + stride).toLong) / 2L
          adversarialValues(current) =
            if (prediction >= 0L) -amplitude else amplitude
          point += 2
        }
        if (points % 2 == 0) {
          val current = begin + (points - 1) * stride
          val prediction =
            if (points < 4) {
              adversarialValues(current - stride).toLong
            } else {
              (-adversarialValues(current - 3 * stride).toLong +
                3L * adversarialValues(current - stride).toLong) / 2L
            }
          adversarialValues(current) =
            if (prediction >= 0L) -amplitude else amplitude
        }
      }
    }
    val source = SourceFrame(
      frameId = 4095,
      values = adversarialValues.toSeq,
      absErrorBound = 1
    )
    var staged = Option.empty[StagedFrame]

    test(new Sz3SampleToStagedCompressor(
      capacity,
      16,
      16,
      32768,
      useIterativeHuffmanBuilder = true,
      usePipelinedSparseHistogram = true,
      useParentTableCodebookConverter = true,
      useEagerCaptureDenseSideReader = true,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useTrustedCodebookHandoff = true,
      useRegisteredDenseSidePrevalidation = true,
      useSynchronousDenseSideStorage = true,
      useExplicitBlockRamDenseSideStorage = true,
      useRegisteredDenseIndexHandoff = true,
      useTrustedTreeSerialization = true,
      useEarlySuccessResultPreparation = true,
      useRegisteredEntropyReplayHandoff = true,
      useRegisteredStorageMetadataHandoff = true,
      useRegisteredEntropyTreeHandoff = true,
      useRegisteredStagedOutputHandoff = true,
      useSynchronousReconstructedBuffer = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useExplicitBlockRamEntropyByteStorage = true,
      useExplicitBlockRamEntropySymbolStorage = true,
      useRegisteredChildErrorHandoff = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeForward(dut)
      dut.clock.setTimeout(0)
      staged = Some(produceFrame(dut, source))
    }

    assert(staged.exists(_.bytes.size <= 32768))
    val stagedUnpredictableCount =
      staged.get.bytes.slice(57, 65).zipWithIndex.foldLeft(BigInt(0)) {
        case (count, (byte, index)) =>
          count | (BigInt(byte & 0xff) << (8 * index))
      }
    assert(stagedUnpredictableCount == capacity)
    test(new Sz3StagedToSampleDecompressor(
      capacity,
      16,
      16,
      8192,
      32768,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredTreeByteHandoff = true,
      useSynchronousStagedPayloadStorage = true,
      useDirectTreeDecoder = true,
      useStreamingTreeParser = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true,
      useSynchronousUnpredictableQueue = true,
      useExplicitBlockRamUnpredictableQueue = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeInverse(dut)
      dut.clock.setTimeout(0)
      consumeFrame(
        dut,
        staged.get,
        StreamStatus.Success,
        source.values
      )
    }
  }
}
