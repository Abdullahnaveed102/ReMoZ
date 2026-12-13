/*
 * ReMoZ | sz3 | Sz3ReconstructedValueBufferSyncMem
 *
 * Synchronous-memory candidate for the SZ3 reconstructed-value store.
 * - Definitions: Sz3ReconstructedValueBufferSelectable,
 *   EmitSz3ReconstructedValueBufferSyncMem, EmitSz3ReconstructedValueBufferSyncMem4096.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chisel3.experimental.{ChiselAnnotation, annotate}
import firrtl.AttributeAnnotation
import modularhwcomp.infrastructure.{ExplicitBlockRam1R1W, ExplicitBlockRam2R1W}
import modularhwcomp.protocol._

/**
  * Synchronous-memory candidate for the SZ3 reconstructed-value store.
  *
  * The public transaction and recovery contract matches
  * [[Sz3ReconstructedValueBuffer]], but one synchronous value-memory port
  * replaces the three asynchronous value reads. A visit is held internally
  * while the current source value and required reconstructed neighbours are
  * read in canonical order. Depending on compressor/decoder mode and visit
  * kind, zero through three reads precede the held operand response.
  *
  * When ordered draining is enabled, decoder reconstructions remain in that
  * same value memory after feedback completes and are then read in sample-index
  * order. Feedback and draining occupy disjoint phases, so one physical read
  * port serves both roles without duplicating the frame-value array. Optional
  * three-credit prefetch reserves queue capacity when a read is issued, decouples
  * synchronous responses from downstream ready, and sustains one ordered sample
  * per cycle after the initial read latency.
  *
  * Small instances retain exact register validity. Large instances instead
  * use a synchronous epoch-tag memory: reset performs one bounded tag sweep,
  * each frame advances the active epoch without clearing every entry, and the
  * sweep repeats only when the finite epoch wraps. This keeps stale-dependency
  * rejection exact without a resettable maxSamples-wide validity fanout.
  */
class Sz3ReconstructedValueBufferSyncMem(
    val maxSamples: Int = 64,
    val useEpochValidity: Boolean = false,
    val validityEpochBits: Int = 8,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRamValues: Boolean = false,
    val enableOrderedDrain: Boolean = false,
    val enableOrderedDrainPrefetch: Boolean = false,
    val enableParallelFeedbackReads: Boolean = false,
    val enableDualPortFeedbackReads: Boolean = false
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096,
    "Sz3ReconstructedValueBufferSyncMem supports 2..4096 entries")
  require(validityEpochBits >= 2 && validityEpochBits <= 16)
  require(!useBlockRamHint || useEpochValidity,
    "block-RAM hint requires epoch-tag validity storage")
  require(!useExplicitBlockRamValues || useEpochValidity,
    "explicit block RAM requires epoch-tag validity storage")
  require(!(useBlockRamHint && useExplicitBlockRamValues),
    "block-RAM hint and explicit value memory are separate candidates")
  require(!enableOrderedDrainPrefetch || enableOrderedDrain,
    "ordered-drain prefetch requires ordered draining")
  require(!enableParallelFeedbackReads || !enableOrderedDrain,
    "parallel feedback reads are a forward-only storage candidate")
  require(!enableDualPortFeedbackReads || !enableOrderedDrain,
    "dual-port feedback reads are a forward-only storage candidate")
  require(!enableDualPortFeedbackReads || useExplicitBlockRamValues,
    "dual-port feedback reads require explicit block RAM")
  require(!enableDualPortFeedbackReads || useEpochValidity,
    "dual-port feedback reads require epoch validity")
  require(!(enableDualPortFeedbackReads && enableParallelFeedbackReads),
    "dual-port and replicated feedback reads are separate candidates")

  private val countBits = log2Ceil(maxSamples + 1)
  private val addressBits = log2Ceil(maxSamples)

  val io = IO(new Sz3ReconstructedValueBufferIO(maxSamples))

  private val OrderedDrainPrefetchDepth = 3
  private val orderedDrainQueue =
    if (enableOrderedDrainPrefetch)
      Some(Module(new Queue(
        new SampleBeat(1, Sz3IntConstants.SampleBits),
        OrderedDrainPrefetchDepth)))
    else None
  private val inferredValues =
    if (useExplicitBlockRamValues) None
    else Some(SyncReadMem(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
  private val explicitValues =
    if (useExplicitBlockRamValues && !enableDualPortFeedbackReads)
      Some(Module(new ExplicitBlockRam1R1W(
        maxSamples, Sz3IntConstants.SampleBits)))
    else None
  private val dualPortValues =
    if (enableDualPortFeedbackReads)
      Some(Module(new ExplicitBlockRam2R1W(
        maxSamples, Sz3IntConstants.SampleBits)))
    else None
  explicitValues.foreach(_.io.clock := clock)
  dualPortValues.foreach(_.io.clock := clock)
  // The forward traversal needs the untouched source sample plus as many as
  // two reconstructed neighbours. The compact baseline serializes those
  // reads through one memory. This selectable candidate keeps three exact
  // replicas instead: preload and feedback writes update every copy, while a
  // visit reads current/first/second from independent ports in one cycle.
  // Replication deliberately trades BRAM for feedback bandwidth without
  // changing the scheduler, predictor, quantizer, or stored values.
  private val parallelFirstInferredValues =
    if (enableParallelFeedbackReads && !useExplicitBlockRamValues)
      Some(SyncReadMem(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
    else None
  private val parallelSecondInferredValues =
    if (enableParallelFeedbackReads && !useExplicitBlockRamValues)
      Some(SyncReadMem(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
    else None
  private val parallelFirstExplicitValues =
    if (enableParallelFeedbackReads && useExplicitBlockRamValues)
      Some(Module(new ExplicitBlockRam1R1W(
        maxSamples, Sz3IntConstants.SampleBits)))
    else None
  private val parallelSecondExplicitValues =
    if (enableParallelFeedbackReads && useExplicitBlockRamValues)
      Some(Module(new ExplicitBlockRam1R1W(
        maxSamples, Sz3IntConstants.SampleBits)))
    else None
  parallelFirstExplicitValues.foreach(_.io.clock := clock)
  parallelSecondExplicitValues.foreach(_.io.clock := clock)
  private val registerValid =
    if (useEpochValidity) None
    else Some(RegInit(VecInit(Seq.fill(maxSamples)(false.B))))
  private val validityTags =
    if (useEpochValidity && !enableDualPortFeedbackReads)
      Some(SyncReadMem(maxSamples, UInt(validityEpochBits.W)))
    else None
  private val dualPortValidityTags =
    if (enableDualPortFeedbackReads)
      Some(Module(new ExplicitBlockRam2R1W(
        maxSamples, validityEpochBits)))
    else None
  dualPortValidityTags.foreach(_.io.clock := clock)
  private val parallelFirstValidityTags =
    if (useEpochValidity && enableParallelFeedbackReads)
      Some(SyncReadMem(maxSamples, UInt(validityEpochBits.W)))
    else None
  private val parallelSecondValidityTags =
    if (useEpochValidity && enableParallelFeedbackReads)
      Some(SyncReadMem(maxSamples, UInt(validityEpochBits.W)))
    else None

  if (useBlockRamHint) {
    // Preserve the ordinary SyncReadMem behavioral model while attaching the
    // FIRRTL pass-through attribute that Vivado recognizes for BRAM inference.
    // This remains a selectable physical candidate because a hint is not a
    // correctness contract; post-route utilization decides whether to keep it.
    annotate(new ChiselAnnotation {
      override def toFirrtl =
        AttributeAnnotation(inferredValues.get.toTarget, "ram_style = \"block\"")
    })
    validityTags.foreach { tags =>
      annotate(new ChiselAnnotation {
        override def toFirrtl =
          AttributeAnnotation(tags.toTarget, "ram_style = \"block\"")
      })
    }
  }

  val currentEpochReg = RegInit(0.U(validityEpochBits.W))
  val activeEpochReg = RegInit(0.U(validityEpochBits.W))
  val clearingTagsReg = RegInit(useEpochValidity.B)
  val clearIndexReg = RegInit(0.U(addressBits.W))

  val activeReg = RegInit(false.B)
  val loadingReg = RegInit(false.B)
  val preloadSourceReg = RegInit(false.B)
  val responseValidReg = RegInit(false.B)
  val writePendingReg = RegInit(false.B)
  val readPendingReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val sampleCountReg = RegInit(1.U(countBits.W))
  val loadIndexReg = RegInit(0.U(countBits.W))
  val writeCountReg = RegInit(0.U(countBits.W))
  val pendingIndexReg = RegInit(0.U(addressBits.W))
  val pendingStartReg = RegInit(false.B)
  val pendingEndReg = RegInit(false.B)

  val visitReg = Reg(new Sz3InterpolationVisit(maxSamples))
  val responseReg =
    Reg(new Sz3InterpolationOperands(maxSamples))
  val originalValueReg =
    Reg(UInt(Sz3IntConstants.SampleBits.W))
  val firstValueReg =
    Reg(UInt(Sz3IntConstants.SampleBits.W))
  val secondValueReg =
    Reg(UInt(Sz3IntConstants.SampleBits.W))
  val totalReadsReg = RegInit(0.U(2.W))
  val issuedReadsReg = RegInit(0.U(2.W))
  val readRoleReg = RegInit(0.U(2.W))
  val drainingReg = RegInit(false.B)
  val drainReadPendingReg = RegInit(false.B)
  val orderedOutValidReg = RegInit(false.B)
  val drainIndexReg = RegInit(0.U(countBits.W))
  val orderedOutDataReg = Reg(UInt(Sz3IntConstants.SampleBits.W))
  val drainIssueIndexReg = RegInit(0.U(countBits.W))
  val drainResponseIndexReg = RegInit(0.U(countBits.W))
  val drainAllIssuedReg = RegInit(false.B)
  val drainReservedReg = RegInit(
    0.U(log2Ceil(OrderedDrainPrefetchDepth + 1).W)
  )

  val errorValidReg = RegInit(false.B)
  val errorStatusReg =
    RegInit(StreamStatus.ProtocolViolation)

  val requestedCount = io.cfg.bits.sampleCount
  val drainModeSupported =
    !enableOrderedDrain.B || !io.cfg.bits.preloadSource
  val cfgSupported =
    requestedCount >= 1.U &&
      requestedCount <= maxSamples.U &&
      requestedCount <= 4096.U &&
      drainModeSupported &&
      (!(enableParallelFeedbackReads || enableDualPortFeedbackReads).B ||
        io.cfg.bits.preloadSource)

  val epochExhausted =
    useEpochValidity.B && currentEpochReg.andR
  io.cfg.ready :=
    !activeReg && !responseValidReg && !writePendingReg &&
      !readPendingReg && !drainingReg && !drainReadPendingReg &&
      !orderedOutValidReg && drainReservedReg === 0.U &&
      !errorValidReg &&
      !clearingTagsReg && !epochExhausted
  io.load.ready := activeReg && loadingReg
  io.visit.ready :=
    activeReg && !loadingReg && !drainingReg && !responseValidReg &&
      !writePendingReg && !readPendingReg
  io.operands.valid := responseValidReg
  io.operands.bits := responseReg
  io.write.ready :=
    activeReg && !loadingReg && !drainingReg && writePendingReg &&
      !responseValidReg && !readPendingReg
  if (enableOrderedDrainPrefetch) {
    io.orderedOut <> orderedDrainQueue.get.io.deq
  } else {
    io.orderedOut.valid := orderedOutValidReg
    io.orderedOut.bits.samples(0) := orderedOutDataReg
    io.orderedOut.bits.nSamples := 1.U
    io.orderedOut.bits.frameStart := drainIndexReg === 0.U
    io.orderedOut.bits.frameEnd :=
      drainIndexReg === sampleCountReg - 1.U
  }
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  errorValidReg := false.B

  when(useEpochValidity.B && epochExhausted &&
      !clearingTagsReg && !activeReg &&
      !responseValidReg && !writePendingReg &&
      !readPendingReg && !drainingReg &&
      !drainReadPendingReg && !orderedOutValidReg &&
      drainReservedReg === 0.U) {
    clearingTagsReg := true.B
    clearIndexReg := 0.U
  }

  when(io.cfg.fire) {
    frameIdReg := io.cfg.bits.frameId
    sampleCountReg := Mux(cfgSupported, requestedCount, 1.U)
    preloadSourceReg := io.cfg.bits.preloadSource
    loadIndexReg := 0.U
    writeCountReg := 0.U
    responseValidReg := false.B
    writePendingReg := false.B
    readPendingReg := false.B
    drainingReg := false.B
    drainReadPendingReg := false.B
    orderedOutValidReg := false.B
    drainIssueIndexReg := 0.U
    drainResponseIndexReg := 0.U
    drainAllIssuedReg := false.B
    drainReservedReg := 0.U
    drainIndexReg := 0.U
    pendingIndexReg := 0.U
    pendingStartReg := false.B
    pendingEndReg := false.B
    totalReadsReg := 0.U
    issuedReadsReg := 0.U
    if (useEpochValidity) {
      val nextEpoch = currentEpochReg + 1.U
      currentEpochReg := nextEpoch
      activeEpochReg := nextEpoch
    } else {
      for (index <- 0 until maxSamples) {
        registerValid.get(index) := false.B
      }
    }

    when(cfgSupported) {
      activeReg := true.B
      loadingReg := io.cfg.bits.preloadSource
    }.otherwise {
      activeReg := false.B
      loadingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.load.fire) {
    val expectedLast =
      loadIndexReg === sampleCountReg - 1.U
    val malformed = io.load.bits.nSamples =/= 1.U
    val lengthMismatch =
      io.load.bits.frameStart =/= (loadIndexReg === 0.U) ||
        io.load.bits.frameEnd =/= expectedLast

    when(malformed || lengthMismatch) {
      activeReg := false.B
      loadingReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(
        malformed,
        StreamStatus.ProtocolViolation,
        StreamStatus.LengthMismatch
      )
    }.otherwise {
      when(expectedLast) {
        loadingReg := false.B
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  val currentInRange =
    io.visit.bits.currentIndex < sampleCountReg
  val firstInRange =
    io.visit.bits.firstIndex < sampleCountReg
  val secondInRange =
    io.visit.bits.secondIndex < sampleCountReg
  val currentAddress = io.visit.bits.currentIndex
  val firstAddress = io.visit.bits.firstIndex
  val secondAddress = io.visit.bits.secondIndex

  val zeroVisit =
    io.visit.bits.kind === Sz3InterpolationKind.Zero
  val linearVisit =
    io.visit.bits.kind === Sz3InterpolationKind.Linear
  val copyVisit =
    io.visit.bits.kind === Sz3InterpolationKind.CopyLeft
  val extrapolateVisit =
    io.visit.bits.kind ===
      Sz3InterpolationKind.LinearExtrapolate

  val zeroCanonical =
    io.visit.bits.visitOrdinal === 0.U &&
      io.visit.bits.currentIndex === 0.U &&
      io.visit.bits.firstIndex === 0.U &&
      io.visit.bits.secondIndex === 0.U &&
      io.visit.bits.level === 0.U &&
      io.visit.bits.stride === 0.U
  val currentKnownValid =
    if (useEpochValidity) true.B else registerValid.get(currentAddress)
  val firstKnownValid =
    if (useEpochValidity) true.B else registerValid.get(firstAddress)
  val secondKnownValid =
    if (useEpochValidity) true.B else registerValid.get(secondAddress)
  val requiredFirstValid =
    !zeroVisit && firstInRange && firstKnownValid
  val requiredSecondValid =
    (linearVisit || extrapolateVisit) &&
      secondInRange && secondKnownValid
  val unusedSecondCanonical =
    !copyVisit || io.visit.bits.secondIndex === 0.U
  val sourceCurrentValid =
    !preloadSourceReg ||
      (currentInRange && currentKnownValid)
  val visitIdentityValid =
    io.visit.bits.frameId === frameIdReg &&
      io.visit.bits.visitOrdinal === writeCountReg &&
      io.visit.bits.frameStart ===
        (writeCountReg === 0.U) &&
      io.visit.bits.frameEnd ===
        (writeCountReg === sampleCountReg - 1.U)
  val kindValid = Mux(
    zeroVisit,
    zeroCanonical,
    (linearVisit || copyVisit || extrapolateVisit) &&
      requiredFirstValid &&
      Mux(
        copyVisit,
        unusedSecondCanonical,
        requiredSecondValid
      )
  )
  val visitValid =
    visitIdentityValid && currentInRange &&
      sourceCurrentValid && kindValid

  val visitNeedsFirst = !zeroVisit
  val visitNeedsSecond =
    linearVisit || extrapolateVisit
  val visitReadCount = Wire(UInt(2.W))
  if (enableDualPortFeedbackReads) {
    // Port zero reads the original sample while port one reads the first
    // neighbour. Only a linear/extrapolation second neighbour needs another
    // cycle through port zero.
    visitReadCount := 1.U +& visitNeedsSecond.asUInt
  } else {
    visitReadCount :=
      preloadSourceReg.asUInt +&
        visitNeedsFirst.asUInt +&
        visitNeedsSecond.asUInt
  }

  val CurrentRole = 0.U(2.W)
  val FirstRole = 1.U(2.W)
  val SecondRole = 2.U(2.W)

  val startRead =
    io.visit.fire && visitValid &&
      visitReadCount =/= 0.U
  val continueRead =
    if (enableParallelFeedbackReads) false.B
    else readPendingReg && issuedReadsReg < totalReadsReg
  val feedbackIssueRead = startRead || continueRead

  val startReadAddress = Mux(
    preloadSourceReg,
    currentAddress,
    firstAddress
  )
  val startReadRole = Mux(
    preloadSourceReg,
    CurrentRole,
    FirstRole
  )
  val continuedReadAddress =
    if (enableDualPortFeedbackReads) visitReg.secondIndex
    else Mux(
      preloadSourceReg,
      Mux(
        issuedReadsReg === 1.U,
        visitReg.firstIndex,
        visitReg.secondIndex
      ),
      visitReg.secondIndex
    )
  val continuedReadRole =
    if (enableDualPortFeedbackReads) SecondRole
    else Mux(
      preloadSourceReg,
      Mux(
        issuedReadsReg === 1.U,
        FirstRole,
        SecondRole
      ),
      SecondRole
    )
  val feedbackReadAddress = Mux(
    startRead,
    startReadAddress,
    continuedReadAddress
  )
  val parallelFirstReadData =
    if (enableDualPortFeedbackReads) {
      val memory = dualPortValues.get
      memory.io.readEnable1 := startRead
      memory.io.readAddress1 := firstAddress
      memory.io.readData1
    } else if (enableParallelFeedbackReads) {
      if (useExplicitBlockRamValues) {
        val memory = parallelFirstExplicitValues.get
        memory.io.readEnable := startRead
        memory.io.readAddress := firstAddress
        memory.io.readData
      } else {
        parallelFirstInferredValues.get.read(firstAddress, startRead)
      }
    } else 0.U(Sz3IntConstants.SampleBits.W)
  val parallelSecondReadData =
    if (enableParallelFeedbackReads) {
      if (useExplicitBlockRamValues) {
        val memory = parallelSecondExplicitValues.get
        memory.io.readEnable := startRead
        memory.io.readAddress := secondAddress
        memory.io.readData
      } else {
        parallelSecondInferredValues.get.read(secondAddress, startRead)
      }
    } else 0.U(Sz3IntConstants.SampleBits.W)
  val drainOutputIsLast =
    drainIndexReg === sampleCountReg - 1.U
  val nextDrainIndex = drainIndexReg + 1.U
  val legacyFirstDrainRead =
    enableOrderedDrain.B && drainingReg &&
      !drainReadPendingReg && !orderedOutValidReg
  val legacyChainedDrainRead =
    enableOrderedDrain.B && io.orderedOut.fire &&
      !drainOutputIsLast
  val prefetchCanIssue =
    drainReservedReg < OrderedDrainPrefetchDepth.U
  val prefetchDrainRead =
    enableOrderedDrainPrefetch.B && drainingReg &&
      !drainAllIssuedReg && prefetchCanIssue
  val issueDrainRead =
    if (enableOrderedDrainPrefetch) prefetchDrainRead
    else legacyFirstDrainRead || legacyChainedDrainRead
  val drainReadAddress =
    if (enableOrderedDrainPrefetch)
      drainIssueIndexReg(addressBits - 1, 0)
    else Mux(
      legacyChainedDrainRead,
      nextDrainIndex(addressBits - 1, 0),
      drainIndexReg(addressBits - 1, 0)
    )
  val issueRead = feedbackIssueRead || issueDrainRead
  val readAddress = Mux(
    issueDrainRead,
    drainReadAddress,
    feedbackReadAddress
  )
  when(issueRead) {
    assert(!(feedbackIssueRead && issueDrainRead),
      "feedback and ordered-drain reads must be phase-disjoint")
  }
  val readData =
    if (enableDualPortFeedbackReads) {
      val memory = dualPortValues.get
      memory.io.readEnable0 := issueRead
      memory.io.readAddress0 := readAddress
      memory.io.readData0
    } else if (useExplicitBlockRamValues) {
      val memory = explicitValues.get
      memory.io.readEnable := issueRead
      memory.io.readAddress := readAddress
      memory.io.readData
    } else {
      inferredValues.get.read(readAddress, issueRead)
    }
  val readTagMatches =
    if (useEpochValidity) {
      val readTag =
        if (enableDualPortFeedbackReads) {
          val tags = dualPortValidityTags.get
          tags.io.readEnable0 := feedbackIssueRead
          tags.io.readAddress0 := feedbackReadAddress
          tags.io.readData0
        } else {
          validityTags.get.read(feedbackReadAddress, feedbackIssueRead)
        }
      if (enableDualPortFeedbackReads) {
        val tags = dualPortValidityTags.get
        tags.io.readEnable1 := startRead
        tags.io.readAddress1 := firstAddress
        val responseNeedsFirst =
          visitReg.kind =/= Sz3InterpolationKind.Zero
        readTag === activeEpochReg &&
          (readRoleReg =/= CurrentRole || !responseNeedsFirst ||
            tags.io.readData1 === activeEpochReg)
      } else if (enableParallelFeedbackReads) {
        val firstTag = parallelFirstValidityTags.get.read(
          firstAddress, startRead)
        val secondTag = parallelSecondValidityTags.get.read(
          secondAddress, startRead)
        val responseNeedsFirst =
          visitReg.kind =/= Sz3InterpolationKind.Zero
        val responseNeedsSecond =
          visitReg.kind === Sz3InterpolationKind.Linear ||
            visitReg.kind === Sz3InterpolationKind.LinearExtrapolate
        readTag === activeEpochReg &&
          (!responseNeedsFirst || firstTag === activeEpochReg) &&
          (!responseNeedsSecond || secondTag === activeEpochReg)
      } else {
        readTag === activeEpochReg
      }
    } else {
      true.B
    }

  when(io.visit.fire) {
    when(!visitValid) {
      activeReg := false.B
      responseValidReg := false.B
      writePendingReg := false.B
      readPendingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      pendingIndexReg := io.visit.bits.currentIndex
      pendingStartReg := io.visit.bits.frameStart
      pendingEndReg := io.visit.bits.frameEnd

      when(visitReadCount === 0.U) {
        responseReg.visit := io.visit.bits
        responseReg.originalValue := 0.U
        responseReg.firstValue := 0.U
        responseReg.secondValue := 0.U
        responseValidReg := true.B
        writePendingReg := true.B
      }.otherwise {
        visitReg := io.visit.bits
        totalReadsReg := visitReadCount
        issuedReadsReg := 1.U
        readRoleReg := startReadRole
        readPendingReg := true.B
      }
    }
  }

  when(readPendingReg) {
    when(useEpochValidity.B && !readTagMatches) {
      activeReg := false.B
      loadingReg := false.B
      responseValidReg := false.B
      writePendingReg := false.B
      readPendingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      if (enableParallelFeedbackReads) {
        responseReg.visit := visitReg
        responseReg.originalValue := readData
        responseReg.firstValue := Mux(
          visitReg.kind === Sz3InterpolationKind.Zero,
          0.U,
          parallelFirstReadData
        )
        responseReg.secondValue := Mux(
          visitReg.kind === Sz3InterpolationKind.Linear ||
            visitReg.kind === Sz3InterpolationKind.LinearExtrapolate,
          parallelSecondReadData,
          0.U
        )
        readPendingReg := false.B
        responseValidReg := true.B
        writePendingReg := true.B
      } else if (enableDualPortFeedbackReads) {
        val completedOriginal = Mux(
          readRoleReg === CurrentRole, readData, originalValueReg)
        val completedFirst = Mux(
          readRoleReg === CurrentRole,
          parallelFirstReadData,
          firstValueReg)
        val completedSecond = Mux(
          readRoleReg === SecondRole, readData, secondValueReg)

        when(readRoleReg === CurrentRole) {
          originalValueReg := readData
          firstValueReg := parallelFirstReadData
        }.otherwise {
          secondValueReg := readData
        }

        when(issuedReadsReg < totalReadsReg) {
          issuedReadsReg := issuedReadsReg + 1.U
          readRoleReg := SecondRole
        }.otherwise {
          responseReg.visit := visitReg
          responseReg.originalValue := completedOriginal
          responseReg.firstValue := Mux(
            visitReg.kind === Sz3InterpolationKind.Zero,
            0.U,
            completedFirst)
          responseReg.secondValue := Mux(
            visitReg.kind === Sz3InterpolationKind.Linear ||
              visitReg.kind === Sz3InterpolationKind.LinearExtrapolate,
            completedSecond,
            0.U)
          readPendingReg := false.B
          responseValidReg := true.B
          writePendingReg := true.B
        }
      } else {
        val completedOriginal = Mux(
          readRoleReg === CurrentRole,
          readData,
          originalValueReg
        )
        val completedFirst = Mux(
          readRoleReg === FirstRole,
          readData,
          firstValueReg
        )
        val completedSecond = Mux(
          readRoleReg === SecondRole,
          readData,
          secondValueReg
        )

        when(readRoleReg === CurrentRole) {
          originalValueReg := readData
        }.elsewhen(readRoleReg === FirstRole) {
          firstValueReg := readData
        }.otherwise {
          secondValueReg := readData
        }

        when(issuedReadsReg < totalReadsReg) {
          issuedReadsReg := issuedReadsReg + 1.U
          readRoleReg := continuedReadRole
        }.otherwise {
          responseReg.visit := visitReg
          responseReg.originalValue := Mux(
            preloadSourceReg,
            completedOriginal,
            0.U
          )
          responseReg.firstValue := Mux(
            visitReg.kind === Sz3InterpolationKind.Zero,
            0.U,
            completedFirst
          )
          responseReg.secondValue := Mux(
            visitReg.kind === Sz3InterpolationKind.Linear ||
              visitReg.kind === Sz3InterpolationKind.LinearExtrapolate,
            completedSecond,
            0.U
          )
          readPendingReg := false.B
          responseValidReg := true.B
          writePendingReg := true.B
        }
      }
    }
  }

  // Ordered draining starts only after the final reconstruction write, so it
  // reuses the feedback read port without a collision or a second value array.
  if (enableOrderedDrainPrefetch) {
    val queue = orderedDrainQueue.get
    queue.io.enq.valid := drainReadPendingReg
    queue.io.enq.bits.samples(0) := readData
    queue.io.enq.bits.nSamples := 1.U
    queue.io.enq.bits.frameStart := drainResponseIndexReg === 0.U
    queue.io.enq.bits.frameEnd :=
      drainResponseIndexReg === sampleCountReg - 1.U

    // A reservation covers every issued value until that value transfers from
    // the output. Three credits allow a new read every cycle without making
    // memory issue timing depend on downstream ready.
    when(drainReadPendingReg) {
      assert(queue.io.enq.ready,
        "ordered-drain response must have a reserved queue entry")
    }
    when(drainingReg) {
      drainReadPendingReg := issueDrainRead
    }

    when(issueDrainRead) {
      drainResponseIndexReg := drainIssueIndexReg
      when(drainIssueIndexReg === sampleCountReg - 1.U) {
        drainAllIssuedReg := true.B
      }.otherwise {
        drainIssueIndexReg := drainIssueIndexReg + 1.U
      }
    }

    when(issueDrainRead && !io.orderedOut.fire) {
      drainReservedReg := drainReservedReg + 1.U
    }.elsewhen(!issueDrainRead && io.orderedOut.fire) {
      drainReservedReg := drainReservedReg - 1.U
    }

    when(io.orderedOut.fire) {
      assert(drainReservedReg =/= 0.U,
        "ordered output requires a reserved prefetched value")
      when(io.orderedOut.bits.frameEnd) {
        assert(drainAllIssuedReg,
          "the final ordered value must be the final issued read")
        assert(!drainReadPendingReg,
          "the final ordered value cannot leave a read outstanding")
        assert(drainReservedReg === 1.U,
          "the final ordered value must consume the last reservation")
        activeReg := false.B
        drainingReg := false.B
        drainReadPendingReg := false.B
        frameIdReg := 0.U
        sampleCountReg := 1.U
        writeCountReg := 0.U
        drainIndexReg := 0.U
        drainIssueIndexReg := 0.U
        drainResponseIndexReg := 0.U
        drainAllIssuedReg := false.B
        drainReservedReg := 0.U
      }
    }
  } else {
    when(issueDrainRead) {
      drainReadPendingReg := true.B
    }

    when(drainReadPendingReg) {
      orderedOutDataReg := readData
      orderedOutValidReg := true.B
      drainReadPendingReg := false.B
    }

    when(io.orderedOut.fire) {
      orderedOutValidReg := false.B
      when(drainOutputIsLast) {
        activeReg := false.B
        drainingReg := false.B
        drainReadPendingReg := false.B
        frameIdReg := 0.U
        sampleCountReg := 1.U
        writeCountReg := 0.U
        drainIndexReg := 0.U
      }.otherwise {
        drainIndexReg := nextDrainIndex
      }
    }
  }

  when(io.operands.fire) {
    responseValidReg := false.B
  }

  val writeValid =
    io.write.bits.frameId === frameIdReg &&
      io.write.bits.sampleIndex === pendingIndexReg &&
      io.write.bits.frameStart === pendingStartReg &&
      io.write.bits.frameEnd === pendingEndReg &&
      io.write.bits.frameStart ===
        (writeCountReg === 0.U) &&
      io.write.bits.frameEnd ===
        (writeCountReg === sampleCountReg - 1.U)

  // Preload and feedback are mutually exclusive by protocol. Expressing them
  // through one physical write call is required for single-port RAM inference;
  // separate calls elaborate as unsupported multiple write ports.
  val loadExpectedLast =
    loadIndexReg === sampleCountReg - 1.U
  val validLoadFire =
    io.load.fire &&
      io.load.bits.nSamples === 1.U &&
      io.load.bits.frameStart === (loadIndexReg === 0.U) &&
      io.load.bits.frameEnd === loadExpectedLast
  val validFeedbackFire =
    io.write.fire && writeValid
  val memoryWriteEnable =
    validLoadFire || validFeedbackFire
  val memoryWriteAddress = Mux(
    validLoadFire,
    loadIndexReg(addressBits - 1, 0),
    pendingIndexReg
  )
  val memoryWriteData = Mux(
    validLoadFire,
    io.load.bits.samples(0),
    io.write.bits.value
  )
  if (enableDualPortFeedbackReads) {
    val memory = dualPortValues.get
    memory.io.writeEnable := memoryWriteEnable
    memory.io.writeAddress := memoryWriteAddress
    memory.io.writeData := memoryWriteData
    when(memoryWriteEnable || issueRead) {
      assert(!(memoryWriteEnable && issueRead),
        "dual-port value RAM phases reads and writes")
    }
  } else if (useExplicitBlockRamValues) {
    val memory = explicitValues.get
    memory.io.writeEnable := memoryWriteEnable
    memory.io.writeAddress := memoryWriteAddress
    memory.io.writeData := memoryWriteData
    when(memoryWriteEnable || issueRead) {
      assert(!(memoryWriteEnable && issueRead),
        "explicit value RAM protocol forbids simultaneous read and write")
    }
  } else {
    when(memoryWriteEnable) {
      inferredValues.get.write(
        memoryWriteAddress,
        memoryWriteData
      )
    }
  }
  if (enableParallelFeedbackReads) {
    if (useExplicitBlockRamValues) {
      Seq(
        parallelFirstExplicitValues.get,
        parallelSecondExplicitValues.get
      ).foreach { memory =>
        memory.io.writeEnable := memoryWriteEnable
        memory.io.writeAddress := memoryWriteAddress
        memory.io.writeData := memoryWriteData
        when(memoryWriteEnable || startRead) {
          assert(!(memoryWriteEnable && startRead),
            "replicated value RAM forbids simultaneous read and write")
        }
      }
    } else {
      when(memoryWriteEnable) {
        parallelFirstInferredValues.get.write(
          memoryWriteAddress, memoryWriteData)
        parallelSecondInferredValues.get.write(
          memoryWriteAddress, memoryWriteData)
      }
    }
  }

  if (useEpochValidity) {
    // Initialization, frame writes, and wrap clearing share one physical tag
    // write call so the validity store remains a single-write-port memory.
    val tagWriteEnable = clearingTagsReg || memoryWriteEnable
    val tagWriteAddress = Mux(
      clearingTagsReg,
      clearIndexReg,
      memoryWriteAddress
    )
    val tagWriteData = Mux(
      clearingTagsReg,
      0.U,
      activeEpochReg
    )
    if (enableDualPortFeedbackReads) {
      val tags = dualPortValidityTags.get
      tags.io.writeEnable := tagWriteEnable
      tags.io.writeAddress := tagWriteAddress
      tags.io.writeData := tagWriteData
      when(tagWriteEnable || feedbackIssueRead) {
        assert(!(tagWriteEnable && feedbackIssueRead),
          "dual-port validity RAM phases reads and writes")
      }
    } else {
      when(tagWriteEnable) {
        validityTags.get.write(tagWriteAddress, tagWriteData)
        if (enableParallelFeedbackReads) {
          parallelFirstValidityTags.get.write(tagWriteAddress, tagWriteData)
          parallelSecondValidityTags.get.write(tagWriteAddress, tagWriteData)
        }
      }
    }

    when(clearingTagsReg) {
      when(clearIndexReg === (maxSamples - 1).U) {
        clearingTagsReg := false.B
        clearIndexReg := 0.U
        currentEpochReg := 0.U
        activeEpochReg := 0.U
      }.otherwise {
        clearIndexReg := clearIndexReg + 1.U
      }
    }
  } else {
    when(validLoadFire) {
      registerValid.get(memoryWriteAddress) := true.B
    }
    when(validFeedbackFire) {
      registerValid.get(memoryWriteAddress) := true.B
    }
  }

  when(io.write.fire) {
    when(!writeValid) {
      activeReg := false.B
      writePendingReg := false.B
      drainingReg := false.B
      drainReadPendingReg := false.B
      orderedOutValidReg := false.B
      drainIssueIndexReg := 0.U
      drainResponseIndexReg := 0.U
      drainAllIssuedReg := false.B
      drainReservedReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      writePendingReg := false.B
      writeCountReg := writeCountReg + 1.U

      when(pendingEndReg) {
        loadingReg := false.B
        preloadSourceReg := false.B
        when(enableOrderedDrain.B) {
          drainingReg := true.B
          drainIndexReg := 0.U
          drainIssueIndexReg := 0.U
          drainResponseIndexReg := 0.U
          drainAllIssuedReg := false.B
          drainReservedReg := 0.U
        }.otherwise {
          activeReg := false.B
        }
      }
    }
  }
}

/**
  * Compile-time architecture selector used by complete traversal recipes.
  *
  * Both branches expose the same typed contract, so compressor families may
  * compare storage architectures without duplicating graph wiring.
  */
class Sz3ReconstructedValueBufferSelectable(
    val maxSamples: Int = 64,
    val useSynchronousMemory: Boolean = false,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRamValues: Boolean = false,
    val enableOrderedDrain: Boolean = false,
    val enableOrderedDrainPrefetch: Boolean = false,
    val enableDualBankOrderedDrain: Boolean = false,
    val enableParallelFeedbackReads: Boolean = false,
    val enableDualPortFeedbackReads: Boolean = false
) extends Module {
  val io = IO(new Sz3ReconstructedValueBufferIO(maxSamples))
  val abortCurrent = IO(Input(Bool()))
  require(!useBlockRamHint || useSynchronousMemory,
    "block-RAM hint requires the synchronous-memory implementation")
  require(!useBlockRamHint || maxSamples > 64,
    "block-RAM hint is reserved for epoch-validity capacities above 64")
  require(!useExplicitBlockRamValues || useSynchronousMemory,
    "explicit block RAM requires the synchronous-memory implementation")
  require(!(useBlockRamHint && useExplicitBlockRamValues),
    "block-RAM hint and explicit value memory are separate candidates")
  require(!enableOrderedDrain || useSynchronousMemory,
    "ordered drain requires the synchronous-memory implementation")
  require(!enableOrderedDrainPrefetch || enableOrderedDrain,
    "ordered-drain prefetch requires ordered draining")
  require(!enableDualBankOrderedDrain || enableOrderedDrainPrefetch,
    "dual-bank ordered drain requires ordered prefetch")
  require(!enableParallelFeedbackReads || useSynchronousMemory,
    "parallel feedback reads require synchronous memory")
  require(!enableDualPortFeedbackReads || useSynchronousMemory,
    "dual-port feedback reads require synchronous memory")
  require(!(enableParallelFeedbackReads && enableDualPortFeedbackReads),
    "replicated and dual-port feedback reads are separate candidates")
  require(!enableParallelFeedbackReads || !enableOrderedDrain,
    "replicated feedback reads are forward-only")
  require(!enableDualPortFeedbackReads || !enableOrderedDrain,
    "dual-port feedback reads are forward-only")
  require(!enableDualPortFeedbackReads || useExplicitBlockRamValues,
    "dual-port feedback reads require explicit block RAM")

  if (useSynchronousMemory && enableDualBankOrderedDrain) {
    val implementation =
      Module(new Sz3DualBankReconstructedValueBuffer(
        maxSamples,
        useEpochValidity =
          maxSamples > 64 || useExplicitBlockRamValues || useBlockRamHint,
        useBlockRamHint = useBlockRamHint,
        useExplicitBlockRamValues = useExplicitBlockRamValues
      ))
    implementation.io.cfg <> io.cfg
    implementation.io.load <> io.load
    implementation.io.visit <> io.visit
    io.operands <> implementation.io.operands
    implementation.io.write <> io.write
    io.orderedOut <> implementation.io.orderedOut
    io.error := implementation.io.error
    implementation.abortCurrent := abortCurrent
  } else if (useSynchronousMemory) {
    val implementation =
      Module(new Sz3ReconstructedValueBufferSyncMem(
        maxSamples,
        useEpochValidity =
          maxSamples > 64 || useExplicitBlockRamValues || useBlockRamHint,
        useBlockRamHint = useBlockRamHint,
        useExplicitBlockRamValues = useExplicitBlockRamValues,
        enableOrderedDrain = enableOrderedDrain,
        enableOrderedDrainPrefetch = enableOrderedDrainPrefetch,
        enableParallelFeedbackReads = enableParallelFeedbackReads,
        enableDualPortFeedbackReads = enableDualPortFeedbackReads
      ))
    implementation.io.cfg <> io.cfg
    implementation.io.load <> io.load
    implementation.io.visit <> io.visit
    io.operands <> implementation.io.operands
    implementation.io.write <> io.write
    io.orderedOut <> implementation.io.orderedOut
    io.error := implementation.io.error
  } else {
    val implementation =
      Module(new Sz3ReconstructedValueBuffer(maxSamples))
    implementation.io.cfg <> io.cfg
    implementation.io.load <> io.load
    implementation.io.visit <> io.visit
    io.operands <> implementation.io.operands
    implementation.io.write <> io.write
    io.orderedOut <> implementation.io.orderedOut
    io.error := implementation.io.error
  }
}

/** Emits the 64-entry synchronous-memory feedback-store candidate. */
object EmitSz3ReconstructedValueBufferSyncMem extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ReconstructedValueBufferSyncMem(64),
    Array(
      "--target-dir",
      "build/sz3_reconstructed_value_buffer_sync_mem"
    )
  )
}

/** Emits a capacity stress point that should infer block memory. */
object EmitSz3ReconstructedValueBufferSyncMem4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ReconstructedValueBufferSyncMem(
      4096,
      useEpochValidity = true
    ),
    Array(
      "--target-dir",
      "build/sz3_reconstructed_value_buffer_sync_mem_4096"
    )
  )
}

/** Emits the 4096-entry epoch buffer with explicit block-RAM attributes. */
object EmitSz3ReconstructedValueBufferBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ReconstructedValueBufferSyncMem(
      4096,
      useEpochValidity = true,
      useBlockRamHint = true
    ),
    Array(
      "--target-dir",
      "build/sz3_reconstructed_value_buffer_block_ram_4096"
    )
  )
}

/** Emits the 4096-entry epoch buffer with an explicit block-RAM value store. */
object EmitSz3ReconstructedValueBufferExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ReconstructedValueBufferSyncMem(
      4096,
      useEpochValidity = true,
      useExplicitBlockRamValues = true
    ),
    Array(
      "--target-dir",
      "build/sz3_reconstructed_value_buffer_explicit_block_ram_4096"
    )
  )
}
