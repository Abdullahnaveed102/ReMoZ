/*
 * ReMoZ | storage | FloatingDomainBlockArtifactStoreAddressed
 *
 * - RTL emitter: EmitFloatingDomainBlockArtifactStoreBinary32Block64Side16.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.FramedFloatingDomainSplitter
import modularhwcomp.api.ScalarFormat
import modularhwcomp.coding.DenseSideSplitter
import modularhwcomp.protocol._

/**
  * Retains one bounded stored-pattern block and conditionally builds a compact
  * finite-normal/exact-side artifact.
  *
  * One retained sample is classified per cycle before any compact child is
  * configured. If the exact side cardinality exceeds `maxSideItems`, the module
  * publishes a truthful raw-only descriptor and emits no partial compact state.
  * Otherwise, a second sequential pass feeds the existing atomic dense/side
  * splitter and addressed store. The original bits remain independently
  * addressable in both cases until a matching frame-and-block release.
  *
  * Dense address is the explicit position map: `needsSide` at address i means
  * that the next ordered side item belongs to source position i. This module
  * performs no numeric arithmetic, rounding, canonicalization, or loss.
  */
class FloatingDomainBlockArtifactStoreAddressed(
    val scalarFormat: ScalarFormat,
    val maxBlockSize: Int = 64,
    val maxSideItems: Int = 16,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(scalarFormat != null, "floating-domain block format cannot be null")
  require(
    scalarFormat == ScalarFormat.binary16 ||
      scalarFormat == ScalarFormat.BFloat16 ||
      scalarFormat == ScalarFormat.binary32,
    "floating-domain block store supports binary16, bfloat16, or binary32"
  )
  require(maxBlockSize >= 2 && maxBlockSize <= 64,
    "floating-domain block capacity must be in [2, 64]")
  require(maxSideItems >= 2 && maxSideItems <= maxBlockSize,
    "floating-domain side capacity must be in [2, maxBlockSize]")

  private val SampleBits = scalarFormat.storageBits
  private val AddressBits = log2Ceil(maxBlockSize)
  private val CountBits = log2Ceil(maxBlockSize + 1)
  private val SideAddressBits = log2Ceil(maxSideItems)
  private val MetadataBits = 33

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, SampleBits)))
    val descriptor = Decoupled(
      new FloatingDomainBlockArtifactDescriptor(maxBlockSize))

    val denseRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(SampleBits))
    val sideRead = Flipped(Decoupled(UInt(SideAddressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(SampleBits))

    val rawRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val rawOut = Decoupled(
      new FloatingDomainRawReadResponse(SampleBits, maxBlockSize))

    val release = Flipped(Decoupled(new FloatingDomainBlockRelease))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, scan, configureCompact, replayAtoms, waitAtomDrain,
      waitCompactStore,
      publishDescriptor, live = Value
  }

  private val stateReg = RegInit(State.idle)
  private val originalReg = Reg(new SampleBlock(maxBlockSize, SampleBits))
  private val bypassMapReg = RegInit(0.U(maxBlockSize.W))
  private val bypassCountReg = RegInit(0.U(CountBits.W))
  private val scanIndexReg = RegInit(0.U(AddressBits.W))
  private val replayIndexReg = RegInit(0.U(AddressBits.W))

  private val descriptorReg = Reg(
    new FloatingDomainBlockArtifactDescriptor(maxBlockSize))
  private val descriptorValidReg = RegInit(false.B)
  private val descriptorConsumedReg = RegInit(false.B)

  private val rawResponseReg = Reg(
    new FloatingDomainRawReadResponse(SampleBits, maxBlockSize))
  private val rawResponseValidReg = RegInit(false.B)

  // Resetting unpublished child state is an error-recovery mechanism. Normal
  // side-capacity selection is decided before either child receives an atom.
  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val laneSplitter = withReset(childReset) {
    Module(new FramedFloatingDomainSplitter(scalarFormat, lanes = 1))
  }
  private val denseSideSplitter = withReset(childReset) {
    Module(new DenseSideSplitter(SampleBits, SampleBits))
  }
  private val compactStore = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = SampleBits,
      sideBits = SampleBits,
      maxDenseItems = maxBlockSize,
      maxSideItems = maxSideItems,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }

  private val expectedMetadata = Cat(
    originalReg.tag.lastBlock,
    originalReg.tag.blockIndex
  )

  // Input-block validation. Block ordering across successive records remains the
  // responsibility of the enclosing frame controller.
  private val inputCountValid =
    io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U
  private val dirtyInactive = (0 until maxBlockSize).map { index =>
    index.U >= io.in.bits.tag.itemCount && io.in.bits.samples(index) =/= 0.U
  }.reduce(_ || _)
  private val inputMalformed = !inputCountValid || dirtyInactive

  io.in.ready := stateReg === State.idle &&
    !descriptorValidReg && !descriptorConsumedReg && !abortChildrenReg

  // The exact lane splitter is reused as the single classification authority.
  private val scanLast =
    scanIndexReg.pad(32) + 1.U >= originalReg.tag.itemCount
  laneSplitter.io.in.valid := stateReg === State.scan
  laneSplitter.io.in.bits.samples(0) := originalReg.samples(scanIndexReg)
  laneSplitter.io.in.bits.nSamples := 1.U
  laneSplitter.io.in.bits.frameStart := scanIndexReg === 0.U
  laneSplitter.io.in.bits.frameEnd := scanLast
  laneSplitter.io.out.ready := stateReg === State.scan

  private val currentBypass = laneSplitter.io.out.bits.bypassMask(0)
  private val bypassMapWithCurrent = bypassMapReg |
    (currentBypass.asUInt << scanIndexReg)(maxBlockSize - 1, 0)
  private val bypassCountWithCurrent =
    bypassCountReg + currentBypass.asUInt

  compactStore.io.cfg.valid := stateReg === State.configureCompact
  compactStore.io.cfg.bits.frameId := originalReg.tag.frameId
  compactStore.io.cfg.bits.denseCount := originalReg.tag.itemCount(CountBits - 1, 0)
  compactStore.io.cfg.bits.metadata := expectedMetadata

  // Replay only after the complete side cardinality is known to fit.
  private val replayNeedsSide = bypassMapReg(replayIndexReg)
  private val replayLast =
    replayIndexReg.pad(32) + 1.U >= originalReg.tag.itemCount
  denseSideSplitter.io.in.valid := stateReg === State.replayAtoms
  denseSideSplitter.io.in.bits.denseData := Mux(
    replayNeedsSide, 0.U, originalReg.samples(replayIndexReg))
  denseSideSplitter.io.in.bits.needsSide := replayNeedsSide
  denseSideSplitter.io.in.bits.sideData := Mux(
    replayNeedsSide, originalReg.samples(replayIndexReg), 0.U)
  denseSideSplitter.io.in.bits.frameStart := replayIndexReg === 0.U
  denseSideSplitter.io.in.bits.frameEnd := replayLast
  compactStore.io.denseIn <> denseSideSplitter.io.dense
  compactStore.io.sideIn <> denseSideSplitter.io.side

  // The wrapper consumes and validates the child descriptor before publishing
  // its own stable owner record. Child reads become live only after this transfer.
  compactStore.io.descriptor.ready :=
    stateReg === State.waitCompactStore && !descriptorValidReg
  private val compactDescriptorMismatch = compactStore.io.descriptor.fire && (
    compactStore.io.descriptor.bits.frameId =/= originalReg.tag.frameId ||
      compactStore.io.descriptor.bits.denseCount =/=
        originalReg.tag.itemCount(CountBits - 1, 0) ||
      compactStore.io.descriptor.bits.sideCount.pad(CountBits) =/=
        bypassCountReg ||
      compactStore.io.descriptor.bits.metadata =/= expectedMetadata
  )

  io.descriptor.valid := descriptorValidReg
  io.descriptor.bits := descriptorReg

  // Compact addressed ports are exposed only after the wrapper descriptor has
  // transferred. Raw-only compact requests are consumed as protocol faults so a
  // mistaken client cannot deadlock while holding valid high.
  private val liveCompact = stateReg === State.live &&
    descriptorConsumedReg && descriptorReg.compactAvailable
  private val liveRawOnly = stateReg === State.live &&
    descriptorConsumedReg && !descriptorReg.compactAvailable

  compactStore.io.denseRead.valid := liveCompact && io.denseRead.valid
  compactStore.io.denseRead.bits := io.denseRead.bits
  io.denseRead.ready := Mux(
    liveCompact,
    compactStore.io.denseRead.ready,
    liveRawOnly
  )
  io.denseOut.valid := liveCompact && compactStore.io.denseOut.valid
  io.denseOut.bits := compactStore.io.denseOut.bits
  compactStore.io.denseOut.ready := liveCompact && io.denseOut.ready

  compactStore.io.sideRead.valid := liveCompact && io.sideRead.valid
  compactStore.io.sideRead.bits := io.sideRead.bits
  io.sideRead.ready := Mux(
    liveCompact,
    compactStore.io.sideRead.ready,
    liveRawOnly
  )
  io.sideOut.valid := liveCompact && compactStore.io.sideOut.valid
  io.sideOut.bits := compactStore.io.sideOut.bits
  compactStore.io.sideOut.ready := liveCompact && io.sideOut.ready

  private val rawOutputSpace = !rawResponseValidReg
  io.rawRead.ready := stateReg === State.live && descriptorConsumedReg &&
    rawOutputSpace
  private val rawAddressValid =
    io.rawRead.bits.pad(32) < originalReg.tag.itemCount
  private val invalidRawRead = io.rawRead.fire && !rawAddressValid

  io.rawOut.valid := rawResponseValidReg
  io.rawOut.bits := rawResponseReg

  // Release observes all three request ports as priority fences. The child store
  // additionally fences its pending memory requests and held responses.
  private val releaseIdentityMatches =
    io.release.bits.frameId === originalReg.tag.frameId &&
      io.release.bits.blockIndex === originalReg.tag.blockIndex
  private val wrapperReadFence =
    io.rawRead.valid || io.denseRead.valid || io.sideRead.valid
  private val wrapperResponsesDrained =
    !rawResponseValidReg && !io.denseOut.valid && !io.sideOut.valid
  private val compactReleaseSafe =
    !descriptorReg.compactAvailable || compactStore.io.release.ready
  private val releaseSafe = stateReg === State.live &&
    descriptorConsumedReg && !wrapperReadFence && wrapperResponsesDrained &&
    compactReleaseSafe

  io.release.ready := releaseSafe
  compactStore.io.release.valid := releaseSafe && io.release.valid &&
    releaseIdentityMatches && descriptorReg.compactAvailable
  compactStore.io.release.bits := originalReg.tag.frameId
  private val releaseMismatch = io.release.fire && !releaseIdentityMatches

  private val invalidRawOnlyCompactRead = liveRawOnly && (
    io.denseRead.fire || io.sideRead.fire)
  private val inputError = io.in.fire && inputMalformed
  private val splitterBuildError = denseSideSplitter.io.error.valid
  private val compactBuildError =
    stateReg =/= State.live && compactStore.io.error.valid
  private val childBuildError = splitterBuildError || compactBuildError ||
    compactDescriptorMismatch

  io.error.valid := inputError || invalidRawRead ||
    invalidRawOnlyCompactRead || releaseMismatch ||
    denseSideSplitter.io.error.valid || compactStore.io.error.valid ||
    compactDescriptorMismatch
  io.error.bits := MuxCase(
    StreamStatus.ProtocolViolation,
    Seq(
      compactDescriptorMismatch -> StreamStatus.InternalError,
      denseSideSplitter.io.error.valid -> denseSideSplitter.io.error.bits,
      compactStore.io.error.valid -> compactStore.io.error.bits
    )
  )
  io.busy := stateReg =/= State.idle || descriptorValidReg ||
    descriptorConsumedReg || rawResponseValidReg

  abortChildrenReg := false.B

  when(io.in.fire) {
    when(inputMalformed) {
      stateReg := State.idle
    }.otherwise {
      originalReg := io.in.bits
      bypassMapReg := 0.U
      bypassCountReg := 0.U
      scanIndexReg := 0.U
      replayIndexReg := 0.U
      descriptorValidReg := false.B
      descriptorConsumedReg := false.B
      rawResponseValidReg := false.B
      stateReg := State.scan
    }
  }

  when(laneSplitter.io.out.fire) {
    bypassMapReg := bypassMapWithCurrent
    bypassCountReg := bypassCountWithCurrent
    when(scanLast) {
      scanIndexReg := 0.U
      when(bypassCountWithCurrent > maxSideItems.U) {
        descriptorReg.tag := originalReg.tag
        descriptorReg.compactAvailable := false.B
        descriptorReg.bypassCount := bypassCountWithCurrent
        descriptorReg.selectionStatus := StreamStatus.CapacityExceeded
        descriptorValidReg := true.B
        stateReg := State.publishDescriptor
      }.otherwise {
        stateReg := State.configureCompact
      }
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(compactStore.io.cfg.fire) {
    replayIndexReg := 0.U
    stateReg := State.replayAtoms
  }

  when(denseSideSplitter.io.in.fire) {
    when(replayLast) {
      replayIndexReg := 0.U
      stateReg := State.waitCompactStore
    }.otherwise {
      // DenseSideSplitter may need one or two downstream transfers before it
      // can accept the next atomic record. Keep the accepted source position
      // stable and deassert valid while that record drains; only then advance.
      // This makes the wrapper a strict Decoupled producer instead of changing
      // bits beneath a stalled ready/valid boundary.
      stateReg := State.waitAtomDrain
    }
  }

  when(stateReg === State.waitAtomDrain && denseSideSplitter.io.in.ready) {
    replayIndexReg := replayIndexReg + 1.U
    stateReg := State.replayAtoms
  }

  when(compactStore.io.descriptor.fire && !compactDescriptorMismatch) {
    descriptorReg.tag := originalReg.tag
    descriptorReg.compactAvailable := true.B
    descriptorReg.bypassCount := bypassCountReg
    descriptorReg.selectionStatus := StreamStatus.Success
    descriptorValidReg := true.B
    stateReg := State.publishDescriptor
  }

  when(io.descriptor.fire) {
    descriptorValidReg := false.B
    descriptorConsumedReg := true.B
    stateReg := State.live
  }

  when(io.rawRead.fire && rawAddressValid) {
    rawResponseReg.position := io.rawRead.bits
    rawResponseReg.storedBits := originalReg.samples(io.rawRead.bits)
    rawResponseValidReg := true.B
  }
  when(io.rawOut.fire) {
    rawResponseValidReg := false.B
  }

  when(io.release.fire && releaseIdentityMatches) {
    stateReg := State.idle
    descriptorConsumedReg := false.B
    bypassMapReg := 0.U
    bypassCountReg := 0.U
    rawResponseValidReg := false.B
  }

  when(childBuildError) {
    abortChildrenReg := true.B
    stateReg := State.idle
    descriptorValidReg := false.B
    descriptorConsumedReg := false.B
    rawResponseValidReg := false.B
    bypassMapReg := 0.U
    bypassCountReg := 0.U
  }
}

object EmitFloatingDomainBlockArtifactStoreBinary32Block64Side16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingDomainBlockArtifactStoreAddressed(
      ScalarFormat.binary32,
      maxBlockSize = 64,
      maxSideItems = 16
    ),
    Array(
      "--target-dir",
      "build/floating_domain_block_artifact_store_binary32_block64_side16"
    )
  )
}
