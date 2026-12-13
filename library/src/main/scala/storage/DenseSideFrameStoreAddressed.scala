/*
 * ReMoZ | storage | DenseSideFrameStoreAddressed
 *
 * - Inputs: cfg, denseIn, sideIn, denseRead, sideRead, release.
 * - Outputs: descriptor, denseOut, sideOut, error.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.experimental.{ChiselAnnotation, annotate}
import chisel3.util._
import firrtl.AttributeAnnotation
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Retains one dense/optional-side frame without materializing a frame-wide
  * `Vec` at any public boundary.
  *
  * Configuration, dense symbols, and ordered side values arrive as independent
  * Decoupled streams. Used entries are written directly into separate
  * synchronous memories; unused capacity is neither copied nor validated
  * because it is never addressable. Once the derived side cardinality matches,
  * a scalar descriptor is published and clients may issue one addressed dense
  * read and one addressed side read at a time. The stored frame remains live
  * across any number of reads until a matching frame-id release is accepted.
  *
  * This contract is intended for production-depth compositions that need to
  * share retained state among sequential analysis and serialization phases.
  * It preserves the semantic behavior of [[DenseSideFrameWriter]] plus
  * [[DenseSideFrameReaderAddressed]] while removing their canonical
  * `DenseSideStoredFrame` handoff. The register-backed writer/reader pair
  * remains the small-frame oracle.
  */
class DenseSideFrameStoreAddressed(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32,
    val sideSentinel: Option[BigInt] = None,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(denseBits >= 1 && denseBits <= Int.MaxValue - 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 2 && maxDenseItems <= Int.MaxValue - 1)
  require(maxSideItems >= 2 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1)
  require(frameIdBits >= 1)
  require(metadataBits >= 1)
  require(!(useBlockRamHint && useExplicitBlockRam),
    "inferred-memory hint and explicit block RAM are separate candidates")
  sideSentinel.foreach { sentinel =>
    require(sentinel >= 0 && sentinel < (BigInt(1) << denseBits))
  }

  private val denseCountBits = log2Ceil(maxDenseItems + 1)
  private val sideCountBits = log2Ceil(maxSideItems + 1)
  private val denseAddressBits = log2Ceil(maxDenseItems)
  private val sideAddressBits = log2Ceil(maxSideItems)
  private val denseWordBits = denseBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new DenseSideFrameConfig(maxDenseItems, frameIdBits, metadataBits)))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(denseBits)))
    val sideIn = Flipped(Decoupled(new DenseSideValue(sideBits)))

    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    ))

    // Read responses are in request order. At most one request per stream is
    // outstanding, making the interface latency-neutral across memory choices.
    val denseRead = Flipped(Decoupled(UInt(denseAddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(denseBits))
    val sideRead = Flipped(Decoupled(UInt(sideAddressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(sideBits))

    // A correct release invalidates the descriptor and permits the next frame.
    // A stale/wrong frame id is consumed with ProtocolViolation but does not
    // destroy the live frame.
    val release = Flipped(Decoupled(UInt(frameIdBits.W)))
    val error = Valid(StreamStatus())
  })

  private val inferredDenseMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(maxDenseItems, UInt(denseWordBits.W)))
  private val inferredSideMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(maxSideItems, UInt(sideBits.W)))
  private val explicitDenseMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(maxDenseItems, denseWordBits)))
    else None
  private val explicitSideMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(maxSideItems, sideBits)))
    else None

  explicitDenseMemory.foreach(_.io.clock := clock)
  explicitSideMemory.foreach(_.io.clock := clock)

  if (useBlockRamHint) {
    annotate(new ChiselAnnotation {
      override def toFirrtl = AttributeAnnotation(
        inferredDenseMemory.get.toTarget, "ram_style = \"block\"")
    })
    annotate(new ChiselAnnotation {
      override def toFirrtl = AttributeAnnotation(
        inferredSideMemory.get.toTarget, "ram_style = \"block\"")
    })
  }

  val activeReg = RegInit(false.B)
  val fullReg = RegInit(false.B)
  val descriptorPendingReg = RegInit(false.B)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val metadataReg = Reg(UInt(metadataBits.W))
  val expectedDenseCountReg = Reg(UInt(denseCountBits.W))
  val denseCountReg = RegInit(0.U(denseCountBits.W))
  val neededSideCountReg = RegInit(0.U(sideCountBits.W))
  val sideCountReg = RegInit(0.U(sideCountBits.W))
  val storedSideCountReg = Reg(UInt(sideCountBits.W))

  val densePendingReg = RegInit(false.B)
  val densePendingAddressReg = Reg(UInt(denseAddressBits.W))
  val denseOutputValidReg = RegInit(false.B)
  val denseOutputDataReg = Reg(UInt(denseBits.W))
  val denseOutputNeedsSideReg = Reg(Bool())
  val denseOutputAddressReg = Reg(UInt(denseAddressBits.W))

  val sidePendingReg = RegInit(false.B)
  val sideOutputValidReg = RegInit(false.B)
  val sideOutputDataReg = Reg(UInt(sideBits.W))

  io.cfg.ready := !activeReg && !fullReg
  io.denseIn.ready :=
    activeReg && denseCountReg < expectedDenseCountReg
  io.sideIn.ready := activeReg && sideCountReg < maxSideItems.U

  val cfgInvalid =
    io.cfg.bits.denseCount === 0.U ||
      io.cfg.bits.denseCount > maxDenseItems.U
  val cfgError = io.cfg.fire && cfgInvalid

  val denseFire = io.denseIn.fire
  val sideFire = io.sideIn.fire
  val denseCountNext = denseCountReg + denseFire.asUInt
  val sideCountNext = sideCountReg + sideFire.asUInt
  val neededSideCountNext =
    neededSideCountReg +
      (denseFire && io.denseIn.bits.needsSide).asUInt

  val expectedFrameStart = denseCountReg === 0.U
  val expectedFrameEnd = denseCountNext === expectedDenseCountReg
  val denseMarkerError = denseFire && (
    io.denseIn.bits.frameStart =/= expectedFrameStart ||
      io.denseIn.bits.frameEnd =/= expectedFrameEnd
  )
  val denseSentinelError = sideSentinel match {
    case Some(sentinel) =>
      denseFire &&
        (io.denseIn.bits.needsSide =/=
          (io.denseIn.bits.data === sentinel.U))
    case None => false.B
  }
  val neededSideCapacityError =
    denseFire && io.denseIn.bits.needsSide &&
      neededSideCountReg === maxSideItems.U

  val allDenseNext =
    denseCountReg === expectedDenseCountReg ||
      (denseFire && denseCountNext === expectedDenseCountReg)
  val tooManySidesNext =
    activeReg && allDenseNext && sideCountNext > neededSideCountNext
  val completeNext =
    activeReg && allDenseNext && sideCountNext === neededSideCountNext

  val denseWriteEnable = denseFire
  val denseWriteAddress =
    denseCountReg(denseAddressBits - 1, 0)
  val denseWriteData =
    Cat(io.denseIn.bits.needsSide, io.denseIn.bits.data)
  val sideWriteEnable = sideFire
  val sideWriteAddress =
    sideCountReg(sideAddressBits - 1, 0)
  val sideWriteData = io.sideIn.bits.data

  inferredDenseMemory.foreach { memory =>
    when(denseWriteEnable) {
      memory.write(denseWriteAddress, denseWriteData)
    }
  }
  inferredSideMemory.foreach { memory =>
    when(sideWriteEnable) {
      memory.write(sideWriteAddress, sideWriteData)
    }
  }
  explicitDenseMemory.foreach { memory =>
    memory.io.writeEnable := denseWriteEnable
    memory.io.writeAddress := denseWriteAddress
    memory.io.writeData := denseWriteData
  }
  explicitSideMemory.foreach { memory =>
    memory.io.writeEnable := sideWriteEnable
    memory.io.writeAddress := sideWriteAddress
    memory.io.writeData := sideWriteData
  }

  io.descriptor.valid := fullReg && descriptorPendingReg
  io.descriptor.bits.frameId := frameIdReg
  io.descriptor.bits.denseCount := expectedDenseCountReg
  io.descriptor.bits.sideCount := storedSideCountReg
  io.descriptor.bits.metadata := metadataReg

  val readable = fullReg && !descriptorPendingReg
  // An asserted current-frame read owns this arbitration edge. Release stays
  // blocked until every asserted request has been accepted and every resulting
  // response has drained; the producer may therefore hold either release id
  // without deadlocking the read channels.
  val readPriorityFence = io.denseRead.valid || io.sideRead.valid
  val releaseCanProceed =
    readable &&
      !densePendingReg && !denseOutputValidReg &&
      !sidePendingReg && !sideOutputValidReg &&
      !readPriorityFence
  io.release.ready := releaseCanProceed
  val releaseMismatch =
    io.release.fire && io.release.bits =/= frameIdReg

  val denseOutputSpace =
    !denseOutputValidReg || io.denseOut.ready
  io.denseRead.ready :=
    readable &&
      !densePendingReg && denseOutputSpace
  val denseAddressValid =
    io.denseRead.bits.pad(denseCountBits) < expectedDenseCountReg
  val invalidDenseRead = io.denseRead.fire && !denseAddressValid
  val denseReadEnable = io.denseRead.fire && denseAddressValid
  val denseReadData = Wire(UInt(denseWordBits.W))
  denseReadData := 0.U

  inferredDenseMemory.foreach { memory =>
    denseReadData := memory.read(io.denseRead.bits, denseReadEnable)
  }
  explicitDenseMemory.foreach { memory =>
    memory.io.readEnable := denseReadEnable
    memory.io.readAddress := io.denseRead.bits
    denseReadData := memory.io.readData
  }

  val sideOutputSpace =
    !sideOutputValidReg || io.sideOut.ready
  io.sideRead.ready :=
    readable &&
      !sidePendingReg && sideOutputSpace
  val sideAddressValid =
    io.sideRead.bits.pad(sideCountBits) < storedSideCountReg
  val invalidSideRead = io.sideRead.fire && !sideAddressValid
  val sideReadEnable = io.sideRead.fire && sideAddressValid
  val sideReadData = Wire(UInt(sideBits.W))
  sideReadData := 0.U

  inferredSideMemory.foreach { memory =>
    sideReadData := memory.read(io.sideRead.bits, sideReadEnable)
  }
  explicitSideMemory.foreach { memory =>
    memory.io.readEnable := sideReadEnable
    memory.io.readAddress := io.sideRead.bits
    sideReadData := memory.io.readData
  }

  io.denseOut.valid := denseOutputValidReg
  io.denseOut.bits.data := denseOutputDataReg
  io.denseOut.bits.needsSide := denseOutputNeedsSideReg
  io.denseOut.bits.frameStart := denseOutputAddressReg === 0.U
  io.denseOut.bits.frameEnd :=
    denseOutputAddressReg.pad(denseCountBits) + 1.U ===
      expectedDenseCountReg
  io.sideOut.valid := sideOutputValidReg
  io.sideOut.bits.data := sideOutputDataReg

  when(io.descriptor.fire) {
    descriptorPendingReg := false.B
  }
  when(io.denseOut.fire) {
    denseOutputValidReg := false.B
  }
  when(io.sideOut.fire) {
    sideOutputValidReg := false.B
  }

  when(denseReadEnable) {
    densePendingReg := true.B
    densePendingAddressReg := io.denseRead.bits
  }
  when(densePendingReg) {
    densePendingReg := false.B
    denseOutputValidReg := true.B
    denseOutputDataReg := denseReadData(denseBits - 1, 0)
    denseOutputNeedsSideReg := denseReadData(denseBits)
    denseOutputAddressReg := densePendingAddressReg
  }

  when(sideReadEnable) {
    sidePendingReg := true.B
  }
  when(sidePendingReg) {
    sidePendingReg := false.B
    sideOutputValidReg := true.B
    sideOutputDataReg := sideReadData
  }

  when(io.cfg.fire) {
    denseCountReg := 0.U
    neededSideCountReg := 0.U
    sideCountReg := 0.U
    densePendingReg := false.B
    denseOutputValidReg := false.B
    sidePendingReg := false.B
    sideOutputValidReg := false.B
    when(cfgInvalid) {
      activeReg := false.B
    }.otherwise {
      activeReg := true.B
      frameIdReg := io.cfg.bits.frameId
      metadataReg := io.cfg.bits.metadata
      expectedDenseCountReg := io.cfg.bits.denseCount
    }
  }

  when(activeReg) {
    when(denseFire) {
      denseCountReg := denseCountNext
      neededSideCountReg := neededSideCountNext
    }
    when(sideFire) {
      sideCountReg := sideCountNext
    }

    when(denseMarkerError || denseSentinelError ||
        neededSideCapacityError || tooManySidesNext) {
      activeReg := false.B
    }.elsewhen(completeNext) {
      activeReg := false.B
      fullReg := true.B
      descriptorPendingReg := true.B
      storedSideCountReg := sideCountNext
    }
  }

  when(io.release.fire && !releaseMismatch) {
    fullReg := false.B
    descriptorPendingReg := false.B
  }

  io.error.valid :=
    cfgError || denseMarkerError || denseSentinelError ||
      neededSideCapacityError || tooManySidesNext ||
      invalidDenseRead || invalidSideRead || releaseMismatch
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    Mux(
      neededSideCapacityError,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation
    )
  )
}

/** Emits the production-depth PEH-style storage configuration for inspection. */
object EmitDenseSideFrameStoreAddressed7x16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideFrameStoreAddressed(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 4096,
      maxSideItems = 4096,
      metadataBits = 39,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/dense_side_frame_store_addressed_7x16_4096"
    )
  )
}
