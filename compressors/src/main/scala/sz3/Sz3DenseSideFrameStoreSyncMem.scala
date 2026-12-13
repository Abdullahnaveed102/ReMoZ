/*
 * ReMoZ | sz3 | Sz3DenseSideFrameStoreSyncMem
 *
 * - Inputs: cfg, index, unpredictable.
 * - Outputs: metadata, indexOut, unpredictableOut, error.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chisel3.experimental.{ChiselAnnotation, annotate}
import firrtl.AttributeAnnotation
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Addressed-memory implementation of the complete SZ3 dense/side frame store.
  *
  * The original correctness path hands one materialized `DenseSideStoredFrame`
  * from a writer to a reader. That is a useful protocol reference, but it makes
  * every quantization index and unpredictable value part of one wide register
  * record. This implementation preserves the family-facing streams while
  * storing both ordered arrays in independent synchronous memories. Index zero
  * implicitly records `needsSide`, so no duplicate marker array is required.
  *
  * A frame is collected completely before metadata is published. After the
  * metadata handshake, the index and unpredictable streams replay independently
  * and tolerate arbitrary downstream stalls. One outstanding read per stream
  * keeps synchronous responses stable without assuming anything about `ready`.
  * This conservative first production-storage path trades replay throughput for
  * a small control surface; deeper read prefetch remains a later optimization.
  */
class Sz3DenseSideFrameStoreSyncMem(
    val maxSamples: Int = 64,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096)
  require(!(useBlockRamHint && useExplicitBlockRam),
    "inferred-memory hint and explicit block RAM are separate candidates")

  private val countBits = log2Ceil(maxSamples + 1)
  private val addressBits = log2Ceil(maxSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val index = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
    val metadata = Decoupled(new Sz3DenseSideFrameMetadata(maxSamples))
    val indexOut = Decoupled(new Sz3QuantizationIndex)
    val unpredictableOut = Decoupled(new Sz3UnpredictableValue)
    val error = Valid(StreamStatus())
  })

  private val inferredIndexMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(
      maxSamples, UInt(Sz3IntConstants.QuantIndexBits.W)))
  private val inferredSideMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
  private val explicitIndexMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(
        maxSamples, Sz3IntConstants.QuantIndexBits)))
    else None
  private val explicitSideMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(
        maxSamples, Sz3IntConstants.SampleBits)))
    else None

  explicitIndexMemory.foreach(_.io.clock := clock)
  explicitSideMemory.foreach(_.io.clock := clock)

  if (useBlockRamHint) {
    annotate(new ChiselAnnotation {
      override def toFirrtl = AttributeAnnotation(
        inferredIndexMemory.get.toTarget, "ram_style = \"block\"")
    })
    annotate(new ChiselAnnotation {
      override def toFirrtl = AttributeAnnotation(
        inferredSideMemory.get.toTarget, "ram_style = \"block\"")
    })
  }

  val collectingReg = RegInit(false.B)
  val metadataPendingReg = RegInit(false.B)
  val replayActiveReg = RegInit(false.B)
  val frameIdReg = Reg(UInt(16.W))
  val sampleCountReg = Reg(UInt(countBits.W))
  val absErrorBoundReg = Reg(UInt(32.W))
  val indexCountReg = RegInit(0.U(countBits.W))
  val neededSideCountReg = RegInit(0.U(countBits.W))
  val sideCountReg = RegInit(0.U(countBits.W))
  val completedSideCountReg = RegInit(0.U(countBits.W))

  val indexIssuePositionReg = RegInit(0.U(countBits.W))
  val indexPendingReg = RegInit(false.B)
  val indexPendingPositionReg = Reg(UInt(addressBits.W))
  val indexOutputValidReg = RegInit(false.B)
  val indexOutputDataReg =
    Reg(UInt(Sz3IntConstants.QuantIndexBits.W))
  val indexOutputPositionReg = Reg(UInt(addressBits.W))
  val indexDoneReg = RegInit(false.B)

  val sideIssuePositionReg = RegInit(0.U(countBits.W))
  val sidePendingReg = RegInit(false.B)
  val sideOutputValidReg = RegInit(false.B)
  val sideOutputDataReg = Reg(UInt(Sz3IntConstants.SampleBits.W))
  val sideDoneReg = RegInit(false.B)

  val idle = !collectingReg && !metadataPendingReg && !replayActiveReg &&
    !indexPendingReg && !indexOutputValidReg &&
    !sidePendingReg && !sideOutputValidReg
  io.cfg.ready := idle

  val cfgInvalid =
    io.cfg.bits.sampleCount === 0.U ||
      io.cfg.bits.sampleCount > maxSamples.U ||
      io.cfg.bits.absErrorBound === 0.U
  val cfgError = io.cfg.fire && cfgInvalid

  io.index.ready :=
    collectingReg && indexCountReg < sampleCountReg
  io.unpredictable.ready :=
    collectingReg && sideCountReg < maxSamples.U

  val indexFire = io.index.fire
  val sideFire = io.unpredictable.fire
  val nextIndexCount = indexCountReg + indexFire.asUInt
  val nextSideCount = sideCountReg + sideFire.asUInt
  val nextNeededSideCount = neededSideCountReg +
    (indexFire && io.index.bits.quantIndex === 0.U).asUInt
  val expectedFrameStart = indexCountReg === 0.U
  val expectedFrameEnd = nextIndexCount === sampleCountReg
  val markerError = indexFire &&
    (io.index.bits.frameStart =/= expectedFrameStart ||
      io.index.bits.frameEnd =/= expectedFrameEnd)
  val allIndicesNext =
    indexCountReg === sampleCountReg ||
      (indexFire && nextIndexCount === sampleCountReg)
  val tooManySides =
    collectingReg && allIndicesNext &&
      nextSideCount > nextNeededSideCount
  val frameComplete =
    collectingReg && allIndicesNext &&
      nextSideCount === nextNeededSideCount

  io.error.valid := cfgError || markerError || tooManySides
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )

  val indexWriteEnable = indexFire && !markerError
  val sideWriteEnable = sideFire
  inferredIndexMemory.foreach { memory =>
    when(indexWriteEnable) {
      memory.write(
        indexCountReg(addressBits - 1, 0), io.index.bits.quantIndex)
    }
  }
  inferredSideMemory.foreach { memory =>
    when(sideWriteEnable) {
      memory.write(
        sideCountReg(addressBits - 1, 0), io.unpredictable.bits.value)
    }
  }
  explicitIndexMemory.foreach { memory =>
    memory.io.writeEnable := indexWriteEnable
    memory.io.writeAddress := indexCountReg(addressBits - 1, 0)
    memory.io.writeData := io.index.bits.quantIndex
  }
  explicitSideMemory.foreach { memory =>
    memory.io.writeEnable := sideWriteEnable
    memory.io.writeAddress := sideCountReg(addressBits - 1, 0)
    memory.io.writeData := io.unpredictable.bits.value
  }

  io.metadata.valid := metadataPendingReg
  io.metadata.bits.codecConfig.frameId := frameIdReg
  io.metadata.bits.codecConfig.sampleCount := sampleCountReg
  io.metadata.bits.codecConfig.absErrorBound := absErrorBoundReg
  io.metadata.bits.unpredictableCount := completedSideCountReg

  val indexOutputSpace =
    !indexOutputValidReg || io.indexOut.ready
  val indexReadEnable = replayActiveReg && !indexDoneReg &&
    !indexPendingReg && indexOutputSpace &&
    indexIssuePositionReg < sampleCountReg
  val indexReadAddress =
    indexIssuePositionReg(addressBits - 1, 0)
  val indexReadData = Wire(UInt(Sz3IntConstants.QuantIndexBits.W))
  indexReadData := 0.U
  inferredIndexMemory.foreach { memory =>
    indexReadData := memory.read(indexReadAddress, indexReadEnable)
  }
  explicitIndexMemory.foreach { memory =>
    memory.io.readEnable := indexReadEnable
    memory.io.readAddress := indexReadAddress
    indexReadData := memory.io.readData
  }

  val sideOutputSpace =
    !sideOutputValidReg || io.unpredictableOut.ready
  val sideReadEnable = replayActiveReg && !sideDoneReg &&
    !sidePendingReg && sideOutputSpace &&
    sideIssuePositionReg < completedSideCountReg
  val sideReadAddress = sideIssuePositionReg(addressBits - 1, 0)
  val sideReadData = Wire(UInt(Sz3IntConstants.SampleBits.W))
  sideReadData := 0.U
  inferredSideMemory.foreach { memory =>
    sideReadData := memory.read(sideReadAddress, sideReadEnable)
  }
  explicitSideMemory.foreach { memory =>
    memory.io.readEnable := sideReadEnable
    memory.io.readAddress := sideReadAddress
    sideReadData := memory.io.readData
  }

  val nextIndexOutputPosition =
    indexOutputPositionReg.pad(countBits) + 1.U
  val indexOutputIsLast =
    nextIndexOutputPosition === sampleCountReg
  io.indexOut.valid := indexOutputValidReg
  io.indexOut.bits.quantIndex := indexOutputDataReg
  io.indexOut.bits.frameStart := indexOutputPositionReg === 0.U
  io.indexOut.bits.frameEnd := indexOutputIsLast
  io.unpredictableOut.valid := sideOutputValidReg
  io.unpredictableOut.bits.value := sideOutputDataReg

  when(io.cfg.fire) {
    indexCountReg := 0.U
    neededSideCountReg := 0.U
    sideCountReg := 0.U
    when(cfgInvalid) {
      collectingReg := false.B
    }.otherwise {
      collectingReg := true.B
      frameIdReg := io.cfg.bits.frameId
      sampleCountReg := io.cfg.bits.sampleCount
      absErrorBoundReg := io.cfg.bits.absErrorBound
    }
  }

  when(collectingReg) {
    when(indexFire) {
      indexCountReg := nextIndexCount
      neededSideCountReg := nextNeededSideCount
    }
    when(sideFire) {
      sideCountReg := nextSideCount
    }
    when(markerError || tooManySides) {
      collectingReg := false.B
    }.elsewhen(frameComplete) {
      collectingReg := false.B
      completedSideCountReg := nextSideCount
      metadataPendingReg := true.B
    }
  }

  when(io.metadata.fire) {
    metadataPendingReg := false.B
    replayActiveReg := true.B
    indexIssuePositionReg := 0.U
    indexPendingReg := false.B
    indexOutputValidReg := false.B
    indexDoneReg := false.B
    sideIssuePositionReg := 0.U
    sidePendingReg := false.B
    sideOutputValidReg := false.B
    sideDoneReg := completedSideCountReg === 0.U
  }

  when(io.indexOut.fire) {
    indexOutputValidReg := false.B
    when(indexOutputIsLast) {
      indexDoneReg := true.B
    }
  }
  when(indexReadEnable) {
    indexPendingReg := true.B
    indexPendingPositionReg := indexReadAddress
    indexIssuePositionReg := indexIssuePositionReg + 1.U
  }
  when(indexPendingReg) {
    indexPendingReg := false.B
    indexOutputValidReg := true.B
    indexOutputDataReg := indexReadData
    indexOutputPositionReg := indexPendingPositionReg
  }

  when(io.unpredictableOut.fire) {
    sideOutputValidReg := false.B
    when(sideIssuePositionReg === completedSideCountReg &&
        !sidePendingReg) {
      sideDoneReg := true.B
    }
  }
  when(sideReadEnable) {
    sidePendingReg := true.B
    sideIssuePositionReg := sideIssuePositionReg + 1.U
  }
  when(sidePendingReg) {
    sidePendingReg := false.B
    sideOutputValidReg := true.B
    sideOutputDataReg := sideReadData
  }

  val indexDoneNext = indexDoneReg ||
    (io.indexOut.fire && indexOutputIsLast)
  val sideDoneNext = sideDoneReg ||
    (io.unpredictableOut.fire &&
      sideIssuePositionReg === completedSideCountReg &&
      !sidePendingReg)
  when(replayActiveReg && indexDoneNext && sideDoneNext) {
    replayActiveReg := false.B
  }
}

/** Emits the inferred synchronous-memory implementation for inspection. */
object EmitSz3DenseSideFrameStoreSyncMem extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameStoreSyncMem(64),
    Array("--target-dir", "build/sz3_dense_side_frame_store_sync_mem")
  )
}

/** Emits the 4,096-sample capacity used to qualify physical scaling. */
object EmitSz3DenseSideFrameStoreExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameStoreSyncMem(
      4096, useExplicitBlockRam = true),
    Array(
      "--target-dir",
      "build/sz3_dense_side_frame_store_explicit_block_ram_4096"
    )
  )
}

/** Emits the explicitly block-RAM-backed implementation for Vivado. */
object EmitSz3DenseSideFrameStoreExplicitBlockRam extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DenseSideFrameStoreSyncMem(64, useExplicitBlockRam = true),
    Array(
      "--target-dir",
      "build/sz3_dense_side_frame_store_explicit_block_ram"
    )
  )
}
