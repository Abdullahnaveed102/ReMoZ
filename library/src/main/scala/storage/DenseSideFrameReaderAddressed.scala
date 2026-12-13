/*
 * ReMoZ | storage | DenseSideFrameReaderAddressed
 *
 * - Input: in (DenseSideStoredFrame).
 * - Outputs: metadata, dense, side, error.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import chisel3.experimental.{ChiselAnnotation, annotate}
import firrtl.AttributeAnnotation
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Sequentially validates a bounded dense/side record into addressed storage.
  *
  * [[DenseSideFrameReader]] is the zero-capture-latency semantic reference, but
  * its complete input record is copied into a wide register. This alternative
  * keeps the same typed input and replay streams while scanning one dense or
  * side entry per cycle into independent synchronous memories. The source must
  * obey the normal Decoupled rule and hold the record stable until `ready`.
  * Nothing becomes visible until count, padding, side-cardinality, and optional
  * sentinel checks have all completed, so malformed records cannot leak a
  * partial metadata or data stream.
  *
  * `sideSentinel`, when present, requires every used dense entry to request a
  * side value exactly when its dense value equals the sentinel. This makes the
  * addressed transport reusable by escape-code formats without hard-coding a
  * particular compressor family. Dense and side replay remain independent and
  * stable under arbitrary downstream stalls.
  */
class DenseSideFrameReaderAddressed(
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
  // The derived cardinality can reach maxDenseItems even when the declared
  // side capacity is much smaller. Giving it sideCountBits would wrap an
  // over-capacity bitmap (for example 4 -> 0 at maxSideItems = 2) and could
  // make a malformed record appear canonical.
  private val derivedSideCountBits = denseCountBits
  private val denseAddressBits = log2Ceil(maxDenseItems)
  private val sideAddressBits = log2Ceil(maxSideItems)
  private val denseWordBits = denseBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    )))
    val metadata = Decoupled(new DenseSideFrameMetadata(
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    ))
    val dense = Decoupled(new DenseSideDenseBeat(denseBits))
    val side = Decoupled(new DenseSideValue(sideBits))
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

  val Seq(sIdle, sCaptureDense, sCaptureSide, sMetadata, sReplay) =
    Enum(5)
  val stateReg = RegInit(sIdle)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val denseCountReg = Reg(UInt(denseCountBits.W))
  val sideCountReg = Reg(UInt(sideCountBits.W))
  val metadataReg = Reg(UInt(metadataBits.W))
  val captureDenseIndexReg = RegInit(0.U(denseAddressBits.W))
  val captureSideIndexReg = RegInit(0.U(sideAddressBits.W))
  val derivedSideCountReg = RegInit(0.U(derivedSideCountBits.W))
  val captureErrorReg = RegInit(false.B)

  val denseIssuePositionReg = RegInit(0.U(denseCountBits.W))
  val densePendingReg = RegInit(false.B)
  val densePendingPositionReg = Reg(UInt(denseAddressBits.W))
  val denseOutputValidReg = RegInit(false.B)
  val denseOutputDataReg = Reg(UInt(denseBits.W))
  val denseOutputNeedsSideReg = Reg(Bool())
  val denseOutputPositionReg = Reg(UInt(denseAddressBits.W))
  val denseDoneReg = RegInit(false.B)

  val sideIssuePositionReg = RegInit(0.U(sideCountBits.W))
  val sidePendingReg = RegInit(false.B)
  val sideOutputValidReg = RegInit(false.B)
  val sideOutputDataReg = Reg(UInt(sideBits.W))
  val sideDoneReg = RegInit(false.B)

  val scalarInputValid =
    io.in.bits.denseCount =/= 0.U &&
      io.in.bits.denseCount <= maxDenseItems.U &&
      io.in.bits.sideCount <= maxSideItems.U &&
      io.in.bits.sideCount <= io.in.bits.denseCount
  val scalarError = stateReg === sIdle && io.in.valid && !scalarInputValid

  val captureDenseUsed =
    captureDenseIndexReg.pad(denseCountBits) < denseCountReg
  val captureDenseData = io.in.bits.denseData(captureDenseIndexReg)
  val captureDenseNeedsSide =
    io.in.bits.denseNeedsSide(captureDenseIndexReg)
  val captureDensePaddingError = !captureDenseUsed &&
    (captureDenseData =/= 0.U || captureDenseNeedsSide)
  val captureDenseSentinelError = sideSentinel match {
    case Some(sentinel) => captureDenseUsed &&
      (captureDenseNeedsSide =/= (captureDenseData === sentinel.U))
    case None => false.B
  }
  val captureDenseError =
    captureDensePaddingError || captureDenseSentinelError
  val captureDenseFinal = captureDenseIndexReg === (maxDenseItems - 1).U

  val captureSideUsed =
    captureSideIndexReg.pad(sideCountBits) < sideCountReg
  val captureSideData = io.in.bits.sideData(captureSideIndexReg)
  val captureSideError = !captureSideUsed && captureSideData =/= 0.U
  val captureSideFinal = captureSideIndexReg === (maxSideItems - 1).U
  val captureFinalError = captureErrorReg || captureSideError ||
    derivedSideCountReg =/= sideCountReg.pad(derivedSideCountBits)

  // A malformed scalar header is consumed immediately. A structurally valid
  // record is accepted only on the final capture cycle, after every vector
  // element has been checked and the synchronous writes have been scheduled.
  io.in.ready := scalarError ||
    (stateReg === sCaptureSide && captureSideFinal)
  io.error.valid := scalarError ||
    (io.in.fire && stateReg === sCaptureSide && captureFinalError)
  io.error.bits := StreamStatus.ProtocolViolation

  val denseWriteEnable = stateReg === sCaptureDense && io.in.valid &&
    captureDenseUsed
  val denseWriteData = Cat(captureDenseNeedsSide, captureDenseData)
  val sideWriteEnable = stateReg === sCaptureSide && io.in.valid &&
    captureSideUsed

  inferredDenseMemory.foreach { memory =>
    when(denseWriteEnable) {
      memory.write(captureDenseIndexReg, denseWriteData)
    }
  }
  inferredSideMemory.foreach { memory =>
    when(sideWriteEnable) {
      memory.write(captureSideIndexReg, captureSideData)
    }
  }
  explicitDenseMemory.foreach { memory =>
    memory.io.writeEnable := denseWriteEnable
    memory.io.writeAddress := captureDenseIndexReg
    memory.io.writeData := denseWriteData
  }
  explicitSideMemory.foreach { memory =>
    memory.io.writeEnable := sideWriteEnable
    memory.io.writeAddress := captureSideIndexReg
    memory.io.writeData := captureSideData
  }

  io.metadata.valid := stateReg === sMetadata
  io.metadata.bits.frameId := frameIdReg
  io.metadata.bits.denseCount := denseCountReg
  io.metadata.bits.sideCount := sideCountReg
  io.metadata.bits.metadata := metadataReg

  val denseOutputSpace = !denseOutputValidReg || io.dense.ready
  val denseReadEnable = stateReg === sReplay && !denseDoneReg &&
    !densePendingReg && denseOutputSpace &&
    denseIssuePositionReg < denseCountReg
  val denseReadAddress =
    denseIssuePositionReg(denseAddressBits - 1, 0)
  val denseReadData = Wire(UInt(denseWordBits.W))
  denseReadData := 0.U
  inferredDenseMemory.foreach { memory =>
    denseReadData := memory.read(denseReadAddress, denseReadEnable)
  }
  explicitDenseMemory.foreach { memory =>
    memory.io.readEnable := denseReadEnable
    memory.io.readAddress := denseReadAddress
    denseReadData := memory.io.readData
  }

  val sideOutputSpace = !sideOutputValidReg || io.side.ready
  val sideReadEnable = stateReg === sReplay && !sideDoneReg &&
    !sidePendingReg && sideOutputSpace &&
    sideIssuePositionReg < sideCountReg
  val sideReadAddress = sideIssuePositionReg(sideAddressBits - 1, 0)
  val sideReadData = Wire(UInt(sideBits.W))
  sideReadData := 0.U
  inferredSideMemory.foreach { memory =>
    sideReadData := memory.read(sideReadAddress, sideReadEnable)
  }
  explicitSideMemory.foreach { memory =>
    memory.io.readEnable := sideReadEnable
    memory.io.readAddress := sideReadAddress
    sideReadData := memory.io.readData
  }

  val nextDenseOutputPosition =
    denseOutputPositionReg.pad(denseCountBits) + 1.U
  val denseOutputIsLast = nextDenseOutputPosition === denseCountReg
  io.dense.valid := denseOutputValidReg
  io.dense.bits.data := denseOutputDataReg
  io.dense.bits.needsSide := denseOutputNeedsSideReg
  io.dense.bits.frameStart := denseOutputPositionReg === 0.U
  io.dense.bits.frameEnd := denseOutputIsLast
  io.side.valid := sideOutputValidReg
  io.side.bits.data := sideOutputDataReg

  when(stateReg === sIdle && io.in.valid && scalarInputValid) {
    frameIdReg := io.in.bits.frameId
    denseCountReg := io.in.bits.denseCount
    sideCountReg := io.in.bits.sideCount
    metadataReg := io.in.bits.metadata
    captureDenseIndexReg := 0.U
    derivedSideCountReg := 0.U
    captureErrorReg := false.B
    stateReg := sCaptureDense
  }

  when(stateReg === sCaptureDense && io.in.valid) {
    captureErrorReg := captureErrorReg || captureDenseError
    when(captureDenseUsed && captureDenseNeedsSide) {
      derivedSideCountReg := derivedSideCountReg + 1.U
    }
    when(captureDenseFinal) {
      captureSideIndexReg := 0.U
      stateReg := sCaptureSide
    }.otherwise {
      captureDenseIndexReg := captureDenseIndexReg + 1.U
    }
  }

  when(stateReg === sCaptureSide && io.in.valid) {
    captureErrorReg := captureErrorReg || captureSideError
    when(captureSideFinal) {
      when(captureFinalError) {
        stateReg := sIdle
      }.otherwise {
        stateReg := sMetadata
      }
    }.otherwise {
      captureSideIndexReg := captureSideIndexReg + 1.U
    }
  }

  when(io.metadata.fire) {
    stateReg := sReplay
    denseIssuePositionReg := 0.U
    densePendingReg := false.B
    denseOutputValidReg := false.B
    denseDoneReg := false.B
    sideIssuePositionReg := 0.U
    sidePendingReg := false.B
    sideOutputValidReg := false.B
    sideDoneReg := sideCountReg === 0.U
  }

  when(io.dense.fire) {
    denseOutputValidReg := false.B
    when(denseOutputIsLast) {
      denseDoneReg := true.B
    }
  }
  when(denseReadEnable) {
    densePendingReg := true.B
    densePendingPositionReg := denseReadAddress
    denseIssuePositionReg := denseIssuePositionReg + 1.U
  }
  when(densePendingReg) {
    densePendingReg := false.B
    denseOutputValidReg := true.B
    denseOutputDataReg := denseReadData(denseBits - 1, 0)
    denseOutputNeedsSideReg := denseReadData(denseBits)
    denseOutputPositionReg := densePendingPositionReg
  }

  when(io.side.fire) {
    sideOutputValidReg := false.B
    when(sideIssuePositionReg === sideCountReg && !sidePendingReg) {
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

  val denseDoneNext = denseDoneReg ||
    (io.dense.fire && denseOutputIsLast)
  val sideDoneNext = sideDoneReg ||
    (io.side.fire && sideIssuePositionReg === sideCountReg &&
      !sidePendingReg)
  when(stateReg === sReplay && denseDoneNext && sideDoneNext) {
    stateReg := sIdle
  }
}

/** Emits the explicit-memory PEH-style configuration for RTL inspection. */
object EmitDenseSideFrameReaderAddressed7x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideFrameReaderAddressed(
      7,
      16,
      64,
      64,
      metadataBits = 39,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/dense_side_frame_reader_addressed_7x16")
  )
}
