/*
 * ReMoZ | storage | DenseSideFrameReader, DenseSideFrameWriter
 *
 * Store a dense stream with an optional side value for each entry.
 * - The writer derives the side count from the dense entries.
 * - After metadata, the reader can advance the two streams independently.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Collects one bounded dense stream and its ordered conditional side stream.
  *
  * The dense count is configured before data. Each dense beat declares whether
  * one side value is required, allowing the writer to derive and validate the
  * side count without codec-specific sentinel knowledge. Dense and side inputs
  * may stall or arrive independently. The completed record is canonical: all
  * unused vector entries are driven to zero.
  *
  * This register-backed implementation is the correctness baseline. Its public
  * record and stream contracts can later front SRAM or external-memory storage
  * without changing compressor-family adapters.
  */
class DenseSideFrameWriter(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1,
    "maxSideItems exceeds the safe +1 counter range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  private val denseCountBits = log2Ceil(maxDenseItems + 1)
  private val sideCountBits  = log2Ceil(maxSideItems + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new DenseSideFrameConfig(maxDenseItems, frameIdBits, metadataBits)))
    val dense = Flipped(Decoupled(new DenseSideDenseBeat(denseBits)))
    val side  = Flipped(Decoupled(new DenseSideValue(sideBits)))
    val out = Decoupled(new DenseSideStoredFrame(
      denseBits,
      sideBits,
      maxDenseItems,
      maxSideItems,
      frameIdBits,
      metadataBits
    ))
    val error = Valid(StreamStatus())
  })

  val activeReg            = RegInit(false.B)
  val outValidReg          = RegInit(false.B)
  val frameIdReg           = Reg(UInt(frameIdBits.W))
  val metadataReg          = Reg(UInt(metadataBits.W))
  val expectedDenseCountReg = Reg(UInt(denseCountBits.W))
  val denseCountReg        = RegInit(0.U(denseCountBits.W))
  val neededSideCountReg   = RegInit(0.U(sideCountBits.W))
  val sideCountReg         = RegInit(0.U(sideCountBits.W))
  val completedSideCountReg = Reg(UInt(sideCountBits.W))
  val denseDataReg         = Reg(Vec(maxDenseItems, UInt(denseBits.W)))
  val denseNeedsSideReg    = Reg(Vec(maxDenseItems, Bool()))
  val sideDataReg          = Reg(Vec(maxSideItems, UInt(sideBits.W)))

  io.cfg.ready := !activeReg && !outValidReg
  io.dense.ready :=
    activeReg && denseCountReg < expectedDenseCountReg
  io.side.ready := activeReg && sideCountReg < maxSideItems.U

  val cfgInvalid =
    io.cfg.bits.denseCount === 0.U ||
    io.cfg.bits.denseCount > maxDenseItems.U
  val cfgError = io.cfg.fire && cfgInvalid

  val denseFire = io.dense.fire
  val sideFire  = io.side.fire
  val denseCountNext = denseCountReg + denseFire.asUInt
  val sideCountNext  = sideCountReg + sideFire.asUInt
  val neededSideCountNext =
    neededSideCountReg + (denseFire && io.dense.bits.needsSide).asUInt

  val expectedFrameStart = denseCountReg === 0.U
  val expectedFrameEnd = denseCountNext === expectedDenseCountReg
  val denseMarkerError = denseFire && (
    io.dense.bits.frameStart =/= expectedFrameStart ||
    io.dense.bits.frameEnd =/= expectedFrameEnd
  )
  val neededSideCapacityError =
    denseFire && io.dense.bits.needsSide &&
    neededSideCountReg === maxSideItems.U

  val allDenseNext =
    denseCountReg === expectedDenseCountReg ||
    (denseFire && denseCountNext === expectedDenseCountReg)
  val tooManySidesNext =
    activeReg && allDenseNext && sideCountNext > neededSideCountNext
  val completeNext =
    activeReg && allDenseNext && sideCountNext === neededSideCountNext

  io.error.valid :=
    cfgError || denseMarkerError ||
    neededSideCapacityError || tooManySidesNext
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    Mux(neededSideCapacityError,
      StreamStatus.CapacityExceeded,
      StreamStatus.ProtocolViolation)
  )

  io.out.valid := outValidReg
  io.out.bits.frameId    := frameIdReg
  io.out.bits.denseCount := expectedDenseCountReg
  io.out.bits.sideCount  := completedSideCountReg
  io.out.bits.metadata   := metadataReg
  for (i <- 0 until maxDenseItems) {
    val used = i.U < expectedDenseCountReg
    io.out.bits.denseData(i) := Mux(used, denseDataReg(i), 0.U)
    io.out.bits.denseNeedsSide(i) :=
      Mux(used, denseNeedsSideReg(i), false.B)
  }
  for (i <- 0 until maxSideItems) {
    io.out.bits.sideData(i) :=
      Mux(i.U < completedSideCountReg, sideDataReg(i), 0.U)
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    denseCountReg      := 0.U
    neededSideCountReg := 0.U
    sideCountReg       := 0.U
    when(cfgInvalid) {
      activeReg := false.B
    }.otherwise {
      activeReg             := true.B
      frameIdReg            := io.cfg.bits.frameId
      metadataReg           := io.cfg.bits.metadata
      expectedDenseCountReg := io.cfg.bits.denseCount
    }
  }

  when(activeReg) {
    when(denseFire) {
      denseDataReg(denseCountReg)      := io.dense.bits.data
      denseNeedsSideReg(denseCountReg) := io.dense.bits.needsSide
      denseCountReg                    := denseCountNext
      neededSideCountReg               := neededSideCountNext
    }
    when(sideFire) {
      sideDataReg(sideCountReg) := io.side.bits.data
      sideCountReg              := sideCountNext
    }

    when(denseMarkerError || neededSideCapacityError || tooManySidesNext) {
      activeReg := false.B
    }.elsewhen(completeNext) {
      activeReg              := false.B
      completedSideCountReg  := sideCountNext
      outValidReg            := true.B
    }
  }
}

/**
  * Validates and replays a canonical bounded dense/side storage record.
  *
  * Metadata is released first. Dense and side outputs then advance
  * independently while preserving order. The reader checks count bounds,
  * dense-to-side cardinality, and zero padding before exposing any part of a
  * malformed frame.
  */
class DenseSideFrameReader(
    val denseBits: Int,
    val sideBits: Int,
    val maxDenseItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 32,
    val captureBeforeValidation: Boolean = false
) extends Module {
  require(denseBits >= 1)
  require(sideBits >= 1)
  require(maxDenseItems >= 1 && maxDenseItems <= Int.MaxValue - 1,
    "maxDenseItems exceeds the safe +1 counter range")
  require(maxSideItems >= 1 && maxSideItems <= maxDenseItems &&
    maxSideItems <= Int.MaxValue - 1,
    "maxSideItems exceeds the safe +1 counter range")
  require(frameIdBits >= 1)
  require(metadataBits >= 1)

  private val denseCountBits = log2Ceil(maxDenseItems + 1)
  private val sideCountBits  = log2Ceil(maxSideItems + 1)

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
    val side  = Decoupled(new DenseSideValue(sideBits))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val metadataPendingReg = RegInit(false.B)
  val frameReg = Reg(new DenseSideStoredFrame(
    denseBits,
    sideBits,
    maxDenseItems,
    maxSideItems,
    frameIdBits,
    metadataBits
  ))
  val densePositionReg = RegInit(0.U(denseCountBits.W))
  val sidePositionReg  = RegInit(0.U(sideCountBits.W))

  val denseCountValid =
    io.in.bits.denseCount =/= 0.U &&
    io.in.bits.denseCount <= maxDenseItems.U
  val sideCountValid =
    io.in.bits.sideCount <= maxSideItems.U &&
    io.in.bits.sideCount <= io.in.bits.denseCount
  val derivedSideCount = PopCount((0 until maxDenseItems).map { i =>
    i.U < io.in.bits.denseCount && io.in.bits.denseNeedsSide(i)
  })
  val cardinalityValid = derivedSideCount === io.in.bits.sideCount
  val densePaddingCanonical = (0 until maxDenseItems).map { i =>
    i.U < io.in.bits.denseCount ||
    (io.in.bits.denseData(i) === 0.U && !io.in.bits.denseNeedsSide(i))
  }.reduce(_ && _)
  val sidePaddingCanonical = (0 until maxSideItems).map { i =>
    i.U < io.in.bits.sideCount || io.in.bits.sideData(i) === 0.U
  }.reduce(_ && _)
  val inputValid =
    denseCountValid && sideCountValid && cardinalityValid &&
    densePaddingCanonical && sidePaddingCanonical

  io.in.ready := !activeReg
  io.error.valid := io.in.fire && !inputValid
  io.error.bits  := StreamStatus.ProtocolViolation

  io.metadata.valid := activeReg && metadataPendingReg
  io.metadata.bits.frameId    := frameReg.frameId
  io.metadata.bits.denseCount := frameReg.denseCount
  io.metadata.bits.sideCount  := frameReg.sideCount
  io.metadata.bits.metadata   := frameReg.metadata

  io.dense.valid :=
    activeReg && !metadataPendingReg &&
    densePositionReg < frameReg.denseCount
  io.dense.bits.data := frameReg.denseData(densePositionReg)
  io.dense.bits.needsSide := frameReg.denseNeedsSide(densePositionReg)
  io.dense.bits.frameStart := densePositionReg === 0.U
  io.dense.bits.frameEnd :=
    densePositionReg + 1.U === frameReg.denseCount

  io.side.valid :=
    activeReg && !metadataPendingReg &&
    sidePositionReg < frameReg.sideCount
  io.side.bits.data := frameReg.sideData(sidePositionReg)

  when(io.in.fire) {
    densePositionReg := 0.U
    sidePositionReg  := 0.U
    if (captureBeforeValidation) {
      // Capturing data independently from its visibility check prevents the
      // whole-record validator from becoming reset/enable logic on every data
      // register. Malformed records are still rejected in the acceptance
      // cycle, and active/output state remains gated by the same predicate.
      frameReg := io.in.bits
      when(inputValid) {
        activeReg          := true.B
        metadataPendingReg := true.B
      }.otherwise {
        activeReg          := false.B
        metadataPendingReg := false.B
      }
    } else {
      when(inputValid) {
        frameReg           := io.in.bits
        activeReg          := true.B
        metadataPendingReg := true.B
      }
    }
  }

  when(io.metadata.fire) {
    metadataPendingReg := false.B
  }

  val denseFire = io.dense.fire
  val sideFire  = io.side.fire
  val denseDoneNext =
    densePositionReg >= frameReg.denseCount ||
    (denseFire && densePositionReg + 1.U === frameReg.denseCount)
  val sideDoneNext =
    frameReg.sideCount === 0.U ||
    sidePositionReg >= frameReg.sideCount ||
    (sideFire && sidePositionReg + 1.U === frameReg.sideCount)

  when(denseFire) {
    densePositionReg := densePositionReg + 1.U
  }
  when(sideFire) {
    sidePositionReg := sidePositionReg + 1.U
  }
  when(activeReg && !metadataPendingReg &&
      denseDoneNext && sideDoneNext) {
    activeReg := false.B
  }
}

/**
  * Same-contract reader timing candidate with eager input-register capture.
  *
  * Validation remains immediate and no malformed record becomes visible. The
  * only architectural change is that accepted input bits load the private
  * record register independently of the validation result, shortening the
  * validation-to-storage control cone in composed writer/reader pipelines.
  */
class DenseSideFrameReaderEagerCapture(
    denseBits: Int,
    sideBits: Int,
    maxDenseItems: Int,
    maxSideItems: Int,
    frameIdBits: Int = 16,
    metadataBits: Int = 32
) extends DenseSideFrameReader(
  denseBits,
  sideBits,
  maxDenseItems,
  maxSideItems,
  frameIdBits,
  metadataBits,
  captureBeforeValidation = true
)

/** Emits the bounded generic dense/side frame writer baseline. */
object EmitDenseSideFrameWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideFrameWriter(16, 32, 64, 64),
    Array("--target-dir", "build/dense_side_frame_writer")
  )
}

/** Emits the bounded generic dense/side frame reader baseline. */
object EmitDenseSideFrameReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideFrameReader(16, 32, 64, 64),
    Array("--target-dir", "build/dense_side_frame_reader")
  )
}


/** Emits the eager-capture generic dense/side reader timing candidate. */
object EmitDenseSideFrameReaderEagerCapture extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideFrameReaderEagerCapture(16, 32, 64, 64),
    Array("--target-dir", "build/dense_side_frame_reader_eager_capture")
  )
}
