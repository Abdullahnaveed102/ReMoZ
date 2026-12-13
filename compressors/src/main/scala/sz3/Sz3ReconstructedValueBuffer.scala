/*
 * ReMoZ | sz3 | Sz3ReconstructedValueBuffer
 *
 * Bounded SZ3 source/reconstruction store with explicit feedback ordering.
 * - Definitions: Sz3ReconstructedValueBufferIO, EmitSz3ReconstructedValueBuffer.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Public transaction contract shared by reconstructed-value stores. */
class Sz3ReconstructedValueBufferIO(val maxSamples: Int) extends Bundle {
  val cfg =
    Flipped(Decoupled(new Sz3ReconstructedBufferConfig(maxSamples)))
  val load =
    Flipped(Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits)))
  val visit =
    Flipped(Decoupled(new Sz3InterpolationVisit(maxSamples)))
  val operands =
    Decoupled(new Sz3InterpolationOperands(maxSamples))
  val write =
    Flipped(Decoupled(new Sz3ReconstructedWrite(maxSamples)))
  // Optional decoder-only drain; implementations that do not enable shared
  // feedback/output storage keep this channel permanently invalid.
  val orderedOut =
    Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
  val error = Valid(StreamStatus())
}

/**
  * Bounded SZ3 source/reconstruction store with explicit feedback ordering.
  *
  * Compressor mode first preloads one signed-int32 source frame; decoder mode
  * begins with no valid samples. A visit reads the original current value (only
  * in compressor mode) and up to two already reconstructed neighbours into a
  * held response. The buffer will not accept another visit until that response
  * transfers and the matching reconstructed write commits. This serialized
  * correctness baseline prevents a later prediction from observing stale
  * original data.
  *
  * Storage uses registers and asynchronous indexed reads in this first version.
  * A scheduled BRAM implementation may replace it behind the same transaction.
  */
class Sz3ReconstructedValueBuffer(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096,
    "Sz3ReconstructedValueBuffer supports bounded frames of 2..4096 entries")

  private val countBits   = log2Ceil(maxSamples + 1)
  private val addressBits = log2Ceil(maxSamples)

  val io = IO(new Sz3ReconstructedValueBufferIO(maxSamples))

  val values = Reg(Vec(maxSamples, UInt(Sz3IntConstants.SampleBits.W)))
  val valid = RegInit(VecInit(Seq.fill(maxSamples)(false.B)))

  val activeReg         = RegInit(false.B)
  val loadingReg        = RegInit(false.B)
  val preloadSourceReg  = RegInit(false.B)
  val responseValidReg  = RegInit(false.B)
  val writePendingReg   = RegInit(false.B)
  val frameIdReg        = RegInit(0.U(16.W))
  val sampleCountReg    = RegInit(1.U(countBits.W))
  val loadIndexReg      = RegInit(0.U(countBits.W))
  val writeCountReg     = RegInit(0.U(countBits.W))
  val pendingIndexReg   = RegInit(0.U(addressBits.W))
  val pendingStartReg   = RegInit(false.B)
  val pendingEndReg     = RegInit(false.B)
  val responseReg       = Reg(new Sz3InterpolationOperands(maxSamples))
  val errorValidReg     = RegInit(false.B)
  val errorStatusReg    = RegInit(StreamStatus.ProtocolViolation)

  val requestedCount = io.cfg.bits.sampleCount
  val cfgSupported = requestedCount >= 1.U &&
    requestedCount <= maxSamples.U &&
    requestedCount <= 4096.U

  io.cfg.ready := !activeReg && !responseValidReg &&
    !writePendingReg && !errorValidReg
  io.load.ready := activeReg && loadingReg
  io.visit.ready := activeReg && !loadingReg &&
    !responseValidReg && !writePendingReg
  io.operands.valid := responseValidReg
  io.operands.bits := responseReg
  io.write.ready := activeReg && !loadingReg &&
    writePendingReg && !responseValidReg
  io.orderedOut.valid := false.B
  io.orderedOut.bits :=
    0.U.asTypeOf(io.orderedOut.bits)
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    frameIdReg := io.cfg.bits.frameId
    sampleCountReg := Mux(cfgSupported, requestedCount, 1.U)
    preloadSourceReg := io.cfg.bits.preloadSource
    loadIndexReg := 0.U
    writeCountReg := 0.U
    responseValidReg := false.B
    writePendingReg := false.B
    pendingIndexReg := 0.U
    pendingStartReg := false.B
    pendingEndReg := false.B
    for (index <- 0 until maxSamples) {
      valid(index) := false.B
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
    val expectedLast = loadIndexReg === sampleCountReg - 1.U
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
      val loadAddress = loadIndexReg(addressBits - 1, 0)
      values(loadAddress) := io.load.bits.samples(0)
      valid(loadAddress) := true.B
      when(expectedLast) {
        loadingReg := false.B
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  val currentInRange = io.visit.bits.currentIndex < sampleCountReg
  val firstInRange = io.visit.bits.firstIndex < sampleCountReg
  val secondInRange = io.visit.bits.secondIndex < sampleCountReg
  val currentAddress = io.visit.bits.currentIndex
  val firstAddress = io.visit.bits.firstIndex
  val secondAddress = io.visit.bits.secondIndex

  val zeroVisit = io.visit.bits.kind === Sz3InterpolationKind.Zero
  val linearVisit = io.visit.bits.kind === Sz3InterpolationKind.Linear
  val copyVisit = io.visit.bits.kind === Sz3InterpolationKind.CopyLeft
  val extrapolateVisit =
    io.visit.bits.kind === Sz3InterpolationKind.LinearExtrapolate

  val zeroCanonical = io.visit.bits.visitOrdinal === 0.U &&
    io.visit.bits.currentIndex === 0.U &&
    io.visit.bits.firstIndex === 0.U &&
    io.visit.bits.secondIndex === 0.U &&
    io.visit.bits.level === 0.U &&
    io.visit.bits.stride === 0.U
  val requiredFirstValid = !zeroVisit &&
    firstInRange && valid(firstAddress)
  val requiredSecondValid = (linearVisit || extrapolateVisit) &&
    secondInRange && valid(secondAddress)
  val unusedSecondCanonical = !copyVisit || io.visit.bits.secondIndex === 0.U
  val sourceCurrentValid =
    !preloadSourceReg || (currentInRange && valid(currentAddress))
  val visitIdentityValid =
    io.visit.bits.frameId === frameIdReg &&
    io.visit.bits.visitOrdinal === writeCountReg &&
    io.visit.bits.frameStart === (writeCountReg === 0.U) &&
    io.visit.bits.frameEnd === (writeCountReg === sampleCountReg - 1.U)
  val kindValid = Mux(
    zeroVisit,
    zeroCanonical,
    (linearVisit || copyVisit || extrapolateVisit) &&
      requiredFirstValid &&
      Mux(copyVisit, unusedSecondCanonical, requiredSecondValid)
  )
  val visitValid =
    visitIdentityValid && currentInRange && sourceCurrentValid && kindValid

  when(io.visit.fire) {
    when(!visitValid) {
      activeReg := false.B
      responseValidReg := false.B
      writePendingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      responseReg.visit := io.visit.bits
      responseReg.originalValue :=
        Mux(preloadSourceReg, values(currentAddress), 0.U)
      responseReg.firstValue :=
        Mux(zeroVisit, 0.U, values(firstAddress))
      responseReg.secondValue :=
        Mux(linearVisit || extrapolateVisit, values(secondAddress), 0.U)
      responseValidReg := true.B
      writePendingReg := true.B
      pendingIndexReg := io.visit.bits.currentIndex
      pendingStartReg := io.visit.bits.frameStart
      pendingEndReg := io.visit.bits.frameEnd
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
    io.write.bits.frameStart === (writeCountReg === 0.U) &&
    io.write.bits.frameEnd === (writeCountReg === sampleCountReg - 1.U)

  when(io.write.fire) {
    when(!writeValid) {
      activeReg := false.B
      writePendingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      values(pendingIndexReg) := io.write.bits.value
      valid(pendingIndexReg) := true.B
      writePendingReg := false.B
      writeCountReg := writeCountReg + 1.U

      when(pendingEndReg) {
        activeReg := false.B
        loadingReg := false.B
        preloadSourceReg := false.B
      }
    }
  }
}

/** Emits a 64-entry serialized SZ3 feedback-buffer baseline. */
object EmitSz3ReconstructedValueBuffer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ReconstructedValueBuffer(64),
    Array("--target-dir", "build/sz3_reconstructed_value_buffer")
  )
}
