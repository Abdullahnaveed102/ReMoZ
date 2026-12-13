/*
 * ReMoZ | formats | CountedByteSectionConcatenator, CountedByteSectionSplitter
 *
 * Exact lengths for one ordered set of locally framed byte sections.
 * - Definitions: CountedByteSectionsConfig, CountedByteSectionConcatenator,
 *   CountedByteSectionSplitter.
 */

package modularhwcomp.formats

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Exact lengths for one ordered set of locally framed byte sections. */
class CountedByteSectionsConfig(
    val sectionCount: Int,
    val maxBytesPerSection: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  require(sectionCount >= 2)
  require(maxBytesPerSection >= 1)
  require(frameIdBits >= 1)

  val frameId = UInt(frameIdBits.W)
  val sectionByteCounts = Vec(
    sectionCount, UInt(log2Ceil(maxBytesPerSection + 1).W))
}

/**
  * Concatenates counted local byte frames into one globally framed byte stream.
  *
  * Empty sections are skipped. Every nonempty input must carry one-byte beats
  * and canonical local start/end markers for its configured length. Output
  * markers cover the complete concatenation and remain stable under arbitrary
  * backpressure. A malformed section aborts the transaction; its partial
  * escaped output must be discarded by the enclosing format owner.
  */
class CountedByteSectionConcatenator(
    val sectionCount: Int,
    val maxBytesPerSection: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(sectionCount >= 2)
  require(maxBytesPerSection >= 1)
  require(frameIdBits >= 1)

  private val sectionIndexBits = math.max(1, log2Ceil(sectionCount))
  private val sectionByteCountBits = log2Ceil(maxBytesPerSection + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new CountedByteSectionsConfig(
      sectionCount, maxBytesPerSection, frameIdBits)))
    val in = Vec(sectionCount, Flipped(Decoupled(new ByteBeat(1))))
    val out = Decoupled(new ByteBeat(1))
    val complete = Valid(UInt(frameIdBits.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val lengthsReg = Reg(Vec(
    sectionCount, UInt(sectionByteCountBits.W)))
  private val sectionIndexReg = RegInit(0.U(sectionIndexBits.W))
  private val byteIndexReg = RegInit(0.U(sectionByteCountBits.W))
  private val firstOutputReg = RegInit(true.B)
  private val errorValidReg = RegInit(false.B)

  private val configHasBytes =
    io.cfg.bits.sectionByteCounts.map(_ =/= 0.U).reduce(_ || _)
  private val configCountInvalid =
    io.cfg.bits.sectionByteCounts
      .map(_ > maxBytesPerSection.U).reduce(_ || _)
  private val firstSection = PriorityEncoder(VecInit(
    io.cfg.bits.sectionByteCounts.map(_ =/= 0.U)))
  private val laterCandidates = VecInit((0 until sectionCount).map { index =>
    index.U > sectionIndexReg && lengthsReg(index) =/= 0.U
  })
  private val laterNonEmpty = laterCandidates.asUInt.orR
  private val nextSection = PriorityEncoder(laterCandidates)
  private val currentLength = lengthsReg(sectionIndexReg)
  private val currentInput = io.in(sectionIndexReg)
  private val expectedLocalStart = byteIndexReg === 0.U
  private val expectedLocalEnd = byteIndexReg + 1.U === currentLength
  private val malformed = currentInput.bits.nBytes =/= 1.U ||
    currentInput.bits.frameStart =/= expectedLocalStart ||
    currentInput.bits.frameEnd =/= expectedLocalEnd

  io.cfg.ready := !activeReg
  io.in.foreach(_.ready := false.B)
  currentInput.ready := activeReg && Mux(malformed, true.B, io.out.ready)
  io.out.valid := activeReg && currentInput.valid && !malformed
  io.out.bits.data := currentInput.bits.data
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := firstOutputReg
  io.out.bits.frameEnd := expectedLocalEnd && !laterNonEmpty
  io.complete.valid := io.out.fire && io.out.bits.frameEnd
  io.complete.bits := frameIdReg
  io.error.valid := errorValidReg ||
    (activeReg && currentInput.valid && malformed)
  io.error.bits := Mux(
    errorValidReg, StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation)
  io.busy := activeReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(!configHasBytes || configCountInvalid) {
      errorValidReg := true.B
      activeReg := false.B
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      lengthsReg := io.cfg.bits.sectionByteCounts
      sectionIndexReg := firstSection
      byteIndexReg := 0.U
      firstOutputReg := true.B
      activeReg := true.B
    }
  }

  when(activeReg && currentInput.valid && malformed) {
    activeReg := false.B
    sectionIndexReg := 0.U
    byteIndexReg := 0.U
    firstOutputReg := true.B
  }
  when(io.out.fire) {
    firstOutputReg := false.B
    when(expectedLocalEnd) {
      byteIndexReg := 0.U
      when(laterNonEmpty) {
        sectionIndexReg := nextSection
      }.otherwise {
        activeReg := false.B
        sectionIndexReg := 0.U
        firstOutputReg := true.B
      }
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Reciprocal of [[CountedByteSectionConcatenator]].
  *
  * One globally framed byte stream is routed into the configured nonempty
  * sections in order, with fresh canonical markers on every local output.
  * Exact counts make truncation, extension, and misplaced global markers local
  * protocol errors rather than family-specific parser behavior.
  */
class CountedByteSectionSplitter(
    val sectionCount: Int,
    val maxBytesPerSection: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(sectionCount >= 2)
  require(maxBytesPerSection >= 1)
  require(frameIdBits >= 1)

  private val sectionIndexBits = math.max(1, log2Ceil(sectionCount))
  private val sectionByteCountBits = log2Ceil(maxBytesPerSection + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new CountedByteSectionsConfig(
      sectionCount, maxBytesPerSection, frameIdBits)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Vec(sectionCount, Decoupled(new ByteBeat(1)))
    val complete = Valid(UInt(frameIdBits.W))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val frameIdReg = Reg(UInt(frameIdBits.W))
  private val lengthsReg = Reg(Vec(
    sectionCount, UInt(sectionByteCountBits.W)))
  private val sectionIndexReg = RegInit(0.U(sectionIndexBits.W))
  private val byteIndexReg = RegInit(0.U(sectionByteCountBits.W))
  private val firstInputReg = RegInit(true.B)
  private val errorValidReg = RegInit(false.B)

  private val configHasBytes =
    io.cfg.bits.sectionByteCounts.map(_ =/= 0.U).reduce(_ || _)
  private val configCountInvalid =
    io.cfg.bits.sectionByteCounts
      .map(_ > maxBytesPerSection.U).reduce(_ || _)
  private val firstSection = PriorityEncoder(VecInit(
    io.cfg.bits.sectionByteCounts.map(_ =/= 0.U)))
  private val laterCandidates = VecInit((0 until sectionCount).map { index =>
    index.U > sectionIndexReg && lengthsReg(index) =/= 0.U
  })
  private val laterNonEmpty = laterCandidates.asUInt.orR
  private val nextSection = PriorityEncoder(laterCandidates)
  private val currentLength = lengthsReg(sectionIndexReg)
  private val expectedLocalStart = byteIndexReg === 0.U
  private val expectedLocalEnd = byteIndexReg + 1.U === currentLength
  private val expectedGlobalEnd = expectedLocalEnd && !laterNonEmpty
  private val malformed = io.in.bits.nBytes =/= 1.U ||
    io.in.bits.frameStart =/= firstInputReg ||
    io.in.bits.frameEnd =/= expectedGlobalEnd
  private val currentOutputReady = io.out(sectionIndexReg).ready

  io.cfg.ready := !activeReg
  io.out.foreach { output =>
    output.valid := false.B
    output.bits.data := io.in.bits.data
    output.bits.nBytes := 1.U
    output.bits.frameStart := expectedLocalStart
    output.bits.frameEnd := expectedLocalEnd
  }
  io.out(sectionIndexReg).valid := activeReg && io.in.valid && !malformed
  io.in.ready := activeReg && Mux(malformed, true.B, currentOutputReady)
  io.complete.valid := io.in.fire && !malformed && expectedGlobalEnd
  io.complete.bits := frameIdReg
  io.error.valid := errorValidReg ||
    (activeReg && io.in.valid && malformed)
  io.error.bits := Mux(
    errorValidReg, StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation)
  io.busy := activeReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(!configHasBytes || configCountInvalid) {
      errorValidReg := true.B
      activeReg := false.B
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      lengthsReg := io.cfg.bits.sectionByteCounts
      sectionIndexReg := firstSection
      byteIndexReg := 0.U
      firstInputReg := true.B
      activeReg := true.B
    }
  }

  when(activeReg && io.in.valid && malformed) {
    activeReg := false.B
    sectionIndexReg := 0.U
    byteIndexReg := 0.U
    firstInputReg := true.B
  }
  when(io.in.fire && !malformed) {
    firstInputReg := false.B
    when(expectedLocalEnd) {
      byteIndexReg := 0.U
      when(laterNonEmpty) {
        sectionIndexReg := nextSection
      }.otherwise {
        activeReg := false.B
        sectionIndexReg := 0.U
        firstInputReg := true.B
      }
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

object EmitCountedByteSectionConcatenator3x1024 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CountedByteSectionConcatenator(3, 1024),
    Array("--target-dir", "build/counted_byte_section_concatenator_3x1024"))
}

object EmitCountedByteSectionSplitter3x1024 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new CountedByteSectionSplitter(3, 1024),
    Array("--target-dir", "build/counted_byte_section_splitter_3x1024"))
}
