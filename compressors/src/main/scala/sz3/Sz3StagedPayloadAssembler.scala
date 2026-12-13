/*
 * ReMoZ | sz3 | Sz3StagedPayloadAssembler
 *
 * - Inputs: cfg (Sz3StagedPayloadDescriptor), unpredictable (ByteBeat), tree (ByteBeat),
 *   entropy (ByteBeat).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Assembles the project-local pre-Zstd SZ3 staged payload byte-for-byte.
  *
  * Fixed fields use the native little-endian layout of the reference program.
  * Variable sections are consumed in reference order: unpredictable int32
  * bytes, serialized Huffman tree, and MSB-packed entropy bytes. Tree length is
  * an internal scheduling contract; the external tree remains self-describing.
  */
class Sz3StagedPayloadAssembler(
    val maxSamples: Int,
    val maxTreeBytes: Int,
    val maxEntropyBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(maxSamples >= 1)
  require(maxTreeBytes >= 1)
  require(maxEntropyBytes >= 1)

  private val PrefixBytes = 65
  private val TrailerBytes = 16
  private val maxSectionBytes =
    math.max(PrefixBytes,
      math.max(4 * maxSamples, math.max(maxTreeBytes, maxEntropyBytes)))
  private val sectionCountBits =
    math.max(1, log2Ceil(maxSectionBytes + 1))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3StagedPayloadDescriptor(
      maxSamples,
      maxTreeBytes,
      maxEntropyBytes,
      frameIdBits
    )))
    val unpredictable = Flipped(Decoupled(new ByteBeat(1)))
    val tree = Flipped(Decoupled(new ByteBeat(1)))
    val entropy = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sPrefix :: sUnpredictable :: sTree :: sTrailer :: sEntropy :: Nil = Enum(6)
  val stateReg = RegInit(sIdle)
  val cfgReg = Reg(new Sz3StagedPayloadDescriptor(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    frameIdBits
  ))
  val indexReg = RegInit(0.U(sectionCountBits.W))
  val errorValidReg = RegInit(false.B)

  val cfgInvalid =
    io.cfg.bits.sampleCount === 0.U ||
      io.cfg.bits.sampleCount > maxSamples.U ||
      io.cfg.bits.blockSize === 0.U ||
      io.cfg.bits.unpredictableCount > io.cfg.bits.sampleCount ||
      io.cfg.bits.treeByteCount === 0.U ||
      io.cfg.bits.treeByteCount > maxTreeBytes.U ||
      io.cfg.bits.entropyByteCount === 0.U ||
      io.cfg.bits.entropyByteCount > maxEntropyBytes.U

  val unpredictableBytes =
    cfgReg.unpredictableCount << 2
  val prefixByte = WireDefault(0.U(8.W))
  when(indexReg < 8.U) {
    prefixByte := (cfgReg.sampleCount.pad(64) >> (indexReg << 3))(7, 0)
  }.elsewhen(indexReg < 12.U) {
    prefixByte :=
      (cfgReg.blockSize >> ((indexReg - 8.U) << 3))(7, 0)
  }.elsewhen(indexReg < 16.U) {
    prefixByte :=
      (cfgReg.interpolationId >> ((indexReg - 12.U) << 3))(7, 0)
  }.elsewhen(indexReg < 20.U) {
    prefixByte :=
      (cfgReg.traversalDirection >> ((indexReg - 16.U) << 3))(7, 0)
  }.elsewhen(indexReg < 28.U) {
    prefixByte :=
      (cfgReg.anchorStride >> ((indexReg - 20.U) << 3))(7, 0)
  }.elsewhen(indexReg < 36.U) {
    prefixByte :=
      (cfgReg.ebAlphaBits >> ((indexReg - 28.U) << 3))(7, 0)
  }.elsewhen(indexReg < 44.U) {
    prefixByte :=
      (cfgReg.ebBetaBits >> ((indexReg - 36.U) << 3))(7, 0)
  }.elsewhen(indexReg === 44.U) {
    prefixByte := 2.U // local LinearQuantizer UID: 0b10
  }.elsewhen(indexReg < 53.U) {
    prefixByte :=
      (cfgReg.errorBoundBits >> ((indexReg - 45.U) << 3))(7, 0)
  }.elsewhen(indexReg < 57.U) {
    prefixByte :=
      (cfgReg.quantizerRadius >> ((indexReg - 53.U) << 3))(7, 0)
  }.otherwise {
    prefixByte :=
      (cfgReg.unpredictableCount.pad(64) >> ((indexReg - 57.U) << 3))(7, 0)
  }

  val trailerByte = WireDefault(0.U(8.W))
  when(indexReg < 8.U) {
    trailerByte := (cfgReg.sampleCount.pad(64) >> (indexReg << 3))(7, 0)
  }.otherwise {
    trailerByte :=
      (cfgReg.entropyByteCount.pad(64) >> ((indexReg - 8.U) << 3))(7, 0)
  }

  def markerMismatch(input: DecoupledIO[ByteBeat], length: UInt): Bool =
    input.bits.nBytes =/= 1.U ||
      input.bits.frameStart =/= (indexReg === 0.U) ||
      input.bits.frameEnd =/= (indexReg + 1.U === length)

  val selectedInputValid = WireDefault(false.B)
  val selectedInputByte = WireDefault(0.U(8.W))
  val selectedMalformed = WireDefault(false.B)
  val selectedLength = WireDefault(0.U(sectionCountBits.W))

  io.unpredictable.ready := false.B
  io.tree.ready := false.B
  io.entropy.ready := false.B

  when(stateReg === sUnpredictable) {
    selectedInputValid := io.unpredictable.valid
    selectedInputByte := io.unpredictable.bits.data
    selectedLength := unpredictableBytes
    selectedMalformed :=
      markerMismatch(io.unpredictable, unpredictableBytes)
    io.unpredictable.ready :=
      Mux(selectedMalformed, true.B, io.out.ready)
  }.elsewhen(stateReg === sTree) {
    selectedInputValid := io.tree.valid
    selectedInputByte := io.tree.bits.data
    selectedLength := cfgReg.treeByteCount
    selectedMalformed :=
      markerMismatch(io.tree, cfgReg.treeByteCount)
    io.tree.ready := Mux(selectedMalformed, true.B, io.out.ready)
  }.elsewhen(stateReg === sEntropy) {
    selectedInputValid := io.entropy.valid
    selectedInputByte := io.entropy.bits.data
    selectedLength := cfgReg.entropyByteCount
    selectedMalformed :=
      markerMismatch(io.entropy, cfgReg.entropyByteCount)
    io.entropy.ready := Mux(selectedMalformed, true.B, io.out.ready)
  }

  io.cfg.ready := stateReg === sIdle
  io.out.valid :=
    stateReg === sPrefix ||
      stateReg === sTrailer ||
      (selectedInputValid && !selectedMalformed)
  io.out.bits.data := Mux(
    stateReg === sPrefix,
    prefixByte,
    Mux(stateReg === sTrailer, trailerByte, selectedInputByte)
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sPrefix && indexReg === 0.U
  io.out.bits.frameEnd :=
    stateReg === sEntropy &&
      indexReg + 1.U === cfgReg.entropyByteCount
  io.error.valid :=
    errorValidReg ||
      (selectedInputValid && selectedMalformed)
  io.error.bits := Mux(
    errorValidReg,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorValidReg := true.B
    }.otherwise {
      cfgReg := io.cfg.bits
      indexReg := 0.U
      stateReg := sPrefix
    }
  }

  when(selectedInputValid && selectedMalformed) {
    stateReg := sIdle
    indexReg := 0.U
  }

  when(io.out.fire) {
    when(stateReg === sPrefix) {
      when(indexReg === (PrefixBytes - 1).U) {
        indexReg := 0.U
        stateReg := Mux(
          cfgReg.unpredictableCount === 0.U,
          sTree,
          sUnpredictable
        )
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sUnpredictable) {
      when(indexReg + 1.U === unpredictableBytes) {
        indexReg := 0.U
        stateReg := sTree
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sTree) {
      when(indexReg + 1.U === cfgReg.treeByteCount) {
        indexReg := 0.U
        stateReg := sTrailer
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sTrailer) {
      when(indexReg === (TrailerBytes - 1).U) {
        indexReg := 0.U
        stateReg := sEntropy
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sEntropy) {
      when(indexReg + 1.U === cfgReg.entropyByteCount) {
        indexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitSz3StagedPayloadAssembler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedPayloadAssembler(64, 512, 512),
    Array("--target-dir", "build/sz3_staged_payload_assembler")
  )
}
