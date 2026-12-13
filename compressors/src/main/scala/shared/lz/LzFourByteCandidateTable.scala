/*
 * ReMoZ | shared / lz | LzFourByteCandidateTable
 *
 * - Inputs: cfg (LzCandidateConfig), in (LzWindow).
 * - Outputs: out (LzMatchCandidate), error (StreamStatus).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * One-entry-per-hash candidate table with exact four-byte collision validation.
  *
  * The hash is only a search heuristic and therefore format-neutral. Each input
  * window replaces its table entry after observing the prior word/position.
  * Frame configuration clears validity so history never leaks across frames.
  */
class LzFourByteCandidateTable(
    val tableEntries: Int = 256,
    val hashConstant: BigInt = BigInt("9e3779b1", 16)
) extends Module {
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(hashConstant >= 0 && hashConstant < (BigInt(1) << 32))

  private val hashBits = log2Ceil(tableEntries)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new LzCandidateConfig))
    val in    = Flipped(Decoupled(new LzWindow))
    val out   = Decoupled(new LzMatchCandidate)
    val error = Valid(StreamStatus())
  })

  val validTable = RegInit(VecInit(Seq.fill(tableEntries)(false.B)))
  val wordTable = Reg(Vec(tableEntries, UInt(32.W)))
  val positionTable = Reg(Vec(tableEntries, UInt(32.W)))
  val activeReg = RegInit(false.B)
  val seenWindowReg = RegInit(false.B)
  val lastPositionReg = RegInit(0.U(32.W))
  val frameIdReg = RegInit(0.U(16.W))
  val maxOffsetReg = RegInit(0.U(32.W))
  val outReg = Reg(new LzMatchCandidate)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val product = io.in.bits.word * hashConstant.U(32.W)
  val mixed = product(31, 0)
  val hash = mixed(31, 32 - hashBits)
  val priorValid = validTable(hash)
  val priorWord = wordTable(hash)
  val priorPosition = positionTable(hash)
  val distance = io.in.bits.position - priorPosition

  io.cfg.ready := !activeReg && !outValidReg
  io.in.ready := activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    for (index <- 0 until tableEntries) {
      validTable(index) := false.B
    }
    frameIdReg := io.cfg.bits.frameId
    maxOffsetReg := io.cfg.bits.maxOffset
    seenWindowReg := false.B
    lastPositionReg := 0.U
    when(io.cfg.bits.maxOffset === 0.U) {
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val protocolInvalid = io.in.bits.frameStart =/= !seenWindowReg ||
      (seenWindowReg && io.in.bits.position <= lastPositionReg)

    when(protocolInvalid) {
      activeReg := false.B
      seenWindowReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      outReg.frameId := frameIdReg
      outReg.word := io.in.bits.word
      outReg.position := io.in.bits.position
      // Empty table entries have deterministic zero metadata, not stale RAM bits.
      outReg.candidatePosition := Mux(priorValid, priorPosition, 0.U)
      outReg.offset := Mux(priorValid, distance, 0.U)
      outReg.matched := priorValid && priorPosition < io.in.bits.position &&
        distance <= maxOffsetReg && priorWord === io.in.bits.word
      outReg.frameStart := io.in.bits.frameStart
      outReg.frameEnd := io.in.bits.frameEnd
      outValidReg := true.B

      validTable(hash) := true.B
      wordTable(hash) := io.in.bits.word
      positionTable(hash) := io.in.bits.position
      seenWindowReg := true.B
      lastPositionReg := io.in.bits.position
      when(io.in.bits.frameEnd) {
        activeReg := false.B
        seenWindowReg := false.B
      }
    }
  }
}

/**
  * Elaborates either candidate-table implementation behind one stable contract.
  *
  * The register table remains the low-latency reference. The block-RAM table
  * adds synchronous lookup/update scheduling and scalable epoch-tagged storage.
  * Selection is an elaboration-time physical choice and never changes match
  * semantics, framing, status behavior, or the public LZ record types.
  */
class LzFourByteCandidateTableSelectable(
    val tableEntries: Int = 256,
    val useBlockRam: Boolean = false,
    val useRegisteredHashAddress: Boolean = true,
    val useResponseCaptureOverlap: Boolean = true,
    val pipelineLookup: Boolean = false
) extends Module {
  def this(n:Int,ram:Boolean,hash:Boolean,overlap:Boolean)=this(n,ram,hash,overlap,false)
  require(!pipelineLookup || (useBlockRam && useRegisteredHashAddress && useResponseCaptureOverlap))
  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new LzCandidateConfig))
    val in    = Flipped(Decoupled(new LzWindow))
    val out   = Decoupled(new LzMatchCandidate)
    val error = Valid(StreamStatus())
  })

  if (pipelineLookup) {
    val implementation=Module(new LzPipelinedCandidateTable(tableEntries))
    implementation.io.cfg <> io.cfg;implementation.io.in <> io.in
    io.out <> implementation.io.out;io.error := implementation.io.error
  } else if (useBlockRam) {
    val implementation =
      Module(new LzFourByteCandidateTableBlockRam(
        tableEntries = tableEntries,
        useRegisteredHashAddress = useRegisteredHashAddress,
        useResponseCaptureOverlap = useResponseCaptureOverlap))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.error := implementation.io.error
  } else {
    val implementation = Module(new LzFourByteCandidateTable(tableEntries))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.error := implementation.io.error
  }
}

object EmitLzFourByteCandidateTable extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzFourByteCandidateTable(256),
    Array("--target-dir", "build/lz_four_byte_candidate_table")
  )
}
