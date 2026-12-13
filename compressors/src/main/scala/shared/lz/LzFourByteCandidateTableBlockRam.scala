/*
 * ReMoZ | shared / lz | LzFourByteCandidateTableBlockRam
 *
 * - Inputs: cfg (LzCandidateConfig), in (LzWindow).
 * - Outputs: out (LzMatchCandidate), error (StreamStatus).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Block-RAM physical implementation of the format-neutral four-byte LZ table.
  *
  * Each entry contains an epoch tag, the exact source word, and its position.
  * Epoch tags isolate frames without clearing the complete memory on every
  * configuration. A one-time power-up scrub makes the first epoch deterministic;
  * the table is scrubbed again only when the finite epoch counter wraps.
  *
  * Synchronous lookup adds one internal memory cycle. The registered-hash
  * recipe cuts the multiplier-to-BRAM path and overlaps response consumption
  * with the next capture for II=3. The direct-hash recipe has the same II but
  * exposes that physical path. Both retain the contract and match policy of
  * [[LzFourByteCandidateTable]].
  */
class LzFourByteCandidateTableBlockRam(
    val tableEntries: Int = 4096,
    val hashConstant: BigInt = BigInt("9e3779b1", 16),
    val epochBits: Int = 16,
    val useRegisteredHashAddress: Boolean = true,
    val useResponseCaptureOverlap: Boolean = true
) extends Module {
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(hashConstant >= 0 && hashConstant < (BigInt(1) << 32))
  require(epochBits >= 2)

  private val hashBits = log2Ceil(tableEntries)
  private val entryBits = epochBits + 64
  private val lastAddress = (tableEntries - 1).U(hashBits.W)
  private val lastEpoch = ((BigInt(1) << epochBits) - 1).U(epochBits.W)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new LzCandidateConfig))
    val in    = Flipped(Decoupled(new LzWindow))
    val out   = Decoupled(new LzMatchCandidate)
    val error = Valid(StreamStatus())
  })

  val sInitialScrub :: sIdle :: sActive :: sHash :: sLookup :: sRespond :: sWrapScrub :: Nil = Enum(7)
  val stateReg = RegInit(sInitialScrub)

  val memory = Module(new ExplicitBlockRam1R1W(tableEntries, entryBits))
  val scrubAddressReg = RegInit(0.U(hashBits.W))
  val epochReg = RegInit(0.U(epochBits.W))
  val frameIdReg = RegInit(0.U(16.W))
  val maxOffsetReg = RegInit(0.U(32.W))
  val seenWindowReg = RegInit(false.B)
  val lastPositionReg = RegInit(0.U(32.W))

  // A wrapping configuration is retained while RAM is scrubbed serially.
  val pendingFrameIdReg = Reg(UInt(16.W))
  val pendingMaxOffsetReg = Reg(UInt(32.W))

  val requestWordReg = Reg(UInt(32.W))
  val requestPositionReg = Reg(UInt(32.W))
  val requestHashReg = Reg(UInt(hashBits.W))
  val requestFrameStartReg = Reg(Bool())
  val requestFrameEndReg = Reg(Bool())

  val outReg = Reg(new LzMatchCandidate)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val product = io.in.bits.word * hashConstant.U(32.W)
  val mixed = product(31, 0)
  val inputHash = mixed(31, 32 - hashBits)

  val inputProtocolInvalid =
    io.in.bits.frameStart =/= !seenWindowReg ||
    (seenWindowReg && io.in.bits.position <= lastPositionReg)

  val canChainRegisteredRequest = useRegisteredHashAddress.B && useResponseCaptureOverlap.B &&
    stateReg === sRespond && outValidReg && io.out.ready &&
    !requestFrameEndReg

  memory.io.clock := clock
  memory.io.readEnable := false.B
  // Keep inactive BRAM address pins on the registered request. Driving them
  // from inputHash created a false physical multiplier-to-BRAM-address path
  // even though readEnable was low outside sHash.
  memory.io.readAddress := requestHashReg
  memory.io.writeEnable := false.B
  memory.io.writeAddress := 0.U
  memory.io.writeData := 0.U

  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.in.ready := (stateReg === sActive && !outValidReg) ||
    canChainRegisteredRequest
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(stateReg === sInitialScrub || stateReg === sWrapScrub) {
    memory.io.writeEnable := true.B
    memory.io.writeAddress := scrubAddressReg
    memory.io.writeData := 0.U
    when(scrubAddressReg === lastAddress) {
      scrubAddressReg := 0.U
      when(stateReg === sInitialScrub) {
        stateReg := sIdle
      }.otherwise {
        epochReg := 1.U
        frameIdReg := pendingFrameIdReg
        maxOffsetReg := pendingMaxOffsetReg
        seenWindowReg := false.B
        lastPositionReg := 0.U
        stateReg := sActive
      }
    }.otherwise {
      scrubAddressReg := scrubAddressReg + 1.U
    }
  }

  when(io.cfg.fire) {
    when(io.cfg.bits.maxOffset === 0.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.elsewhen(epochReg === lastEpoch) {
      pendingFrameIdReg := io.cfg.bits.frameId
      pendingMaxOffsetReg := io.cfg.bits.maxOffset
      scrubAddressReg := 0.U
      stateReg := sWrapScrub
    }.otherwise {
      epochReg := epochReg + 1.U
      frameIdReg := io.cfg.bits.frameId
      maxOffsetReg := io.cfg.bits.maxOffset
      seenWindowReg := false.B
      lastPositionReg := 0.U
      stateReg := sActive
    }
  }

  when(io.in.fire) {
    when(inputProtocolInvalid) {
      seenWindowReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
      stateReg := sIdle
    }.otherwise {
      requestWordReg := io.in.bits.word
      requestPositionReg := io.in.bits.position
      requestHashReg := inputHash
      requestFrameStartReg := io.in.bits.frameStart
      requestFrameEndReg := io.in.bits.frameEnd
      seenWindowReg := true.B
      lastPositionReg := io.in.bits.position
      if (useRegisteredHashAddress) {
        stateReg := sHash
      } else {
        // The direct recipe overlaps input capture with the synchronous RAM
        // request. It saves one cycle per candidate but deliberately exposes
        // the live hash-to-address path for physical throughput comparison.
        memory.io.readEnable := true.B
        memory.io.readAddress := inputHash
        stateReg := sLookup
      }
    }
  }

  when(stateReg === sHash) {
    memory.io.readEnable := true.B
    memory.io.readAddress := requestHashReg
    stateReg := sLookup
  }

  when(stateReg === sLookup) {
    val priorPosition = memory.io.readData(31, 0)
    val priorWord = memory.io.readData(63, 32)
    val priorEpoch = memory.io.readData(entryBits - 1, 64)
    val priorValid = priorEpoch === epochReg
    val distance = requestPositionReg - priorPosition

    outReg.frameId := frameIdReg
    outReg.word := requestWordReg
    outReg.position := requestPositionReg
    outReg.candidatePosition := Mux(priorValid, priorPosition, 0.U)
    outReg.offset := Mux(priorValid, distance, 0.U)
    outReg.matched := priorValid && priorPosition < requestPositionReg &&
      distance <= maxOffsetReg && priorWord === requestWordReg
    outReg.frameStart := requestFrameStartReg
    outReg.frameEnd := requestFrameEndReg
    outValidReg := true.B

    memory.io.writeEnable := true.B
    memory.io.writeAddress := requestHashReg
    memory.io.writeData := Cat(epochReg, requestWordReg, requestPositionReg)
    stateReg := sRespond
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(requestFrameEndReg) {
      seenWindowReg := false.B
      stateReg := sIdle
    }.elsewhen(io.in.fire) {
      when(inputProtocolInvalid) {
        stateReg := sIdle
      }.otherwise {
        // The next registered hash is ready for the following RAM issue cycle.
        stateReg := sHash
      }
    }.otherwise {
      stateReg := sActive
    }
  }
}

/** Emits the scalable 4,096-entry candidate-table implementation. */
object EmitLzFourByteCandidateTableBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzFourByteCandidateTableBlockRam(4096),
    Array("--target-dir", "build/lz_four_byte_candidate_table_block_ram_4096")
  )
}

/** Emits the historical direct-hash II=3 candidate-table recipe. */
object EmitLzFourByteCandidateTableBlockRam4096Ii3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzFourByteCandidateTableBlockRam(
      tableEntries = 4096,
      useRegisteredHashAddress = false),
    Array("--target-dir",
      "build/lz_four_byte_candidate_table_block_ram_4096_ii3")
  )
}

/** Emits an LZ4-scale 65,536-entry candidate-table implementation. */
object EmitLzFourByteCandidateTableBlockRam65536 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzFourByteCandidateTableBlockRam(65536),
    Array("--target-dir", "build/lz_four_byte_candidate_table_block_ram_65536")
  )
}
