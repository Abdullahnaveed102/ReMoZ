/*
 * ReMoZ | zfp | ZfpInt32FileWriter
 *
 * - Inputs: cfg (ZfpInt32EmbeddedStreamConfig), in (ZfpInt32EmbeddedBlock).
 * - Outputs: out (LsbBitWord), error (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.protocol._

/**
  * Writes a complete zfp reversible 1D int32 bitstream at the 64-bit boundary.
  *
  * The exact 96-bit header and every variable embedded record share one
  * reservoir, so the first record begins at bit 32 of physical word one. The
  * module checks count-derived tags before accepting records and emits a final
  * partial logical word whose byte adapter later materializes zero padding.
  */
class ZfpInt32FileWriter extends Module {
  import ZfpInt32EmbeddedFormat._
  import ZfpInt32FileFormat.MaxHardwareItems

  private val MaxFieldBits = MaxPayloadBits + 5

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new ZfpInt32EmbeddedStreamConfig))
    val in    = Flipped(Decoupled(new ZfpInt32EmbeddedBlock))
    val out   = Decoupled(new LsbBitWord(64))
    val error = Valid(StreamStatus())
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val header = withReset(childReset) {
    Module(new ZfpHeaderSerializer)
  }
  private val record = withReset(childReset) {
    Module(new ZfpEmbeddedRecordSerializer)
  }
  private val reservoir = withReset(childReset) {
    Module(new LsbBitReservoirWriter(MaxFieldBits, 64))
  }

  val activeReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val finalInputSeenReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val remainingItemsReg = RegInit(0.U(64.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val localErrorValidReg = RegInit(false.B)
  val localErrorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val configSupported = io.cfg.bits.sourceItemCount =/= 0.U &&
    io.cfg.bits.sourceItemCount <= MaxHardwareItems.U

  header.io.in.valid := io.cfg.valid && !activeReg && configSupported
  header.io.in.bits := io.cfg.bits
  io.cfg.ready := !activeReg &&
    Mux(configSupported, header.io.in.ready, true.B)

  val expectedItemCount = Mux(
    remainingItemsReg >= 4.U,
    4.U(32.W),
    remainingItemsReg(31, 0)
  )
  val expectedLastBlock = remainingItemsReg <= 4.U
  val recordValid =
    io.in.bits.tag.frameId === frameIdReg &&
    io.in.bits.tag.blockIndex === blockIndexReg &&
    io.in.bits.tag.itemCount === expectedItemCount &&
    io.in.bits.tag.lastBlock === expectedLastBlock

  record.io.in.valid := activeReg && !headerPhaseReg &&
    !finalInputSeenReg && io.in.valid && recordValid
  record.io.in.bits := io.in.bits
  io.in.ready := activeReg && !headerPhaseReg && !finalInputSeenReg &&
    Mux(recordValid, record.io.in.ready, true.B)

  reservoir.io.in.valid := Mux(
    headerPhaseReg,
    header.io.out.valid,
    record.io.out.valid
  )
  reservoir.io.in.bits.data := Mux(
    headerPhaseReg,
    header.io.out.bits.data,
    record.io.out.bits.data
  )
  reservoir.io.in.bits.bitCount := Mux(
    headerPhaseReg,
    header.io.out.bits.bitCount,
    record.io.out.bits.bitCount
  )
  reservoir.io.in.bits.frameStart := headerPhaseReg
  reservoir.io.in.bits.frameEnd :=
    !headerPhaseReg && record.io.out.bits.frameEnd
  header.io.out.ready := headerPhaseReg && reservoir.io.in.ready
  record.io.out.ready := activeReg && !headerPhaseReg &&
    reservoir.io.in.ready
  io.out <> reservoir.io.out

  io.error.valid := localErrorValidReg || header.io.error.valid
  io.error.bits := Mux(
    localErrorValidReg,
    localErrorStatusReg,
    header.io.error.bits
  )
  localErrorValidReg := false.B

  when(io.cfg.fire) {
    when(configSupported) {
      activeReg := true.B
      headerPhaseReg := true.B
      finalInputSeenReg := false.B
      frameIdReg := io.cfg.bits.frameId
      remainingItemsReg := io.cfg.bits.sourceItemCount
      blockIndexReg := 0.U
    }.otherwise {
      activeReg := false.B
      headerPhaseReg := false.B
      finalInputSeenReg := false.B
      remainingItemsReg := 0.U
      blockIndexReg := 0.U
      localErrorStatusReg := StreamStatus.UnsupportedConfig
      localErrorValidReg := true.B
    }
  }

  when(header.io.out.fire) {
    headerPhaseReg := false.B
  }

  when(io.in.fire) {
    when(!recordValid) {
      pipelineResetReg := true.B
      activeReg := false.B
      headerPhaseReg := false.B
      finalInputSeenReg := false.B
      remainingItemsReg := 0.U
      blockIndexReg := 0.U
      localErrorStatusReg := StreamStatus.ProtocolViolation
      localErrorValidReg := true.B
    }.otherwise {
      remainingItemsReg := remainingItemsReg - expectedItemCount
      when(expectedLastBlock) {
        finalInputSeenReg := true.B
      }.otherwise {
        blockIndexReg := blockIndexReg + 1.U
      }
    }
  }

  when(io.out.fire && io.out.bits.frameEnd) {
    activeReg := false.B
    headerPhaseReg := false.B
    finalInputSeenReg := false.B
    remainingItemsReg := 0.U
    blockIndexReg := 0.U
  }

  when(header.io.error.valid) {
    pipelineResetReg := true.B
    activeReg := false.B
    headerPhaseReg := false.B
    finalInputSeenReg := false.B
    remainingItemsReg := 0.U
    blockIndexReg := 0.U
  }
}

object EmitZfpInt32FileWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpInt32FileWriter,
    Array("--target-dir", "build/zfp_int32_file_writer")
  )
}
