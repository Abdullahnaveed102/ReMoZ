/*
 * ReMoZ | peh | PredictiveEscapeMappedSymbolReplayAddressed
 *
 * - Inputs: descriptor (DenseSideFrameMetadata), denseIn (DenseSideDenseBeat).
 * - Outputs: denseRead (UInt), out (EntropySymbolBeat), error (StreamStatus), busy
 *   (Bool).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Replays retained PEH1 dense codes as an entropy-symbol frame.
  *
  * The client issues one addressed read at a time, checks the zero escape
  * sentinel and exact frame markers, and forwards only the seven-bit symbol.
  * Side values remain in the same store for the later payload section.
  */
class PredictiveEscapeMappedSymbolReplayAddressed(
    val maxFrameSamples: Int = 4096,
    val metadataBits: Int = 32
) extends Module {
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(metadataBits >= 1)

  private val AddressBits = log2Ceil(maxFrameSamples)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, metadataBits
    )))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(7)))
    val out = Decoupled(new EntropySymbolBeat(7))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val sIdle :: sIssue :: sWait :: Nil = Enum(3)
  private val stateReg = RegInit(sIdle)
  private val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, maxFrameSamples, 16, metadataBits
  ))
  private val addressReg = RegInit(0.U(AddressBits.W))
  private val errorValidReg = RegInit(false.B)

  private val descriptorInvalid =
    io.descriptor.bits.denseCount === 0.U ||
      io.descriptor.bits.denseCount > maxFrameSamples.U ||
      io.descriptor.bits.sideCount > io.descriptor.bits.denseCount
  private val expectedStart = addressReg === 0.U
  private val expectedEnd =
    addressReg +& 1.U === descriptorReg.denseCount
  private val responseInvalid =
    io.denseIn.bits.needsSide =/= (io.denseIn.bits.data === 0.U) ||
      io.denseIn.bits.frameStart =/= expectedStart ||
      io.denseIn.bits.frameEnd =/= expectedEnd

  io.descriptor.ready := stateReg === sIdle
  io.denseRead.valid := stateReg === sIssue
  io.denseRead.bits := addressReg
  io.out.valid := stateReg === sWait && io.denseIn.valid && !responseInvalid
  io.out.bits.symbol := io.denseIn.bits.data
  io.out.bits.frameStart := expectedStart
  io.out.bits.frameEnd := expectedEnd
  io.denseIn.ready := stateReg === sWait && Mux(
    io.denseIn.valid && responseInvalid,
    true.B,
    io.out.ready
  )
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  when(io.descriptor.fire) {
    when(descriptorInvalid) {
      errorValidReg := true.B
    }.otherwise {
      descriptorReg := io.descriptor.bits
      addressReg := 0.U
      stateReg := sIssue
    }
  }
  when(io.denseRead.fire) {
    stateReg := sWait
  }
  when(io.denseIn.fire) {
    when(responseInvalid) {
      stateReg := sIdle
      addressReg := 0.U
      errorValidReg := true.B
    }.elsewhen(expectedEnd) {
      stateReg := sIdle
      addressReg := 0.U
    }.otherwise {
      addressReg := addressReg + 1.U
      stateReg := sIssue
    }
  }
}

object EmitPredictiveEscapeMappedSymbolReplayAddressed4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeMappedSymbolReplayAddressed(
      maxFrameSamples = 4096,
      metadataBits = PredictiveEscapeStorage.metadataBits(4096)
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_mapped_symbol_replay_addressed_4096"
    )
  )
}
