/*
 * ReMoZ | adapters | DenseSideAddressedSymbolReplay
 *
 * - Inputs: descriptor (DenseSideFrameMetadata), denseIn (DenseSideDenseBeat).
 * - Outputs: denseRead (UInt), out (EntropySymbolBeat), error (StreamStatus), busy
 *   (Bool).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Replays the dense lane of a retained dense/optional-side frame as entropy
  * symbols using one addressed read at a time.
  *
  * This compressor-independent bridge makes a canonical dense/side store
  * reusable by histogram and prefix-coding stages. It checks frame markers,
  * total side cardinality, and (when configured) the exact relation between a
  * dense sentinel and `needsSide`. A malformed late response cannot retract
  * earlier output transfers, but it is consumed atomically and terminates the
  * transaction with a registered error pulse.
  */
class DenseSideAddressedSymbolReplay(
    val symbolBits: Int,
    val sideBits: Int,
    val maxFrameItems: Int,
    val maxSideItems: Int,
    val frameIdBits: Int = 16,
    val metadataBits: Int = 1,
    val sideSentinel: Option[BigInt] = None
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(sideBits >= 1 && sideBits <= Int.MaxValue - 1)
  require(maxFrameItems >= 2 && maxFrameItems <= Int.MaxValue - 1)
  require(maxSideItems >= 1 && maxSideItems <= maxFrameItems)
  require(frameIdBits >= 1)
  require(metadataBits >= 1)
  sideSentinel.foreach { sentinel =>
    require(sentinel >= 0 && sentinel.bitLength <= symbolBits)
  }

  private val AddressBits = log2Ceil(maxFrameItems)
  private val SideCountBits = log2Ceil(maxSideItems + 1)
  private val ObservedSideCountBits = log2Ceil(maxFrameItems + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameItems, maxSideItems, frameIdBits, metadataBits)))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(symbolBits)))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val sIdle :: sIssue :: sWait :: Nil = Enum(3)
  private val stateReg = RegInit(sIdle)
  private val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameItems, maxSideItems, frameIdBits, metadataBits))
  private val addressReg = RegInit(0.U(AddressBits.W))
  private val observedSideCountReg =
    RegInit(0.U(ObservedSideCountBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  private val descriptorInvalid =
    io.descriptor.bits.denseCount === 0.U ||
      io.descriptor.bits.denseCount > maxFrameItems.U ||
      io.descriptor.bits.sideCount > maxSideItems.U ||
      io.descriptor.bits.sideCount > io.descriptor.bits.denseCount
  private val expectedStart = addressReg === 0.U
  private val expectedEnd =
    addressReg +& 1.U === descriptorReg.denseCount
  private val sideCountNext =
    observedSideCountReg + io.denseIn.bits.needsSide.asUInt
  private val sentinelMismatch = sideSentinel.map { sentinel =>
    io.denseIn.bits.needsSide =/= (io.denseIn.bits.data === sentinel.U)
  }.getOrElse(false.B)
  private val responseInvalid =
    io.denseIn.bits.frameStart =/= expectedStart ||
      io.denseIn.bits.frameEnd =/= expectedEnd ||
      sentinelMismatch ||
      (expectedEnd &&
        sideCountNext =/= descriptorReg.sideCount.pad(ObservedSideCountBits))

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
    io.out.ready)
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= sIdle
  errorValidReg := false.B

  when(io.descriptor.fire) {
    when(descriptorInvalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      descriptorReg := io.descriptor.bits
      addressReg := 0.U
      observedSideCountReg := 0.U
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
      observedSideCountReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      observedSideCountReg := sideCountNext
      when(expectedEnd) {
        stateReg := sIdle
        addressReg := 0.U
        observedSideCountReg := 0.U
      }.otherwise {
        addressReg := addressReg + 1.U
        stateReg := sIssue
      }
    }
  }
}

/** HPEZ-sized UInt16 dense/side replay characterization target. */
object EmitDenseSideAddressedSymbolReplayUInt16x256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DenseSideAddressedSymbolReplay(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 256,
      maxSideItems = 256,
      frameIdBits = 16,
      metadataBits = 256,
      sideSentinel = Some(0)),
    Array(
      "--target-dir",
      "build/dense_side_addressed_symbol_replay_u16x256"))
}
