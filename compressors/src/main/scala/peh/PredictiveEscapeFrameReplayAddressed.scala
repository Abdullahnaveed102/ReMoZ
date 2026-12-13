/*
 * ReMoZ | peh | PredictiveEscapeFrameReplayAddressed
 *
 * - Inputs: descriptor (DenseSideFrameMetadata), denseIn (DenseSideDenseBeat), sideIn
 *   (DenseSideValue).
 * - Outputs: denseRead, sideRead, release, config, out, error.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Replays one PEH1 dense/side frame from an addressed store.
  *
  * The descriptor is converted into the narrow prediction configuration before
  * any atom is exposed. Dense and optional side entries are then fetched one
  * address at a time and joined atomically. This is the production-depth
  * inverse counterpart of [[PredictiveEscapeFrameReader]]: it has the same
  * semantic output but never accepts or retains a frame-wide `Vec` record.
  * The matching frame id is released only after the final atom is consumed.
  */
class PredictiveEscapeFrameReplayAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, MetadataBits)))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(7)))
    val sideRead = Decoupled(UInt(AddressBits.W))
    val sideIn = Flipped(Decoupled(new DenseSideValue(sampleBits)))
    val release = Decoupled(UInt(16.W))

    val config = Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits))
    val out = Decoupled(new DenseSideAtom(7, sampleBits))
    val error = Valid(StreamStatus())
  })

  val Seq(
    sIdle,
    sConfig,
    sDenseRequest,
    sDenseResponse,
    sSideRequest,
    sSideResponse,
    sOutput,
    sRelease
  ) = Enum(8)
  val stateReg = RegInit(sIdle)

  val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, maxFrameSamples, 16, MetadataBits))
  val denseReg = Reg(new DenseSideDenseBeat(7))
  val sideReg = RegInit(0.U(sampleBits.W))
  val denseIndexReg = RegInit(0.U(CountBits.W))
  val sideIndexReg = RegInit(0.U(CountBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private val incomingErrorBound = io.descriptor.bits.metadata(31, 0)
  private val incomingRestartInterval =
    io.descriptor.bits.metadata(MetadataBits - 1, 32)
  private val descriptorMalformed =
    io.descriptor.bits.denseCount === 0.U ||
      io.descriptor.bits.denseCount > maxFrameSamples.U ||
      io.descriptor.bits.sideCount > io.descriptor.bits.denseCount ||
      incomingErrorBound === 0.U ||
      incomingErrorBound > MaxError.U(32.W) ||
      incomingRestartInterval === 0.U ||
      incomingRestartInterval > io.descriptor.bits.denseCount

  io.descriptor.ready := stateReg === sIdle

  io.config.valid := stateReg === sConfig
  io.config.bits.frameId := descriptorReg.frameId
  io.config.bits.sampleCount := descriptorReg.denseCount
  io.config.bits.errorBound := descriptorReg.metadata(31, 0)
  io.config.bits.restartInterval :=
    descriptorReg.metadata(MetadataBits - 1, 32)

  io.denseRead.valid := stateReg === sDenseRequest
  io.denseRead.bits := denseIndexReg(AddressBits - 1, 0)
  io.denseIn.ready := stateReg === sDenseResponse
  io.sideRead.valid := stateReg === sSideRequest
  io.sideRead.bits := sideIndexReg(AddressBits - 1, 0)
  io.sideIn.ready := stateReg === sSideResponse

  io.out.valid := stateReg === sOutput
  io.out.bits.denseData := denseReg.data
  io.out.bits.needsSide := denseReg.needsSide
  io.out.bits.sideData := Mux(denseReg.needsSide, sideReg, 0.U)
  io.out.bits.frameStart := denseReg.frameStart
  io.out.bits.frameEnd := denseReg.frameEnd

  io.release.valid := stateReg === sRelease
  io.release.bits := descriptorReg.frameId

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    denseIndexReg := 0.U
    sideIndexReg := 0.U
    sideReg := 0.U
    when(descriptorMalformed) {
      // A store-produced descriptor cannot take this path, but keeping the
      // boundary defensive makes the client independently reusable.
      stateReg := sRelease
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      stateReg := sConfig
    }
  }

  when(io.config.fire) {
    stateReg := sDenseRequest
  }

  when(io.denseRead.fire) {
    stateReg := sDenseResponse
  }

  when(io.denseIn.fire) {
    val expectedStart = denseIndexReg === 0.U
    val expectedEnd = denseIndexReg + 1.U === descriptorReg.denseCount
    val malformed =
      io.denseIn.bits.frameStart =/= expectedStart ||
        io.denseIn.bits.frameEnd =/= expectedEnd ||
        (io.denseIn.bits.needsSide =/=
          (io.denseIn.bits.data === 0.U))
    denseReg := io.denseIn.bits
    sideReg := 0.U
    when(malformed) {
      stateReg := sRelease
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.elsewhen(io.denseIn.bits.needsSide) {
      when(sideIndexReg >= descriptorReg.sideCount) {
        stateReg := sRelease
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.otherwise {
        stateReg := sSideRequest
      }
    }.otherwise {
      stateReg := sOutput
    }
  }

  when(io.sideRead.fire) {
    stateReg := sSideResponse
  }

  when(io.sideIn.fire) {
    sideReg := io.sideIn.bits.data
    stateReg := sOutput
  }

  when(io.out.fire) {
    val nextSideIndex = sideIndexReg + denseReg.needsSide.asUInt
    when(denseReg.frameEnd) {
      when(nextSideIndex =/= descriptorReg.sideCount) {
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }
      stateReg := sRelease
    }.otherwise {
      denseIndexReg := denseIndexReg + 1.U
      sideIndexReg := nextSideIndex
      stateReg := sDenseRequest
    }
  }

  when(io.release.fire) {
    stateReg := sIdle
  }
}

/** Production-depth structural emitter for the addressed PEH1 replay client. */
object EmitPredictiveEscapeFrameReplayAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFrameReplayAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_frame_replay_addressed_uint16_4096"
    )
  )
}
