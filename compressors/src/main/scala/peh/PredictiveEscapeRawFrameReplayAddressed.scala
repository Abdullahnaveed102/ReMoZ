/*
 * ReMoZ | peh | PredictiveEscapeRawFrameReplayAddressed
 *
 * - Inputs: descriptor (DenseSideFrameMetadata), denseIn (DenseSideDenseBeat).
 * - Outputs: denseRead, release, config, out, error.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Dense-only addressed replay used by the exact PEH1 raw mode.
  *
  * Raw samples share the same metadata-first and release lifecycle as mapped
  * frames, but bypass prediction reconstruction. Each addressed dense value
  * becomes one scalar sample after its empty-side invariant and exact frame
  * markers have been checked.
  */
class PredictiveEscapeRawFrameReplayAddressed(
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
      maxFrameSamples, 2, 16, MetadataBits)))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(sampleBits)))
    val release = Decoupled(UInt(16.W))
    val config = Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sConfig :: sRequest :: sResponse :: sOutput :: sRelease :: Nil =
    Enum(6)
  val stateReg = RegInit(sIdle)
  val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, 2, 16, MetadataBits))
  val denseReg = Reg(new DenseSideDenseBeat(sampleBits))
  val indexReg = RegInit(0.U(CountBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val incomingErrorBound = io.descriptor.bits.metadata(31, 0)
  val incomingRestartInterval =
    io.descriptor.bits.metadata(MetadataBits - 1, 32)
  val descriptorMalformed =
    io.descriptor.bits.denseCount === 0.U ||
      io.descriptor.bits.denseCount > maxFrameSamples.U ||
      io.descriptor.bits.sideCount =/= 0.U ||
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

  io.denseRead.valid := stateReg === sRequest
  io.denseRead.bits := indexReg(AddressBits - 1, 0)
  io.denseIn.ready := stateReg === sResponse
  io.out.valid := stateReg === sOutput
  io.out.bits.samples(0) := denseReg.data
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := denseReg.frameStart
  io.out.bits.frameEnd := denseReg.frameEnd
  io.release.valid := stateReg === sRelease
  io.release.bits := descriptorReg.frameId
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    indexReg := 0.U
    when(descriptorMalformed) {
      stateReg := sRelease
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      stateReg := sConfig
    }
  }
  when(io.config.fire) { stateReg := sRequest }
  when(io.denseRead.fire) { stateReg := sResponse }
  when(io.denseIn.fire) {
    val expectedStart = indexReg === 0.U
    val expectedEnd = indexReg + 1.U === descriptorReg.denseCount
    denseReg := io.denseIn.bits
    when(io.denseIn.bits.needsSide ||
        io.denseIn.bits.frameStart =/= expectedStart ||
        io.denseIn.bits.frameEnd =/= expectedEnd) {
      stateReg := sRelease
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      stateReg := sOutput
    }
  }
  when(io.out.fire) {
    when(denseReg.frameEnd) {
      stateReg := sRelease
    }.otherwise {
      indexReg := indexReg + 1.U
      stateReg := sRequest
    }
  }
  when(io.release.fire) { stateReg := sIdle }
}
