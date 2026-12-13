/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadStoreAddressed
 *
 * - Inputs: cfg (PredictiveEscapeHeader), in (ByteBeat), denseRead (UInt), sideRead
 *   (UInt), release (UInt).
 * - Outputs: descriptor, denseOut, sideOut, error.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.LsbBitReservoirReader
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/**
  * Parses PEH1 fixed-width payload bytes directly into addressed storage.
  *
  * Seven-bit codes are recovered incrementally by the reusable LSB reservoir;
  * each code is written immediately to dense memory and each completed
  * little-endian escape is written immediately to side memory.  The escape
  * cardinality and terminal padding must match the header before the store can
  * publish its narrow descriptor.  No frame-wide code, bitmap, or side-value
  * record exists in this production-depth path.
  */
class PredictiveEscapeFixedPayloadStoreAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true,
    val useExplicitBlockRam: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val SampleBytes = sampleBits / 8
  private val MaxDenseBytes = (maxFrameSamples * 7 + 7) / 8
  private val MaxPayloadBytes = MaxDenseBytes + maxFrameSamples * SampleBytes
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val SideByteBits = math.max(1, log2Ceil(SampleBytes))
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val denseRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(7))
    val sideRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(sampleBits))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  abortChildrenReg := false.B
  val childReset = reset.asBool || abortChildrenReg
  private val reservoir = withReset(childReset) {
    Module(new LsbBitReservoirReader(maxReadBits = 7, wordBits = 8))
  }
  private val store = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = 7,
      sideBits = sampleBits,
      maxDenseItems = maxFrameSamples,
      maxSideItems = maxFrameSamples,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }

  val sIdle :: sDense :: sDrainDense :: sSide :: sStored :: Nil = Enum(5)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val denseBytesReg = RegInit(0.U(ByteCountBits.W))
  val finalDenseValidBitsReg = RegInit(0.U(4.W))
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val requestedCodesReg = RegInit(0.U(CountBits.W))
  val receivedCodesReg = RegInit(0.U(CountBits.W))
  val zeroCodeCountReg = RegInit(0.U(CountBits.W))
  val sideIndexReg = RegInit(0.U(CountBits.W))
  val sideByteReg = RegInit(0.U(SideByteBits.W))
  val sideWordReg = RegInit(0.U(sampleBits.W))
  val descriptorConsumedReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)
  errorValidReg := false.B

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B

  store.io.cfg.valid :=
    stateReg === sIdle && io.cfg.valid && headerValid && !abortChildrenReg
  store.io.cfg.bits.frameId := io.cfg.bits.frameId
  store.io.cfg.bits.denseCount := io.cfg.bits.sampleCount(CountBits - 1, 0)
  store.io.cfg.bits.metadata :=
    PredictiveEscapePayloadChecks.metadataFromHeader(
      io.cfg.bits, maxFrameSamples)
  io.cfg.ready := stateReg === sIdle && !abortChildrenReg && Mux(
    io.cfg.valid && !headerValid,
    true.B,
    store.io.cfg.ready
  )

  val finalPayloadByte =
    byteCountReg + 1.U === headerReg.payloadByteCount
  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalPayloadByte
  val finalDenseByte = byteCountReg + 1.U === denseBytesReg
  val rejectIncomingDense =
    stateReg === sDense && io.in.valid && markerMalformed

  reservoir.io.in.valid :=
    stateReg === sDense && io.in.valid && !markerMalformed
  reservoir.io.in.bits.data := io.in.bits.data(7, 0)
  reservoir.io.in.bits.validBits :=
    Mux(finalDenseByte, finalDenseValidBitsReg, 8.U)
  reservoir.io.in.bits.frameStart := byteCountReg === 0.U
  reservoir.io.in.bits.frameEnd := finalDenseByte

  val codesOutstanding =
    requestedCodesReg < headerReg.sampleCount(CountBits - 1, 0)
  val allCodesReceived =
    receivedCodesReg === headerReg.sampleCount(CountBits - 1, 0)
  val issueFinish = !codesOutstanding && allCodesReceived
  reservoir.io.request.valid :=
    (stateReg === sDense || stateReg === sDrainDense) &&
      !rejectIncomingDense && (codesOutstanding || issueFinish)
  reservoir.io.request.bits.bitCount := Mux(issueFinish, 0.U, 7.U)
  reservoir.io.request.bits.finishFrame := issueFinish

  val codeResult = reservoir.io.out.valid && !reservoir.io.out.bits.frameEnd
  store.io.denseIn.valid := codeResult
  store.io.denseIn.bits.data := reservoir.io.out.bits.data(6, 0)
  store.io.denseIn.bits.needsSide :=
    reservoir.io.out.bits.data(6, 0) === 0.U
  store.io.denseIn.bits.frameStart := receivedCodesReg === 0.U
  store.io.denseIn.bits.frameEnd :=
    receivedCodesReg + 1.U === headerReg.sampleCount(CountBits - 1, 0)
  reservoir.io.out.ready := Mux(
    reservoir.io.out.bits.frameEnd,
    true.B,
    store.io.denseIn.ready
  )

  val sideInsertedByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (sideByteReg << 3)
  val completedSideWord = sideWordReg | sideInsertedByte(sampleBits - 1, 0)
  val finalSideByte = sideByteReg === (SampleBytes - 1).U
  store.io.sideIn.valid :=
    stateReg === sSide && io.in.valid && !markerMalformed && finalSideByte
  store.io.sideIn.bits.data := completedSideWord

  io.in.ready := MuxCase(false.B, Seq(
    (stateReg === sDense) ->
      Mux(markerMalformed, true.B, reservoir.io.in.ready),
    (stateReg === sSide) ->
      Mux(markerMalformed, true.B,
        Mux(finalSideByte, store.io.sideIn.ready, true.B))
  ))

  io.descriptor <> store.io.descriptor
  store.io.denseRead <> io.denseRead
  io.denseOut <> store.io.denseOut
  store.io.sideRead <> io.sideRead
  io.sideOut <> store.io.sideOut
  store.io.release <> io.release

  io.error.valid :=
    errorValidReg || reservoir.io.error.valid || store.io.error.valid
  io.error.bits := Mux(
    errorValidReg,
    errorStatusReg,
    Mux(reservoir.io.error.valid, reservoir.io.error.bits, store.io.error.bits)
  )

  def abort(status: StreamStatus.Type): Unit = {
    stateReg := sIdle
    abortChildrenReg := true.B
    descriptorConsumedReg := false.B
    byteCountReg := 0.U
    errorValidReg := true.B
    errorStatusReg := status
  }

  when(io.cfg.fire) {
    when(headerValid) {
      val denseBitCount = io.cfg.bits.sampleCount.pad(ByteCountBits + 3) * 7.U
      val denseBytes = (denseBitCount + 7.U) >> 3
      val terminalBits = denseBitCount(2, 0)
      headerReg := io.cfg.bits
      denseBytesReg := denseBytes
      finalDenseValidBitsReg := Mux(terminalBits === 0.U, 8.U, terminalBits)
      byteCountReg := 0.U
      requestedCodesReg := 0.U
      receivedCodesReg := 0.U
      zeroCodeCountReg := 0.U
      sideIndexReg := 0.U
      sideByteReg := 0.U
      sideWordReg := 0.U
      descriptorConsumedReg := false.B
      stateReg := sDense
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(reservoir.io.request.fire && !issueFinish) {
    requestedCodesReg := requestedCodesReg + 1.U
  }

  when(reservoir.io.out.fire && !reservoir.io.out.bits.frameEnd) {
    receivedCodesReg := receivedCodesReg + 1.U
    when(reservoir.io.out.bits.data(6, 0) === 0.U) {
      zeroCodeCountReg := zeroCodeCountReg + 1.U
    }
  }

  when(stateReg === sDense && io.in.fire) {
    when(markerMalformed) {
      abort(StreamStatus.MalformedStream)
    }.otherwise {
      byteCountReg := byteCountReg + 1.U
      when(finalDenseByte) {
        stateReg := sDrainDense
      }
    }
  }

  when(
    (stateReg === sDense || stateReg === sDrainDense) &&
      reservoir.io.out.fire && reservoir.io.out.bits.frameEnd
  ) {
    when(zeroCodeCountReg =/= headerReg.sideCount(CountBits - 1, 0)) {
      abort(StreamStatus.MalformedStream)
    }.elsewhen(headerReg.sideCount === 0.U) {
      stateReg := sStored
    }.otherwise {
      sideIndexReg := 0.U
      sideByteReg := 0.U
      sideWordReg := 0.U
      stateReg := sSide
    }
  }

  when(stateReg === sSide && io.in.fire && !markerMalformed) {
    byteCountReg := byteCountReg + 1.U
    when(finalSideByte) {
      sideWordReg := 0.U
      sideByteReg := 0.U
      sideIndexReg := sideIndexReg + 1.U
      when(finalPayloadByte) {
        stateReg := sStored
      }
    }.otherwise {
      sideWordReg := completedSideWord
      sideByteReg := sideByteReg + 1.U
    }
  }.elsewhen(stateReg === sSide && io.in.fire && markerMalformed) {
    abort(StreamStatus.MalformedStream)
  }

  when(reservoir.io.error.valid) {
    abort(reservoir.io.error.bits)
  }
  when(store.io.error.valid && !descriptorConsumedReg) {
    abort(store.io.error.bits)
  }
  when(io.descriptor.fire) {
    descriptorConsumedReg := true.B
  }
  when(io.release.fire && io.release.bits === headerReg.frameId) {
    stateReg := sIdle
    descriptorConsumedReg := false.B
  }
}

object EmitPredictiveEscapeFixedPayloadStoreAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_fixed_payload_store_addressed_uint16_4096"
    )
  )
}
