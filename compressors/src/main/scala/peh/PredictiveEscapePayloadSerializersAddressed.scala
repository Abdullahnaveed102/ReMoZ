/*
 * ReMoZ | peh | PredictiveEscapePayloadSerializersAddressed
 *
 * Serializes a retained addressed raw PEH1 sample frame without recapture.
 * - Definitions: PredictiveEscapeRawPayloadSerializerAddressed,
 *   PredictiveEscapeFixedPayloadSerializerAddressed,
 *   EmitPredictiveEscapeRawPayloadSerializerAddressedUInt16_4096.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ScalarSampleLittleEndianSerializer
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.protocol._

/**
  * Serializes a retained addressed raw PEH1 sample frame without recapture.
  *
  * The scalar header and descriptor are cross-checked before the first read.
  * One sample address is outstanding at a time and the reusable scalar sample
  * serializer emits exact little-endian bytes. The physical store remains
  * owned by the parent until the complete PEH1 file has drained.
  */
class PredictiveEscapeRawPayloadSerializerAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, 2, 16, MetadataBits
    )))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val serializer = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }

  private val sConfig :: sDescriptor :: sIssue :: sWait :: sDrain :: Nil =
    Enum(5)
  private val stateReg = RegInit(sConfig)
  private val headerReg = Reg(new PredictiveEscapeHeader)
  private val addressReg = RegInit(0.U(AddressBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.ProtocolViolation)

  private val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.rawHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples
      )
    } else true.B
  private val expectedMetadata =
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples
    )
  private val descriptorValid =
    io.descriptor.bits.frameId === headerReg.frameId &&
      io.descriptor.bits.denseCount ===
        headerReg.sampleCount(CountBits - 1, 0) &&
      io.descriptor.bits.sideCount === 0.U &&
      io.descriptor.bits.metadata === expectedMetadata

  io.cfg.ready := stateReg === sConfig
  io.descriptor.ready := stateReg === sDescriptor
  io.denseRead.valid := stateReg === sIssue
  io.denseRead.bits := addressReg

  private val expectedStart = addressReg === 0.U
  private val expectedEnd =
    addressReg +& 1.U === headerReg.sampleCount
  private val responseInvalid =
    io.denseIn.bits.needsSide ||
      io.denseIn.bits.frameStart =/= expectedStart ||
      io.denseIn.bits.frameEnd =/= expectedEnd
  serializer.io.in.valid :=
    stateReg === sWait && io.denseIn.valid && !responseInvalid
  serializer.io.in.bits.samples(0) := io.denseIn.bits.data
  serializer.io.in.bits.nSamples := 1.U
  serializer.io.in.bits.frameStart := expectedStart
  serializer.io.in.bits.frameEnd := expectedEnd
  io.denseIn.ready := stateReg === sWait && Mux(
    io.denseIn.valid && responseInvalid,
    true.B,
    serializer.io.in.ready
  )

  io.out <> serializer.io.out
  io.error.valid := errorValidReg || serializer.io.error.valid
  io.error.bits := Mux(
    errorValidReg,
    errorBitsReg,
    serializer.io.error.bits
  )
  io.busy := stateReg =/= sConfig
  abortChildReg := false.B
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sConfig
    addressReg := 0.U
    abortChildReg := true.B
    errorValidReg := true.B
    errorBitsReg := status
  }

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      stateReg := sDescriptor
    }.otherwise {
      errorValidReg := true.B
      errorBitsReg := StreamStatus.UnsupportedConfig
    }
  }
  when(io.descriptor.fire) {
    when(descriptorValid) {
      addressReg := 0.U
      stateReg := sIssue
    }.otherwise {
      abort(StreamStatus.ProtocolViolation)
    }
  }
  when(io.denseRead.fire) {
    stateReg := sWait
  }
  when(io.denseIn.fire) {
    when(responseInvalid) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(expectedEnd) {
      stateReg := sDrain
    }.otherwise {
      addressReg := addressReg + 1.U
      stateReg := sIssue
    }
  }
  when(stateReg === sDrain && io.out.fire && io.out.bits.frameEnd) {
    stateReg := sConfig
    addressReg := 0.U
  }
  when(serializer.io.error.valid) {
    abort(serializer.io.error.bits)
  }
}

/**
  * Serializes fixed PEH1 codes and escape samples from one addressed store.
  *
  * Seven-bit dense codes are replayed through the reusable LSB-first reservoir;
  * ordered side values follow through the scalar little-endian serializer. One
  * request per memory is outstanding, and only scalar metadata is retained.
  */
class PredictiveEscapeFixedPayloadSerializerAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, MetadataBits
    )))
    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(7)))
    val sideRead = Decoupled(UInt(AddressBits.W))
    val sideIn = Flipped(Decoupled(new DenseSideValue(sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val densePacker = withReset(childReset) {
    Module(new LsbBitReservoirWriter(maxFieldBits = 7, wordBits = 8))
  }
  private val sideSerializer = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }

  private val Seq(
    sConfig,
    sDescriptor,
    sDenseIssue,
    sDenseWait,
    sDenseDrain,
    sSideIssue,
    sSideWait,
    sSideDrain
  ) = Enum(8)
  private val stateReg = RegInit(sConfig)
  private val headerReg = Reg(new PredictiveEscapeHeader)
  private val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, maxFrameSamples, 16, MetadataBits
  ))
  private val denseAddressReg = RegInit(0.U(AddressBits.W))
  private val sideAddressReg = RegInit(0.U(AddressBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.ProtocolViolation)

  private val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples
      )
    } else true.B
  private val expectedMetadata =
    PredictiveEscapePayloadChecks.metadataFromHeader(
      headerReg, maxFrameSamples
    )
  private val descriptorValid =
    io.descriptor.bits.frameId === headerReg.frameId &&
      io.descriptor.bits.denseCount ===
        headerReg.sampleCount(CountBits - 1, 0) &&
      io.descriptor.bits.sideCount ===
        headerReg.sideCount(CountBits - 1, 0) &&
      io.descriptor.bits.metadata === expectedMetadata

  io.cfg.ready := stateReg === sConfig
  io.descriptor.ready := stateReg === sDescriptor
  io.denseRead.valid := stateReg === sDenseIssue
  io.denseRead.bits := denseAddressReg
  io.sideRead.valid := stateReg === sSideIssue
  io.sideRead.bits := sideAddressReg

  private val denseExpectedStart = denseAddressReg === 0.U
  private val denseExpectedEnd =
    denseAddressReg +& 1.U === descriptorReg.denseCount
  private val denseResponseInvalid =
    io.denseIn.bits.needsSide =/= (io.denseIn.bits.data === 0.U) ||
      io.denseIn.bits.frameStart =/= denseExpectedStart ||
      io.denseIn.bits.frameEnd =/= denseExpectedEnd
  densePacker.io.in.valid :=
    stateReg === sDenseWait && io.denseIn.valid &&
      !denseResponseInvalid
  densePacker.io.in.bits.data := io.denseIn.bits.data
  densePacker.io.in.bits.bitCount := 7.U
  densePacker.io.in.bits.frameStart := denseExpectedStart
  densePacker.io.in.bits.frameEnd := denseExpectedEnd
  io.denseIn.ready := stateReg === sDenseWait && Mux(
    io.denseIn.valid && denseResponseInvalid,
    true.B,
    densePacker.io.in.ready
  )

  private val sideExpectedStart = sideAddressReg === 0.U
  private val sideExpectedEnd =
    sideAddressReg +& 1.U === descriptorReg.sideCount
  sideSerializer.io.in.valid := stateReg === sSideWait && io.sideIn.valid
  sideSerializer.io.in.bits.samples(0) := io.sideIn.bits.data
  sideSerializer.io.in.bits.nSamples := 1.U
  sideSerializer.io.in.bits.frameStart := sideExpectedStart
  sideSerializer.io.in.bits.frameEnd := sideExpectedEnd
  io.sideIn.ready :=
    stateReg === sSideWait && sideSerializer.io.in.ready

  private val denseSelected = stateReg === sDenseWait ||
    stateReg === sDenseIssue || stateReg === sDenseDrain
  private val sideSelected = stateReg === sSideWait ||
    stateReg === sSideIssue || stateReg === sSideDrain
  io.out.valid := Mux(
    denseSelected,
    densePacker.io.out.valid,
    Mux(sideSelected, sideSerializer.io.out.valid, false.B)
  )
  io.out.bits.data := Mux(
    denseSelected,
    densePacker.io.out.bits.data,
    sideSerializer.io.out.bits.data
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    denseSelected && densePacker.io.out.bits.frameStart
  io.out.bits.frameEnd := Mux(
    denseSelected,
    densePacker.io.out.bits.frameEnd && descriptorReg.sideCount === 0.U,
    sideSelected && sideSerializer.io.out.bits.frameEnd
  )
  densePacker.io.out.ready := denseSelected && io.out.ready
  sideSerializer.io.out.ready := sideSelected && io.out.ready

  io.error.valid := errorValidReg || sideSerializer.io.error.valid
  io.error.bits := Mux(
    errorValidReg,
    errorBitsReg,
    sideSerializer.io.error.bits
  )
  io.busy := stateReg =/= sConfig
  abortChildrenReg := false.B
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sConfig
    denseAddressReg := 0.U
    sideAddressReg := 0.U
    abortChildrenReg := true.B
    errorValidReg := true.B
    errorBitsReg := status
  }

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      stateReg := sDescriptor
    }.otherwise {
      errorValidReg := true.B
      errorBitsReg := StreamStatus.UnsupportedConfig
    }
  }
  when(io.descriptor.fire) {
    when(descriptorValid) {
      descriptorReg := io.descriptor.bits
      denseAddressReg := 0.U
      sideAddressReg := 0.U
      stateReg := sDenseIssue
    }.otherwise {
      abort(StreamStatus.ProtocolViolation)
    }
  }
  when(io.denseRead.fire) {
    stateReg := sDenseWait
  }
  when(io.denseIn.fire) {
    when(denseResponseInvalid) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(denseExpectedEnd) {
      stateReg := sDenseDrain
    }.otherwise {
      denseAddressReg := denseAddressReg + 1.U
      stateReg := sDenseIssue
    }
  }
  when(stateReg === sDenseDrain && densePacker.io.out.fire &&
      densePacker.io.out.bits.frameEnd) {
    when(descriptorReg.sideCount === 0.U) {
      stateReg := sConfig
    }.otherwise {
      sideAddressReg := 0.U
      stateReg := sSideIssue
    }
  }
  when(io.sideRead.fire) {
    stateReg := sSideWait
  }
  when(io.sideIn.fire) {
    when(sideExpectedEnd) {
      stateReg := sSideDrain
    }.otherwise {
      sideAddressReg := sideAddressReg + 1.U
      stateReg := sSideIssue
    }
  }
  when(stateReg === sSideDrain && sideSerializer.io.out.fire &&
      sideSerializer.io.out.bits.frameEnd) {
    stateReg := sConfig
    denseAddressReg := 0.U
    sideAddressReg := 0.U
  }
  when(sideSerializer.io.error.valid) {
    abort(sideSerializer.io.error.bits)
  }
}

object EmitPredictiveEscapeRawPayloadSerializerAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawPayloadSerializerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_raw_payload_serializer_addressed_uint16_4096"
    )
  )
}

object EmitPredictiveEscapeFixedPayloadSerializerAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadSerializerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_fixed_payload_serializer_addressed_uint16_4096"
    )
  )
}
