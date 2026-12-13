/*
 * ReMoZ | peh | PredictiveEscapeHuffmanPayloadAssemblerAddressed
 *
 * - Inputs: cfg, descriptor, treeBytes, entropyBytes, sideIn.
 * - Outputs: sideRead (UInt), out (ByteBeat), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ScalarSampleLittleEndianSerializer
import modularhwcomp.protocol._

/**
  * Joins streamed PEH1 Huffman sections without retaining mapped artifacts.
  *
  * Compact preorder-tree bytes and MSB-first entropy bytes come from the shared
  * artifact scheduler. Escape samples are then read from the retained mapped
  * frame and serialized little-endian. The header and mapped descriptor are
  * cross-checked before any section byte is exposed.
  */
class PredictiveEscapeHuffmanPayloadAssemblerAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val descriptor = Flipped(Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, MetadataBits
    )))
    val treeBytes = Flipped(Decoupled(new ByteBeat(1)))
    val entropyBytes = Flipped(Decoupled(new ByteBeat(1)))
    val sideRead = Decoupled(UInt(AddressBits.W))
    val sideIn = Flipped(Decoupled(new DenseSideValue(sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val sideSerializer = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }

  private val Seq(
    sConfig,
    sDescriptor,
    sTree,
    sEntropy,
    sSideIssue,
    sSideWait,
    sSideDrain
  ) = Enum(7)
  private val stateReg = RegInit(sConfig)
  private val headerReg = Reg(new PredictiveEscapeHeader)
  private val descriptorReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples, maxFrameSamples, 16, MetadataBits
  ))
  private val treeByteReg = RegInit(0.U(16.W))
  private val entropyByteReg = RegInit(0.U(32.W))
  private val sideAddressReg = RegInit(0.U(AddressBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorBitsReg = RegInit(StreamStatus.ProtocolViolation)

  private val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapeHuffmanPayloadChecks.headerValid(
        io.cfg.bits,
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits
      )
    } else true.B
  private val expectedMetadata =
    PredictiveEscapeHuffmanPayloadChecks.metadata(
      headerReg, maxFrameSamples
    )
  private val descriptorValid =
    io.descriptor.bits.frameId === headerReg.frameId &&
      io.descriptor.bits.denseCount ===
        headerReg.sampleCount(CountBits - 1, 0) &&
      io.descriptor.bits.sideCount ===
        headerReg.sideCount(CountBits - 1, 0) &&
      io.descriptor.bits.metadata === expectedMetadata

  private val treeFinal =
    treeByteReg +& 1.U === headerReg.treeBytes
  private val treeMalformed =
    io.treeBytes.bits.nBytes =/= 1.U ||
      io.treeBytes.bits.frameStart =/= (treeByteReg === 0.U) ||
      io.treeBytes.bits.frameEnd =/= treeFinal
  private val expectedEntropyBytes =
    (headerReg.entropyBitCount + 7.U) >> 3
  private val entropyFinal =
    entropyByteReg +& 1.U === expectedEntropyBytes
  private val entropyMalformed =
    io.entropyBytes.bits.nBytes =/= 1.U ||
      io.entropyBytes.bits.frameStart =/= (entropyByteReg === 0.U) ||
      io.entropyBytes.bits.frameEnd =/= entropyFinal

  io.cfg.ready := stateReg === sConfig
  io.descriptor.ready := stateReg === sDescriptor
  io.treeBytes.ready := stateReg === sTree && Mux(
    io.treeBytes.valid && treeMalformed,
    true.B,
    io.out.ready
  )
  io.entropyBytes.ready := stateReg === sEntropy && Mux(
    io.entropyBytes.valid && entropyMalformed,
    true.B,
    io.out.ready
  )
  io.sideRead.valid := stateReg === sSideIssue
  io.sideRead.bits := sideAddressReg

  private val sideExpectedStart = sideAddressReg === 0.U
  private val sideExpectedEnd =
    sideAddressReg +& 1.U === descriptorReg.sideCount
  sideSerializer.io.in.valid := stateReg === sSideWait && io.sideIn.valid
  sideSerializer.io.in.bits.samples(0) := io.sideIn.bits.data
  sideSerializer.io.in.bits.nSamples := 1.U
  sideSerializer.io.in.bits.frameStart := sideExpectedStart
  sideSerializer.io.in.bits.frameEnd := sideExpectedEnd
  io.sideIn.ready := stateReg === sSideWait && sideSerializer.io.in.ready

  io.out.valid := Mux(
    stateReg === sTree,
    io.treeBytes.valid && !treeMalformed,
    Mux(
      stateReg === sEntropy,
      io.entropyBytes.valid && !entropyMalformed,
      (stateReg === sSideWait || stateReg === sSideIssue ||
        stateReg === sSideDrain) && sideSerializer.io.out.valid
    )
  )
  io.out.bits.data := Mux(
    stateReg === sTree,
    io.treeBytes.bits.data,
    Mux(
      stateReg === sEntropy,
      io.entropyBytes.bits.data,
      sideSerializer.io.out.bits.data
    )
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    stateReg === sTree && treeByteReg === 0.U
  io.out.bits.frameEnd := Mux(
    stateReg === sEntropy,
    entropyFinal && descriptorReg.sideCount === 0.U,
    (stateReg === sSideWait || stateReg === sSideIssue ||
      stateReg === sSideDrain) && sideSerializer.io.out.bits.frameEnd
  )
  sideSerializer.io.out.ready :=
    (stateReg === sSideWait || stateReg === sSideIssue ||
      stateReg === sSideDrain) && io.out.ready

  io.error.valid := errorValidReg || sideSerializer.io.error.valid
  io.error.bits := Mux(
    errorValidReg,
    errorBitsReg,
    sideSerializer.io.error.bits
  )
  io.busy := stateReg =/= sConfig
  abortChildReg := false.B
  errorValidReg := false.B

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := sConfig
    treeByteReg := 0.U
    entropyByteReg := 0.U
    sideAddressReg := 0.U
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
      descriptorReg := io.descriptor.bits
      treeByteReg := 0.U
      entropyByteReg := 0.U
      sideAddressReg := 0.U
      stateReg := sTree
    }.otherwise {
      abort(StreamStatus.ProtocolViolation)
    }
  }
  when(io.treeBytes.fire) {
    when(treeMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(treeFinal) {
      treeByteReg := 0.U
      stateReg := sEntropy
    }.otherwise {
      treeByteReg := treeByteReg + 1.U
    }
  }
  when(io.entropyBytes.fire) {
    when(entropyMalformed) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(entropyFinal) {
      entropyByteReg := 0.U
      when(descriptorReg.sideCount === 0.U) {
        stateReg := sConfig
      }.otherwise {
        sideAddressReg := 0.U
        stateReg := sSideIssue
      }
    }.otherwise {
      entropyByteReg := entropyByteReg + 1.U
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
    sideAddressReg := 0.U
  }
  when(sideSerializer.io.error.valid) {
    abort(sideSerializer.io.error.bits)
  }
}

object EmitPredictiveEscapeHuffmanPayloadAssemblerAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanPayloadAssemblerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_payload_assembler_addressed_uint16_4096"
    )
  )
}
