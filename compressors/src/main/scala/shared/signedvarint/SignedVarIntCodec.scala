/*
 * ReMoZ | shared / signedvarint | SignedVarIntCodec
 *
 * Encode signed integers with ZigZag mapping and ULEB128.
 * - Pack the encoded bytes into beats; reverse both steps on decode.
 */

package modularhwcomp.pipelines.signedvarint

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.coding.{Uleb128Decoder, Uleb128Encoder, ZigZagDecoder, ZigZagEncoder}
import modularhwcomp.manifest.{BytePackingContracts, DeltaVarIntContracts}
import modularhwcomp.manifest.registry.{
  CheckedPhysicalConnectionGraph,
  ContractBoundModule,
  ContractCheckedConnectionLedger,
  ModuleInstanceEntry,
  ModuleInstanceIdentity
}
import modularhwcomp.manifest.schema.{ModuleIdentity, PortDirection}
import modularhwcomp.protocol._

/**
  * Held-out exact signed-VarInt compressor assembled after the public-library
  * freeze. Each signed sample is sign-extended by one bit, ZigZag mapped,
  * encoded as canonical unsigned LEB128, and packed into a wide byte stream.
  *
  * ZigZag, ULEB128, and byte packing are unchanged public reusable modules at
  * the same code-33/bus-4 profile already published for Delta-VarInt. Only the
  * explicit SampleBeat-to-CodeBeat sign-extension and frame lifecycle control
  * are local integration logic. This module is an extension experiment, not a
  * claim that signed VarInt is a novel compression algorithm.
  */
class SignedVarIntCompressor(
    val sampleBits: Int = 32,
    val outBytes: Int = 4,
    val moduleId: Int = 960
) extends Module {
  require(sampleBits >= 8 && sampleBits <= 63,
    "SignedVarIntCompressor supports signed sample widths from 8 through 63 bits")
  require(outBytes >= 1, "SignedVarIntCompressor outBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  private val CodeBits = sampleBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val format = Some(DeltaVarIntContracts.uleb128FormatIdentity(CodeBits))
  private val zigzagEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "forward.zigzag", DeltaVarIntContracts.zigZagEncoder(CodeBits)),
    DeltaVarIntContracts.zigZagEncoder(CodeBits))
  private val ulebEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "forward.uleb", DeltaVarIntContracts.uleb128Encoder(CodeBits)),
    DeltaVarIntContracts.uleb128Encoder(CodeBits))
  private val packerEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "forward.packer", BytePackingContracts.packer(outBytes, format)),
    BytePackingContracts.packer(outBytes, format))

  private val zigzag = Module(new ZigZagEncoder(CodeBits) with ContractBoundModule {
    override val nativeModuleContract = zigzagEntry.contract
  })
  private val uleb = Module(new Uleb128Encoder(CodeBits) with ContractBoundModule {
    override val nativeModuleContract = ulebEntry.contract
  })
  private val packer = Module(new BytePacker(outBytes) with ContractBoundModule {
    override val nativeModuleContract = packerEntry.contract
  })

  // The held-out contributor example now uses the same owner-bound physical
  // connection API as production library compositions.  A contract, owner,
  // direction, format, width, or child-IO-path drift fails elaboration before
  // Chisel can emit a silently incompatible connection.
  private val physicalConnections = new ContractCheckedConnectionLedger(
    ModuleIdentity.requireValid(
      "modularhwcomp.experiment.heldout-signed-varint-forward-physical"),
    Vector(zigzagEntry, ulebEntry, packerEntry))
  physicalConnections.connect(
    physicalConnections.bindOutput(zigzag, zigzag.io.out, zigzagEntry, "out"),
    physicalConnections.bindInput(uleb, uleb.io.in, ulebEntry, "in"))
  physicalConnections.connect(
    physicalConnections.bindOutput(uleb, uleb.io.out, ulebEntry, "out"),
    physicalConnections.bindInput(packer, packer.io.in, packerEntry, "in"))
  physicalConnections.parentOwned(
    zigzagEntry, PortDirection.Input, "in",
    "signed-sample boundary sign-extends the stored input into the reusable code path")
  physicalConnections.externallyExposed(
    packerEntry, PortDirection.Output, "out",
    "packed canonical ULEB bytes are the complete-compressor output")
  private[modularhwcomp] val checkedPhysicalCore:
      CheckedPhysicalConnectionGraph = physicalConnections.seal()

  io.out <> packer.io.out

  private val activeReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val expectedItemsReg = RegInit(0.U(64.W))
  private val inputItemsReg = RegInit(0.U(64.W))
  private val outputBytesReg = RegInit(0.U(64.W))
  private val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg

  // Specialized boundary glue: preserve framing and sign-extend the stored
  // sample bits into the exact signed code-33 profile used by the public path.
  zigzag.io.in.valid := activeReg && io.in.valid
  zigzag.io.in.bits.codes(0) := Cat(io.in.bits.samples(0)(sampleBits - 1), io.in.bits.samples(0))
  zigzag.io.in.bits.nCodes := io.in.bits.nSamples
  zigzag.io.in.bits.frameStart := io.in.bits.frameStart
  zigzag.io.in.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := activeReg && zigzag.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg

  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.elementBits === sampleBits.U &&
      io.cfg.bits.signedData

    frameIdReg := io.cfg.bits.frameId
    expectedItemsReg := io.cfg.bits.inputItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U

    when(!supported) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.elsewhen(io.cfg.bits.inputItemCount === 0.U) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "SignedVarIntCompressor requires exactly one sample per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "SignedVarIntCompressor frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "SignedVarIntCompressor input exceeds the configured sample count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "SignedVarIntCompressor frameEnd disagrees with the configured count")
    inputItemsReg := nextItems
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "SignedVarIntCompressor output ended before all samples were accepted")
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := 1.U
      resultValidReg := true.B
    }
  }
}

/** Exact inverse of [[SignedVarIntCompressor]]. */
class SignedVarIntDecompressor(
    val sampleBits: Int = 32,
    val inBytes: Int = 4,
    val moduleId: Int = 961
) extends Module {
  require(sampleBits >= 8 && sampleBits <= 63,
    "SignedVarIntDecompressor supports signed sample widths from 8 through 63 bits")
  require(inBytes >= 1, "SignedVarIntDecompressor inBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  private val CodeBits = sampleBits + 1

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  private val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  private val childReset = reset.asBool || pipelineResetReg

  private val format = Some(DeltaVarIntContracts.uleb128FormatIdentity(CodeBits))
  private val unpackerEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "inverse.unpacker", BytePackingContracts.unpacker(inBytes, format)),
    BytePackingContracts.unpacker(inBytes, format))
  private val ulebEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "inverse.uleb", DeltaVarIntContracts.uleb128Decoder(CodeBits)),
    DeltaVarIntContracts.uleb128Decoder(CodeBits))
  private val zigzagEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(
      "inverse.zigzag", DeltaVarIntContracts.zigZagDecoder(CodeBits)),
    DeltaVarIntContracts.zigZagDecoder(CodeBits))

  private val unpacker = withReset(childReset) {
    Module(new ByteUnpacker(inBytes) with ContractBoundModule {
      override val nativeModuleContract = unpackerEntry.contract
    })
  }
  private val uleb = withReset(childReset) {
    Module(new Uleb128Decoder(CodeBits) with ContractBoundModule {
      override val nativeModuleContract = ulebEntry.contract
      override val nativePhysicalFieldPaths = Map(
        (PortDirection.Output, "error") -> Vector("error.valid", "error.bits"))
    })
  }
  private val zigzag = withReset(childReset) {
    Module(new ZigZagDecoder(CodeBits) with ContractBoundModule {
      override val nativeModuleContract = zigzagEntry.contract
    })
  }

  private val physicalConnections = new ContractCheckedConnectionLedger(
    ModuleIdentity.requireValid(
      "modularhwcomp.experiment.heldout-signed-varint-inverse-physical"),
    Vector(unpackerEntry, ulebEntry, zigzagEntry))
  physicalConnections.connect(
    physicalConnections.bindOutput(unpacker, unpacker.io.out, unpackerEntry, "out"),
    physicalConnections.bindInput(uleb, uleb.io.in, ulebEntry, "in"))
  physicalConnections.connect(
    physicalConnections.bindOutput(uleb, uleb.io.out, ulebEntry, "out"),
    physicalConnections.bindInput(zigzag, zigzag.io.in, zigzagEntry, "in"))
  physicalConnections.externallyExposed(
    unpackerEntry, PortDirection.Input, "in",
    "packed canonical ULEB bytes enter through the complete-inverse boundary")
  physicalConnections.parentOwned(
    zigzagEntry, PortDirection.Output, "out",
    "inverse boundary verifies canonical sign extension before exposing samples")
  physicalConnections.bindParentOwnedFields(
    uleb, ulebEntry, PortDirection.Output, "error",
    Vector(
      uleb.io.error.valid -> "error.valid",
      uleb.io.error.bits -> "error.bits"),
    "inverse frame controller captures and contains malformed-stream pulses")
  private[modularhwcomp] val checkedPhysicalCore:
      CheckedPhysicalConnectionGraph = physicalConnections.seal()

  private val activeReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val inputCountKnownReg = RegInit(false.B)
  private val expectedBytesReg = RegInit(0.U(64.W))
  private val expectedItemsReg = RegInit(0.U(64.W))
  private val inputBytesReg = RegInit(0.U(64.W))
  private val outputItemsReg = RegInit(0.U(64.W))
  private val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg
  unpacker.io.in.valid := activeReg && io.in.valid
  unpacker.io.in.bits := io.in.bits
  io.in.ready := activeReg && unpacker.io.in.ready

  // Specialized reciprocal boundary glue rejects signed code-33 values that
  // are not a canonical sign extension of the configured stored sample width.
  private val decodedCode = zigzag.io.out.bits.codes(0)
  private val canonicalSample = decodedCode(CodeBits - 1) === decodedCode(sampleBits - 1)
  private val decodedOverflow = activeReg && zigzag.io.out.valid && !canonicalSample
  io.out.valid := activeReg && zigzag.io.out.valid && canonicalSample
  io.out.bits.samples(0) := decodedCode(sampleBits - 1, 0)
  io.out.bits.nSamples := zigzag.io.out.bits.nCodes
  io.out.bits.frameStart := zigzag.io.out.bits.frameStart
  io.out.bits.frameEnd := zigzag.io.out.bits.frameEnd
  zigzag.io.out.ready := Mux(canonicalSample, io.out.ready, true.B)

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val countCombinationSupported = Mux(
      io.cfg.bits.sourceItemCount === 0.U,
      !io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount === 0.U,
      !io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount =/= 0.U)
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.elementBits === sampleBits.U &&
      io.cfg.bits.signedData && countCombinationSupported

    frameIdReg := io.cfg.bits.frameId
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    expectedBytesReg := io.cfg.bits.inputItemCount
    expectedItemsReg := io.cfg.bits.sourceItemCount
    inputBytesReg := 0.U
    outputItemsReg := 0.U

    when(!supported) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "SignedVarIntDecompressor nBytes is outside the physical input width")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "SignedVarIntDecompressor frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "SignedVarIntDecompressor input exceeds its declared byte count")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "SignedVarIntDecompressor final byte count differs from the command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    outputItemsReg := nextItems
    assert(nextItems <= expectedItemsReg,
      "SignedVarIntDecompressor decoded too many samples")
    when(io.out.bits.frameEnd) {
      assert(nextItems === expectedItemsReg,
        "SignedVarIntDecompressor decoded sample count differs from the command")
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 1.U
      resultValidReg := true.B
    }
  }

  when(uleb.io.error.valid || decodedOverflow) {
    pipelineResetReg := true.B
    activeReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := Mux(decodedOverflow,
      StreamStatus.ArithmeticOverflow, uleb.io.error.bits)
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := 0.U
    resultValidReg := true.B
  }
}

/** Connected forward/inverse top used for end-to-end testing and inspection. */
class SignedVarIntRoundTrip(
    val sampleBits: Int = 32,
    val busBytes: Int = 4
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(new FrameCommand))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  private val compressor = Module(new SignedVarIntCompressor(sampleBits, busBytes))
  private val decompressor = Module(new SignedVarIntDecompressor(sampleBits, busBytes))
  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

object EmitSignedVarIntCompressorSInt32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SignedVarIntCompressor(32, 4),
    Array("--target-dir", "build/heldout_signed_varint_compressor_sint32"))
}

object EmitSignedVarIntDecompressorSInt32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SignedVarIntDecompressor(32, 4),
    Array("--target-dir", "build/heldout_signed_varint_decompressor_sint32"))
}

object EmitSignedVarIntRoundTripSInt32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SignedVarIntRoundTrip(32, 4),
    Array("--target-dir", "build/heldout_signed_varint_round_trip_sint32"))
}
