/*
 * ReMoZ | experiments | NativeContractCompositionExamples
 *
 * Exact integer block delta path through the generic serial pack/unpack pair.
 * - Definitions: NativeFloatingSortableKeyRoundTrip, NativePackedBlockDeltaRoundTrip,
 *   NativeLsbStorageNormalization.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  ByteStreamToLsbWord,
  FramedFloatingSortableKeyDecoder,
  FramedFloatingSortableKeyEncoder,
  LsbWordToByteStream
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.coding.{
  BlockDeltaZigZagDecoder,
  BlockDeltaZigZagEncoder,
  SerialFixedWidthBlockPacker,
  SerialFixedWidthBlockUnpacker
}
import modularhwcomp.manifest.{
  BlockDeltaZigZagInstanceGraphs,
  FramedFloatingSortableKeyInstanceGraphs,
  LsbWordByteInstanceGraphs
}
import modularhwcomp.manifest.registry.{
  CheckedPhysicalConnectionGraph,
  ContractBoundModule,
  ContractCheckedConnectionLedger
}
import modularhwcomp.manifest.schema.PortDirection
import modularhwcomp.protocol.{LsbBitWord, SampleBeat, SampleBlock, StreamStatus}

/**
  * Small, independently usable compositions that exercise the publication
  * contract at real Chisel boundaries. They are not new compressors: each one
  * proves a distinct reusable interface style with the same checked operation
  * that creates the physical wire.
  */

/** Exact framed floating stored-bit -> sortable-key -> stored-bit path. */
class NativeFloatingSortableKeyRoundTrip(
    val scalarFormat: ScalarFormat = ScalarFormat.binary32,
    val lanes: Int = 4
) extends Module {
  private val width = scalarFormat.storageBits
  private val instances =
    FramedFloatingSortableKeyInstanceGraphs.roundTripInstances(
      scalarFormat, lanes)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(lanes, width)))
    val out = Decoupled(new SampleBeat(lanes, width))
  })

  private val encoder = Module(
    new FramedFloatingSortableKeyEncoder(scalarFormat, lanes)
      with ContractBoundModule {
      override val nativeModuleContract = instances.encoder.contract
    })
  private val decoder = Module(
    new FramedFloatingSortableKeyDecoder(scalarFormat, lanes)
      with ContractBoundModule {
      override val nativeModuleContract = instances.decoder.contract
    })

  private val ledger = new ContractCheckedConnectionLedger(
    FramedFloatingSortableKeyInstanceGraphs.roundTripIdentity,
    instances.entries)
  ledger.connect(
    ledger.bindOutput(encoder, encoder.io.out, instances.encoder, "out"),
    ledger.bindInput(decoder, decoder.io.in, instances.decoder, "in"))
  ledger.externallyExposed(
    instances.encoder, PortDirection.Input, "in",
    "composition input is the canonical framed floating stored-bit boundary")
  ledger.externallyExposed(
    instances.decoder, PortDirection.Output, "out",
    "composition output is the exact reconstructed stored-bit boundary")
  private[modularhwcomp] val checkedPhysicalRoundTrip:
      CheckedPhysicalConnectionGraph = ledger.seal()

  encoder.io.in <> io.in
  io.out <> decoder.io.out
}

/**
  * Exact integer block delta path through the generic serial pack/unpack pair.
  * The decoder error pulse is exposed; no malformed input can be injected at
  * this wrapper's source because its input is the canonical sample block.
  */
class NativePackedBlockDeltaRoundTrip(
    val sampleFormat: ScalarFormat.IntegerFormat = ScalarFormat.UInt(16),
    val maxBlockSize: Int = 16
) extends Module {
  private val sampleBits = sampleFormat.storageBits
  private val codeBits = sampleBits + 1
  private val instances =
    BlockDeltaZigZagInstanceGraphs.packedRoundTripInstances(
      sampleFormat, maxBlockSize)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val encoder = Module(
    new BlockDeltaZigZagEncoder(
      sampleBits, maxBlockSize, ScalarFormat.signedData(sampleFormat))
      with ContractBoundModule {
      override val nativeModuleContract = instances.encoder.contract
    })
  private val packer = Module(
    new SerialFixedWidthBlockPacker(codeBits, maxBlockSize)
      with ContractBoundModule {
      override val nativeModuleContract = instances.packer.contract
    })
  private val unpacker = Module(
    new SerialFixedWidthBlockUnpacker(
      codeBits, maxBlockSize, leadingZeroLane = false)
      with ContractBoundModule {
      override val nativeModuleContract = instances.unpacker.contract
    })
  private val decoder = Module(
    new BlockDeltaZigZagDecoder(
      sampleBits, maxBlockSize, ScalarFormat.signedData(sampleFormat))
      with ContractBoundModule {
      override val nativeModuleContract = instances.decoder.contract
      override val nativePhysicalFieldPaths = Map(
        (PortDirection.Output, "error") -> Vector("error.valid", "error.bits"))
    })

  private val ledger = new ContractCheckedConnectionLedger(
    BlockDeltaZigZagInstanceGraphs.packedRoundTripIdentity,
    instances.entries)
  ledger.connect(
    ledger.bindOutput(encoder, encoder.io.out, instances.encoder, "out"),
    ledger.bindInput(packer, packer.io.in, instances.packer, "in"))
  ledger.connect(
    ledger.bindOutput(packer, packer.io.out, instances.packer, "out"),
    ledger.bindInput(unpacker, unpacker.io.in, instances.unpacker, "in"))
  ledger.connect(
    ledger.bindOutput(unpacker, unpacker.io.out, instances.unpacker, "out"),
    ledger.bindInput(decoder, decoder.io.in, instances.decoder, "in"))
  ledger.externallyExposed(
    instances.encoder, PortDirection.Input, "in",
    "composition input is a canonical bounded sample block")
  ledger.externallyExposed(
    instances.decoder, PortDirection.Output, "out",
    "composition output is the exact reconstructed sample block")
  ledger.bindParentOwnedFields(
    decoder,
    instances.decoder,
    PortDirection.Output,
    "error",
    Vector(
      decoder.io.error.valid -> "error.valid",
      decoder.io.error.bits -> "error.bits"),
    "wrapper exposes the decoder malformed-stream pulse")
  private[modularhwcomp] val checkedPhysicalRoundTrip:
      CheckedPhysicalConnectionGraph = ledger.seal()

  encoder.io.in <> io.in
  io.out <> decoder.io.out
  io.error := decoder.io.error
}

/**
  * Fixed 64-bit LSB storage materialization and reconstruction. A partial
  * terminal logical word is deliberately normalized to validBits=64 because
  * eight bytes are stored; the authoritative logical length remains external.
  */
class NativeLsbStorageNormalization extends Module {
  private val instances = LsbWordByteInstanceGraphs.storageNormalizationInstances

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new LsbBitWord(64)))
    val out = Decoupled(new LsbBitWord(64))
    val serializerError = Valid(StreamStatus())
    val parserError = Valid(StreamStatus())
  })

  private val serializer = Module(new LsbWordToByteStream
      with ContractBoundModule {
    override val nativeModuleContract = instances.serializer.contract
    override val nativePhysicalFieldPaths = Map(
      (PortDirection.Output, "error") -> Vector("error.valid", "error.bits"))
  })
  private val parser = Module(new ByteStreamToLsbWord
      with ContractBoundModule {
    override val nativeModuleContract = instances.parser.contract
    override val nativePhysicalFieldPaths = Map(
      (PortDirection.Output, "error") -> Vector("error.valid", "error.bits"))
  })

  private val ledger = new ContractCheckedConnectionLedger(
    LsbWordByteInstanceGraphs.storageNormalizationIdentity,
    instances.entries)
  ledger.connect(
    ledger.bindOutput(serializer, serializer.io.out, instances.serializer, "out"),
    ledger.bindInput(parser, parser.io.in, instances.parser, "in"))
  ledger.externallyExposed(
    instances.serializer, PortDirection.Input, "in",
    "composition input is a framed physical LSB word")
  ledger.externallyExposed(
    instances.parser, PortDirection.Output, "out",
    "composition output is the reconstructed normalized physical LSB word")
  ledger.bindParentOwnedFields(
    serializer,
    instances.serializer,
    PortDirection.Output,
    "error",
    Vector(
      serializer.io.error.valid -> "error.valid",
      serializer.io.error.bits -> "error.bits"),
    "wrapper exposes malformed logical-word status")
  ledger.bindParentOwnedFields(
    parser,
    instances.parser,
    PortDirection.Output,
    "error",
    Vector(
      parser.io.error.valid -> "error.valid",
      parser.io.error.bits -> "error.bits"),
    "wrapper exposes malformed storage-byte status")
  private[modularhwcomp] val checkedPhysicalNormalization:
      CheckedPhysicalConnectionGraph = ledger.seal()

  serializer.io.in <> io.in
  io.out <> parser.io.out
  io.serializerError := serializer.io.error
  io.parserError := parser.io.error
}

object EmitNativeFloatingSortableKeyRoundTripFp32x4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new NativeFloatingSortableKeyRoundTrip(ScalarFormat.binary32, lanes = 4),
    Array("--target-dir", "build/native_floating_sortable_key_roundtrip_fp32x4"))
}

object EmitNativePackedBlockDeltaRoundTripUInt16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new NativePackedBlockDeltaRoundTrip(ScalarFormat.UInt(16), maxBlockSize = 16),
    Array("--target-dir", "build/native_packed_block_delta_roundtrip_uint16x16"))
}

object EmitNativeLsbStorageNormalization extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new NativeLsbStorageNormalization,
    Array("--target-dir", "build/native_lsb_storage_normalization"))
}
