/*
 * ReMoZ | characterization | ReusableCoreCharacterizationEmitters
 *
 * Canonical production-relevant elaboration points for reusable-core closure.
 * - RTL emitters: EmitReusableBlockCollectorUInt16x64,
 *   EmitReusableBlockExpanderUInt16x64, EmitReusableBlockSchedulerUInt16x64.
 */

package modularhwcomp.characterization

import chisel3._
import modularhwcomp.adapters._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking._
import modularhwcomp.coding._
import modularhwcomp.infrastructure._
import modularhwcomp.prediction._
import modularhwcomp.quantization._
import modularhwcomp.statistics._

/**
  * Canonical production-relevant elaboration points for reusable-core closure.
  *
  * These objects add no hardware behavior. They make parameter choices explicit
  * so standalone Vivado measurements can be reproduced and compared without
  * confusing a tiny unit-test configuration with a selected codec instance.
  * UInt16/64-item blocks match the first representative-frame deployment;
  * entropy capacities match the selected 4,096-item bounded formats.
  */
private object ReusableCoreEmit {
  def apply(gen: => RawModule, target: String): Unit =
    (new chisel3.stage.ChiselStage).emitVerilog(
      gen,
      Array("--target-dir", s"build/reusable_characterization/$target")
    )
}

object EmitReusableBlockCollectorUInt16x64 extends App {
  ReusableCoreEmit(new BlockCollector(16, 64), "block_collector_uint16x64")
}

object EmitReusableBlockExpanderUInt16x64 extends App {
  ReusableCoreEmit(new BlockExpander(16, 64), "block_expander_uint16x64")
}

object EmitReusableBlockSchedulerUInt16x64 extends App {
  ReusableCoreEmit(new BlockScheduler(16, 64), "block_scheduler_uint16x64")
}

object EmitReusableBitWidthDetectorUInt16x64 extends App {
  ReusableCoreEmit(new BitWidthDetector(16, 64), "bit_width_detector_uint16x64")
}

object EmitReusableSequentialBlockMinMaxUInt16x64 extends App {
  ReusableCoreEmit(
    new SequentialBlockMinMax(16, 64, signedData = false),
    "sequential_block_min_max_uint16x64"
  )
}

object EmitReusableBlockDeltaZigZagEncoderUInt16x64 extends App {
  ReusableCoreEmit(
    new BlockDeltaZigZagEncoder(16, 64, signedData = false),
    "block_delta_zigzag_encoder_uint16x64"
  )
}

object EmitReusableBlockOffsetDecoderUInt16x64 extends App {
  ReusableCoreEmit(new BlockOffsetDecoder(16, 64), "block_offset_decoder_uint16x64")
}

object EmitReusableBlockOffsetEncoderUInt16x64 extends App {
  ReusableCoreEmit(new BlockOffsetEncoder(16, 64), "block_offset_encoder_uint16x64")
}

object EmitReusableSparseHuffmanArtifacts4096x128 extends App {
  ReusableCoreEmit(
    new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 32,
      useParentTableConverter = true
    ),
    "sparse_huffman_artifacts_4096x128"
  )
}

object EmitReusableSparseHuffmanArtifacts4096x128Scan4 extends App {
  ReusableCoreEmit(
    new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 32,
      useParentTableConverter = true,
      scanWidth = 4
    ),
    "sparse_huffman_artifacts_4096x128_scan4"
  )
}

object EmitReusableSparseHuffmanArtifacts4096x128Scan8 extends App {
  ReusableCoreEmit(
    new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 32,
      useParentTableConverter = true,
      scanWidth = 8
    ),
    "sparse_huffman_artifacts_4096x128_scan8"
  )
}

object EmitReusableSparseHuffmanArtifacts4096x128Scan16 extends App {
  ReusableCoreEmit(
    new BoundedSparseHuffmanBuildArtifactBuilderIterativeValidated(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 32,
      useParentTableConverter = true,
      scanWidth = 16
    ),
    "sparse_huffman_artifacts_4096x128_scan16"
  )
}

object EmitReusableSparseHistogramIterative4096x128 extends App {
  ReusableCoreEmit(
    new BoundedSparseSymbolHistogramIterative(16, 4096, 128),
    "sparse_histogram_iterative_4096x128"
  )
}

object EmitReusableFramedMsbEntropyBitToByte65536 extends App {
  ReusableCoreEmit(
    new FramedMsbEntropyBitToByte(65536),
    "framed_msb_entropy_bit_to_byte_65536"
  )
}

object EmitReusableLsbBitReservoirReader64 extends App {
  ReusableCoreEmit(new LsbBitReservoirReader(64, 64), "lsb_bit_reservoir_reader_64")
}

object EmitReusableLsbBitReservoirWriter136 extends App {
  ReusableCoreEmit(new LsbBitReservoirWriter(136, 64), "lsb_bit_reservoir_writer_136")
}

object EmitReusableMsbEntropyBitToByte131072 extends App {
  ReusableCoreEmit(new MsbEntropyBitToByte(131072), "msb_entropy_bit_to_byte_131072")
}

object EmitReusableSerialFixedWidthUnpackerUInt16x64 extends App {
  ReusableCoreEmit(
    new SerialFixedWidthBlockUnpacker(16, 64),
    "serial_fixed_width_unpacker_uint16x64"
  )
}

object EmitReusableSparseEntropyBitCount4096x128 extends App {
  ReusableCoreEmit(
    new SparseHuffmanEntropyBitCount(16, 4096, 128, 32),
    "sparse_entropy_bit_count_4096x128"
  )
}

object EmitReusableSparseEntropyBitCountAddressedUInt16x4096x128 extends App {
  ReusableCoreEmit(
    new SparseHuffmanEntropyBitCountAddressed(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 32,
      metadataBits = 32
    ),
    "sparse_entropy_bit_count_addressed_uint16_4096x128"
  )
}

object EmitReusableSparseArtifactStoredEntropyCounterUInt16x4096x128 extends App {
  ReusableCoreEmit(
    new SparseHuffmanArtifactStoredEntropyCounter(
      symbolBits = 16,
      maxFrameSymbols = 4096,
      maxEntries = 128,
      maxCodeBits = 32,
      metadataBits = 32,
      useExplicitBlockRam = true
    ),
    "sparse_artifact_stored_entropy_counter_uint16_4096x128"
  )
}

object EmitReusableUleb128Decoder33 extends App {
  ReusableCoreEmit(new Uleb128Decoder(33), "uleb128_decoder_33")
}

object EmitReusableUleb128Encoder33 extends App {
  ReusableCoreEmit(new Uleb128Encoder(33), "uleb128_encoder_33")
}

object EmitReusableZigZagDecoder33 extends App {
  ReusableCoreEmit(new ZigZagDecoder(33), "zigzag_decoder_33")
}

object EmitReusableZigZagEncoder33 extends App {
  ReusableCoreEmit(new ZigZagEncoder(33), "zigzag_encoder_33")
}

object EmitReusableAddressedByteStore4096 extends App {
  ReusableCoreEmit(
    new AddressedByteStore(4096, useBlockRam = true),
    "addressed_byte_store_bram_4096"
  )
}

object EmitReusableElasticBuffer256 extends App {
  ReusableCoreEmit(
    new ElasticBuffer(UInt(256.W), entries = 2, isolateReady = true),
    "elastic_buffer_256"
  )
}

object EmitReusableDeltaDecoder32 extends App {
  ReusableCoreEmit(new DeltaDecoder(32), "delta_decoder_32")
}

object EmitReusableDeltaEncoder32 extends App {
  ReusableCoreEmit(new DeltaEncoder(32), "delta_encoder_32")
}

object EmitReusableBankedBlockStepDequantizerUInt16x64 extends App {
  ReusableCoreEmit(
    new BankedBlockStepDequantizer(16, 64, 8),
    "banked_block_step_dequantizer_uint16x64"
  )
}

object EmitReusableIterativeUnsignedDivider32 extends App {
  ReusableCoreEmit(new IterativeUnsignedDivider(32), "iterative_unsigned_divider_32")
}

object EmitReusableParallelBlockStepQuantizerUInt16x64 extends App {
  ReusableCoreEmit(
    new ParallelIterativeBlockStepQuantizer(16, 64, 8),
    "parallel_block_step_quantizer_uint16x64"
  )
}

object EmitReusableBytePacker4 extends App {
  ReusableCoreEmit(new BytePacker(4), "byte_packer_4")
}

object EmitReusableByteStreamToLsbWord extends App {
  ReusableCoreEmit(new ByteStreamToLsbWord, "byte_stream_to_lsb_word")
}

object EmitReusableByteUnpacker4 extends App {
  ReusableCoreEmit(new ByteUnpacker(4), "byte_unpacker_4")
}
/** Low-width endpoint for bounded ByteUnpacker parameter qualification. */
object EmitReusableByteUnpacker2 extends App {
  ReusableCoreEmit(new ByteUnpacker(2), "byte_unpacker_2")
}

/** High-width endpoint for bounded ByteUnpacker parameter qualification. */
object EmitReusableByteUnpacker8 extends App {
  ReusableCoreEmit(new ByteUnpacker(8), "byte_unpacker_8")
}

object EmitReusableFixedInt32Parser4096 extends App {
  ReusableCoreEmit(new FixedInt32LittleEndianParser(4096), "fixed_int32_parser_4096")
}

object EmitReusableFixedInt32Serializer4096 extends App {
  ReusableCoreEmit(
    new FixedInt32LittleEndianSerializer(4096),
    "fixed_int32_serializer_4096"
  )
}

object EmitReusableLsbWordToByteStream extends App {
  ReusableCoreEmit(new LsbWordToByteStream, "lsb_word_to_byte_stream")
}

object EmitReusablePositiveBinary64ToUInt32 extends App {
  ReusableCoreEmit(new PositiveBinary64ToUInt32, "positive_binary64_to_uint32")
}

object EmitReusablePositiveUInt32ToBinary64 extends App {
  ReusableCoreEmit(new PositiveUInt32ToBinary64, "positive_uint32_to_binary64")
}

object EmitReusableScalarParserUInt16 extends App {
  ReusableCoreEmit(new ScalarSampleLittleEndianParser(16), "scalar_parser_uint16")
}

object EmitReusableScalarSerializerUInt16 extends App {
  ReusableCoreEmit(new ScalarSampleLittleEndianSerializer(16), "scalar_serializer_uint16")
}

/** Typed exact binary16 boundary selected by the stored-bit LZ4 composition. */
object EmitReusableScalarFormatParserBinary16 extends App {
  ReusableCoreEmit(
    new ScalarFormatLittleEndianParser(ScalarFormat.binary16),
    "scalar_format_parser_binary16"
  )
}

/** Typed exact binary16 boundary selected by the stored-bit LZ4 composition. */
object EmitReusableScalarFormatSerializerBinary16 extends App {
  ReusableCoreEmit(
    new ScalarFormatLittleEndianSerializer(ScalarFormat.binary16),
    "scalar_format_serializer_binary16"
  )
}

/** Final accepted-sample monitor selected by the stored-bit LZ4 composition. */
object EmitReusableFramedSampleGuardBinary16 extends App {
  ReusableCoreEmit(
    new FramedSampleGuard(ScalarFormat.binary16, lanes = 1),
    "framed_sample_guard_binary16"
  )
}

/** Shared scalar/byte lifecycle selected by both typed LZ4 and Snappy. */
object EmitReusableStoredBitCodecRoundTripControllerBinary16 extends App {
  ReusableCoreEmit(
    new StoredBitCodecRoundTripController(ScalarFormat.binary16, 4096),
    "stored_bit_codec_round_trip_controller_binary16"
  )
}
