/*
 * ReMoZ | shared / qualification | TypedQualificationEmitters
 *
 * Generate Verilog for the typed encoder and decoder configurations.
 * - Use the matching top for the codec, datatype and direction.
 */

package modularhwcomp.pipelines.qualification

import chisel3.RawModule
import chisel3.stage.ChiselStage
import modularhwcomp.api.ScalarFormat
import modularhwcomp.pipelines.blockdeltapack.{
  BlockDeltaPackCompressor,
  BlockDeltaPackDecompressor
}
import modularhwcomp.pipelines.blockoffsethuffman.{
  BlockOffsetHuffmanCompressor,
  BlockOffsetHuffmanDecompressor
}
import modularhwcomp.pipelines.lz4.Lz4StoredBitRoundTrip
import modularhwcomp.pipelines.predictiveescapehuffman.{
  PredictiveEscapeHuffmanCompressorAddressed,
  PredictiveEscapeHuffmanDecompressorAddressed
}
import modularhwcomp.pipelines.quantizedsparsemap.{
  QuantizedSparseMapSimpleIntCompressor,
  QuantizedSparseMapSimpleIntDecompressor
}
import modularhwcomp.pipelines.snappy.SnappyStoredBitRoundTrip
import modularhwcomp.pipelines.sparsemap.{
  SparseMapSimpleIntCompressor,
  SparseMapSimpleIntDecompressor
}

/**
  * Emitters for complete datatype profiles that share the selected production
  * codec graphs.  These objects do not introduce alternate algorithms: they
  * bind scalar width/signedness (or an exact stored-bit ScalarFormat) at
  * elaboration so each functional profile can receive its own V80 evidence.
  */
private object TypedQualificationEmit {
  def apply(module: => RawModule, directory: String): Unit =
    (new ChiselStage).emitVerilog(
      module, Array("--target-dir", s"build/typed_qualification/$directory"))
}

object EmitLz4StoredBitUInt8 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.UInt(8), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_uint8")
}
object EmitLz4StoredBitSInt8 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.SInt(8), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_sint8")
}
object EmitLz4StoredBitUInt16 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.UInt(16), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_uint16")
}
object EmitLz4StoredBitSInt16 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.SInt(16), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_sint16")
}
object EmitLz4StoredBitUInt32 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.UInt(32), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_uint32")
}
object EmitLz4StoredBitSInt32 extends App {
  TypedQualificationEmit(new Lz4StoredBitRoundTrip(
    ScalarFormat.SInt(32), 4096, 8, 4096, 4,
    useProductionStorage = true), "lz4_stored_bit_sint32")
}

object EmitSnappyStoredBitUInt8 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.UInt(8), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_uint8")
}
object EmitSnappyStoredBitSInt8 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.SInt(8), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_sint8")
}
object EmitSnappyStoredBitUInt16 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.UInt(16), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_uint16")
}
object EmitSnappyStoredBitSInt16 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.SInt(16), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_sint16")
}
object EmitSnappyStoredBitUInt32 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.UInt(32), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_uint32")
}
object EmitSnappyStoredBitSInt32 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.SInt(32), 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_sint32")
}
object EmitSnappyStoredBitBFloat16 extends App {
  TypedQualificationEmit(new SnappyStoredBitRoundTrip(
    ScalarFormat.BFloat16, 4096, 8, 4096, 4,
    useProductionStorage = true), "snappy_stored_bit_bfloat16")
}

object EmitSparseMapUInt8Compressor extends App {
  TypedQualificationEmit(new SparseMapSimpleIntCompressor(8, 64, 4),
    "sparse_map_uint8_compressor")
}
object EmitSparseMapUInt8Decompressor extends App {
  TypedQualificationEmit(new SparseMapSimpleIntDecompressor(8, 64, 4),
    "sparse_map_uint8_decompressor")
}
object EmitSparseMapUInt32Compressor extends App {
  TypedQualificationEmit(new SparseMapSimpleIntCompressor(32, 64, 4),
    "sparse_map_uint32_compressor")
}
object EmitSparseMapUInt32Decompressor extends App {
  TypedQualificationEmit(new SparseMapSimpleIntDecompressor(32, 64, 4),
    "sparse_map_uint32_decompressor")
}

private object BdpProfile {
  def compressor(bits: Int, signed: Boolean): RawModule =
    new BlockDeltaPackCompressor(bits, 64, 4, signed)
  def inverse(bits: Int, signed: Boolean): RawModule =
    new BlockDeltaPackDecompressor(bits, 64, 4, signed)
}
object EmitBdpUInt8Compressor extends App {
  TypedQualificationEmit(BdpProfile.compressor(8, false),
    "bdp_uint8_compressor")
}
object EmitBdpUInt8Decompressor extends App {
  TypedQualificationEmit(BdpProfile.inverse(8, false),
    "bdp_uint8_decompressor")
}
object EmitBdpSInt8Compressor extends App {
  TypedQualificationEmit(BdpProfile.compressor(8, true),
    "bdp_sint8_compressor")
}
object EmitBdpSInt8Decompressor extends App {
  TypedQualificationEmit(BdpProfile.inverse(8, true),
    "bdp_sint8_decompressor")
}
object EmitBdpUInt32Compressor extends App {
  TypedQualificationEmit(BdpProfile.compressor(32, false),
    "bdp_uint32_compressor")
}
object EmitBdpUInt32Decompressor extends App {
  TypedQualificationEmit(BdpProfile.inverse(32, false),
    "bdp_uint32_decompressor")
}
object EmitBdpSInt32Compressor extends App {
  TypedQualificationEmit(BdpProfile.compressor(32, true),
    "bdp_sint32_compressor")
}
object EmitBdpSInt32Decompressor extends App {
  TypedQualificationEmit(BdpProfile.inverse(32, true),
    "bdp_sint32_decompressor")
}

private object BohProfile {
  // The 32-bit publication profile bounds the explicit Huffman alphabet at
  // 32 leaves. Higher-diversity frames still use BOH's exact raw fallback, so
  // this reduces wide codebook congestion without changing losslessness or
  // the compressed byte format accepted by the 128-leaf inverse.
  private def compressorLeaves(bits: Int): Int =
    if (bits == 32) 32 else 128

  def compressor(bits: Int, signed: Boolean): RawModule =
    new BlockOffsetHuffmanCompressor(
      bits, 4096, 64, compressorLeaves(bits), 32, 4, signed,
      true, true, true, true)
  def inverse(bits: Int, signed: Boolean): RawModule =
    new BlockOffsetHuffmanDecompressor(
      bits, 4096, 64, 128, 32, 4, signed, true)
}
object EmitBohUInt8Compressor extends App {
  TypedQualificationEmit(BohProfile.compressor(8, false),
    "boh_uint8_compressor")
}
object EmitBohUInt8Decompressor extends App {
  TypedQualificationEmit(BohProfile.inverse(8, false),
    "boh_uint8_decompressor")
}
object EmitBohSInt8Compressor extends App {
  TypedQualificationEmit(BohProfile.compressor(8, true),
    "boh_sint8_compressor")
}
object EmitBohSInt8Decompressor extends App {
  TypedQualificationEmit(BohProfile.inverse(8, true),
    "boh_sint8_decompressor")
}
object EmitBohSInt16Compressor extends App {
  TypedQualificationEmit(BohProfile.compressor(16, true),
    "boh_sint16_compressor")
}
object EmitBohSInt16Decompressor extends App {
  TypedQualificationEmit(BohProfile.inverse(16, true),
    "boh_sint16_decompressor")
}
object EmitBohUInt32Compressor extends App {
  TypedQualificationEmit(BohProfile.compressor(32, false),
    "boh_uint32_compressor")
}
object EmitBohUInt32Decompressor extends App {
  TypedQualificationEmit(BohProfile.inverse(32, false),
    "boh_uint32_decompressor")
}
object EmitBohSInt32Compressor extends App {
  TypedQualificationEmit(BohProfile.compressor(32, true),
    "boh_sint32_compressor")
}
object EmitBohSInt32Decompressor extends App {
  TypedQualificationEmit(BohProfile.inverse(32, true),
    "boh_sint32_decompressor")
}

private object QsmProfile {
  def compressor(bits: Int): RawModule =
    new QuantizedSparseMapSimpleIntCompressor(bits, 64, 4, 8)
  def inverse(bits: Int): RawModule =
    new QuantizedSparseMapSimpleIntDecompressor(bits, 64, 4, 4)
}
object EmitQsmUInt8Compressor extends App {
  TypedQualificationEmit(QsmProfile.compressor(8), "qsm_uint8_compressor")
}
object EmitQsmUInt8Decompressor extends App {
  TypedQualificationEmit(QsmProfile.inverse(8), "qsm_uint8_decompressor")
}
object EmitQsmUInt32Compressor extends App {
  TypedQualificationEmit(QsmProfile.compressor(32), "qsm_uint32_compressor")
}
object EmitQsmUInt32Decompressor extends App {
  TypedQualificationEmit(QsmProfile.inverse(32), "qsm_uint32_decompressor")
}

private object PehProfile {
  def compressor(bits: Int, signed: Boolean): RawModule =
    new PredictiveEscapeHuffmanCompressorAddressed(
      bits, signed, 4096, 128, 127, 1, 721, true, false,
      if (bits == 16) 3 else 2, true, true, false)
  def inverse(bits: Int, signed: Boolean): RawModule =
    new PredictiveEscapeHuffmanDecompressorAddressed(
      bits, signed, 4096, 128, 127, 1, true)
}
object EmitPehUInt8Compressor extends App {
  TypedQualificationEmit(PehProfile.compressor(8, false),
    "peh_uint8_compressor")
}
object EmitPehUInt8Decompressor extends App {
  TypedQualificationEmit(PehProfile.inverse(8, false),
    "peh_uint8_decompressor")
}
object EmitPehSInt8Compressor extends App {
  TypedQualificationEmit(PehProfile.compressor(8, true),
    "peh_sint8_compressor")
}
object EmitPehSInt8Decompressor extends App {
  TypedQualificationEmit(PehProfile.inverse(8, true),
    "peh_sint8_decompressor")
}
object EmitPehSInt16Compressor extends App {
  TypedQualificationEmit(PehProfile.compressor(16, true),
    "peh_sint16_compressor")
}
object EmitPehSInt16Decompressor extends App {
  TypedQualificationEmit(PehProfile.inverse(16, true),
    "peh_sint16_decompressor")
}
object EmitPehUInt32Compressor extends App {
  TypedQualificationEmit(PehProfile.compressor(32, false),
    "peh_uint32_compressor")
}
object EmitPehUInt32Decompressor extends App {
  TypedQualificationEmit(PehProfile.inverse(32, false),
    "peh_uint32_decompressor")
}
object EmitPehSInt32Compressor extends App {
  TypedQualificationEmit(PehProfile.compressor(32, true),
    "peh_sint32_compressor")
}
object EmitPehSInt32Decompressor extends App {
  TypedQualificationEmit(PehProfile.inverse(32, true),
    "peh_sint32_decompressor")
}
