/*
 * ReMoZ | adapters | FloatingSortableKey
 *
 * Exact stored-bit mapping between selected floating representations and an unsigned
 * sortable key.
 * - Methods: parameters, requireParameters, encodeStoredBits.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat

/**
  * Exact stored-bit mapping between selected floating representations and an
  * unsigned sortable key.
  *
  * This adapter does not perform floating-point arithmetic. For a source word
  * `x`, encoding complements every bit when the sign bit is one and otherwise
  * toggles only the sign bit. Decoding selects the inverse operation from the
  * key's most-significant bit. The mapping is therefore a bijection over every
  * stored pattern, including signed zeros, infinities, and every NaN payload.
  * Unsigned key order matches numeric order for finite values; no IEEE NaN
  * `totalOrder` claim is made.
  */
object FloatingSortableKey {
  val binary16KeyFormat: ScalarFormat.Opaque = ScalarFormat.Opaque(
    16,
    "modularhwcomp.floating-sortable-key.ieee-binary16"
  )
  val bfloat16KeyFormat: ScalarFormat.Opaque = ScalarFormat.Opaque(
    16,
    "modularhwcomp.floating-sortable-key.bfloat16"
  )
  val binary32KeyFormat: ScalarFormat.Opaque = ScalarFormat.Opaque(
    32,
    "modularhwcomp.floating-sortable-key.ieee-binary32"
  )

  /** Immutable source/key relationship selected at elaboration time. */
  final class Parameters private[adapters] (
      val sourceFormat: ScalarFormat,
      val width: Int,
      val keyFormat: ScalarFormat.Opaque
  ) {
    override def equals(other: Any): Boolean = other match {
      case that: Parameters =>
        sourceFormat == that.sourceFormat &&
          width == that.width && keyFormat == that.keyFormat
      case _ => false
    }

    override def hashCode(): Int = (sourceFormat, width, keyFormat).hashCode()
  }

  private val binary16Parameters =
    new Parameters(ScalarFormat.binary16, 16, binary16KeyFormat)
  private val bfloat16Parameters =
    new Parameters(ScalarFormat.BFloat16, 16, bfloat16KeyFormat)
  private val binary32Parameters =
    new Parameters(ScalarFormat.binary32, 32, binary32KeyFormat)

  /**
    * Resolve exactly the three audited source formats.
    *
    * Binary64, custom IEEE layouts, integers, fixed-point values, opaque
    * records, and null are rejected instead of being silently reinterpreted.
    */
  def parameters(format: ScalarFormat): Either[String, Parameters] =
    Option(format) match {
      case None => Left("floating sortable-key source format cannot be null")
      case Some(value) if value == ScalarFormat.binary16 =>
        Right(binary16Parameters)
      case Some(ScalarFormat.BFloat16) => Right(bfloat16Parameters)
      case Some(value) if value == ScalarFormat.binary32 =>
        Right(binary32Parameters)
      case Some(other) =>
        Left(
          s"floating sortable-key adapter supports only ieee-binary16, " +
            s"bfloat16, or ieee-binary32, not ${other.canonicalName}"
        )
    }

  /** Elaboration helper used by the RTL modules and native contracts. */
  def requireParameters(format: ScalarFormat): Parameters =
    parameters(format) match {
      case Right(value) => value
      case Left(message) => throw new IllegalArgumentException(message)
    }

  private def checkedPattern(
      pattern: BigInt,
      format: ScalarFormat,
      label: String
  ): (BigInt, Parameters) = {
    val selected = requireParameters(format)
    if (pattern == null)
      throw new IllegalArgumentException(s"$label cannot be null")
    val limit = BigInt(1) << selected.width
    if (pattern < 0 || pattern >= limit)
      throw new IllegalArgumentException(
        s"$label must fit exactly in ${selected.width} unsigned stored bits"
      )
    (pattern, selected)
  }

  /** Pure-Scala reference for the exact RTL encoder formula. */
  def encodeStoredBits(
      storedBits: BigInt,
      format: ScalarFormat
  ): BigInt = {
    val (bits, selected) = checkedPattern(storedBits, format, "stored bits")
    val signMask = BigInt(1) << (selected.width - 1)
    val valueMask = (BigInt(1) << selected.width) - 1
    if ((bits & signMask) != 0) (~bits) & valueMask
    else bits ^ signMask
  }

  /** Pure-Scala reference for the exact RTL decoder formula. */
  def decodeStoredBits(
      sortableKey: BigInt,
      format: ScalarFormat
  ): BigInt = {
    val (key, selected) = checkedPattern(sortableKey, format, "sortable key")
    val signMask = BigInt(1) << (selected.width - 1)
    val valueMask = (BigInt(1) << selected.width) - 1
    if ((key & signMask) != 0) key ^ signMask
    else (~key) & valueMask
  }

  private[modularhwcomp] def encodeUInt(bits: UInt, width: Int): UInt = {
    val signMask = (BigInt(1) << (width - 1)).U(width.W)
    Mux(bits(width - 1), ~bits, bits ^ signMask)
  }

  private[modularhwcomp] def decodeUInt(key: UInt, width: Int): UInt = {
    val signMask = (BigInt(1) << (width - 1)).U(width.W)
    Mux(key(width - 1), key ^ signMask, ~key)
  }
}

/** Stateless, one-for-one exact stored-bit to sortable-key adapter. */
class FloatingSortableKeyEncoder(val scalarFormat: ScalarFormat) extends Module {
  private val selected = FloatingSortableKey.requireParameters(scalarFormat)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(selected.width.W)))
    val out = Decoupled(UInt(selected.width.W))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits := FloatingSortableKey.encodeUInt(io.in.bits, selected.width)
}

/** Stateless exact inverse of [[FloatingSortableKeyEncoder]]. */
class FloatingSortableKeyDecoder(val scalarFormat: ScalarFormat) extends Module {
  private val selected = FloatingSortableKey.requireParameters(scalarFormat)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(selected.width.W)))
    val out = Decoupled(UInt(selected.width.W))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits := FloatingSortableKey.decodeUInt(io.in.bits, selected.width)
}

object EmitFloatingSortableKeyEncoderBinary16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSortableKeyEncoder(ScalarFormat.binary16),
    Array("--target-dir", "build/floating_sortable_key_encoder_binary16")
  )
}

object EmitFloatingSortableKeyDecoderBinary16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSortableKeyDecoder(ScalarFormat.binary16),
    Array("--target-dir", "build/floating_sortable_key_decoder_binary16")
  )
}

object EmitFloatingSortableKeyEncoderBinary32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSortableKeyEncoder(ScalarFormat.binary32),
    Array("--target-dir", "build/floating_sortable_key_encoder_binary32")
  )
}

object EmitFloatingSortableKeyDecoderBinary32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingSortableKeyDecoder(ScalarFormat.binary32),
    Array("--target-dir", "build/floating_sortable_key_decoder_binary32")
  )
}
