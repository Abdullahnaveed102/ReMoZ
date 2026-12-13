/*
 * ReMoZ | szx | SzxFp32FormatAdapters
 *
 * Explicit SZx block-decision to generic one-bit field adapter.
 * - Definitions: SzxFp32StateToMsbField, SzxFp32LeadingToMsbField,
 *   SzxFp32ResidualSymbolToFragment.
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util.{Cat, Decoupled, MuxLookup, Valid}
import modularhwcomp.protocol._

/**
  * Explicit SZx block-decision to generic one-bit field adapter.
  *
  * Upstream SZx writes zero for a constant block and one for a nonconstant
  * block. Frame markers come only from the authoritative BlockTag, so the
  * generic fixed-field contract remains independent of SZx.
  */
class SzxFp32StateToMsbField(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx state-map adapter block capacity must be in [1, 4096]")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzxFp32PrecisionSummary))
    val out = Decoupled(new MsbFixedFieldBeat(1))
    val error = Valid(StreamStatus())
  })

  private val constantShape =
    io.in.bits.constantBlock && io.in.bits.requiredBits === 0.U
  private val nonconstantShape =
    !io.in.bits.constantBlock &&
      io.in.bits.requiredBits >= 9.U &&
      io.in.bits.requiredBits <= 32.U
  private val validRecord =
    io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success &&
      io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U &&
      (constantShape || nonconstantShape)

  io.out.valid := io.in.valid && validRecord
  io.out.bits.value := !io.in.bits.constantBlock
  io.out.bits.frameStart := io.in.bits.tag.blockIndex === 0.U
  io.out.bits.frameEnd := io.in.bits.tag.lastBlock
  io.in.ready := Mux(validRecord, io.out.ready, true.B)

  io.error.valid := io.in.valid && io.in.ready && !validRecord
  io.error.bits := StreamStatus.ProtocolViolation
}

/**
  * Explicit SZx residual-symbol to generic two-bit leading-count adapter.
  *
  * One field is emitted per source sample. Position and itemCount determine
  * block-local markers; the reusable serializer is unaware of SZx semantics.
  */
class SzxFp32LeadingToMsbField(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx leading-map adapter capacity must be in [1, 4096]")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new SzxFp32ResidualSymbol(maxBlockSize)))
    val out = Decoupled(new MsbFixedFieldBeat(2))
    val error = Valid(StreamStatus())
  })

  private val requiredBytesValid =
    io.in.bits.requiredBytes >= 2.U &&
      io.in.bits.requiredBytes <= 4.U
  private val reusedBytes = Mux(
    io.in.bits.leadingBytes > io.in.bits.requiredBytes,
    io.in.bits.requiredBytes,
    io.in.bits.leadingBytes
  )
  private val validRecord =
    io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success &&
      io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U &&
      io.in.bits.position < io.in.bits.tag.itemCount &&
      requiredBytesValid &&
      io.in.bits.transmittedBytes ===
        (io.in.bits.requiredBytes - reusedBytes)

  io.out.valid := io.in.valid && validRecord
  io.out.bits.value := io.in.bits.leadingBytes
  io.out.bits.frameStart := io.in.bits.position === 0.U
  io.out.bits.frameEnd :=
    io.in.bits.position +& 1.U === io.in.bits.tag.itemCount
  io.in.ready := Mux(validRecord, io.out.ready, true.B)

  io.error.valid := io.in.valid && io.in.ready && !validRecord
  io.error.bits := StreamStatus.ProtocolViolation
}

/**
  * Exact atomic bridge from an encoder symbol to the decoder fragment record.
  *
  * Upstream SZx writes residual bytes from the least-addressed retained byte
  * toward the most-significant byte. This adapter places those bytes in
  * successive low lanes and zeroes every unused lane, exactly matching the
  * strict reciprocal fragment contract. Actual stream emission remains a
  * separate format stage.
  */
class SzxFp32ResidualSymbolToFragment(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx residual-fragment adapter capacity must be in [1, 4096]")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new SzxFp32ResidualSymbol(maxBlockSize)))
    val out = Decoupled(
      new SzxFp32ResidualFragment(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  private val requiredBytesValid =
    io.in.bits.requiredBytes >= 2.U &&
      io.in.bits.requiredBytes <= 4.U
  private val reusedBytes = Mux(
    io.in.bits.leadingBytes > io.in.bits.requiredBytes,
    io.in.bits.requiredBytes,
    io.in.bits.leadingBytes
  )
  private val expectedTransmitted =
    io.in.bits.requiredBytes - reusedBytes
  private val validRecord =
    io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success &&
      io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U &&
      io.in.bits.position < io.in.bits.tag.itemCount &&
      requiredBytesValid &&
      io.in.bits.transmittedBytes === expectedTransmitted

  private val startByte = 4.U(3.W) - io.in.bits.requiredBytes
  private val packedBytes = Wire(Vec(4, UInt(8.W)))
  for (outputIndex <- 0 until 4) {
    val sourceIndex = startByte + outputIndex.U
    val selected = MuxLookup(sourceIndex, 0.U, Seq(
      0.U -> io.in.bits.truncatedWord(7, 0),
      1.U -> io.in.bits.truncatedWord(15, 8),
      2.U -> io.in.bits.truncatedWord(23, 16),
      3.U -> io.in.bits.truncatedWord(31, 24)
    ))
    packedBytes(outputIndex) := Mux(
      outputIndex.U < io.in.bits.transmittedBytes,
      selected,
      0.U
    )
  }

  io.out.valid := io.in.valid && validRecord
  io.out.bits.tag := io.in.bits.tag
  io.out.bits.position := io.in.bits.position
  io.out.bits.requiredBytes := io.in.bits.requiredBytes
  io.out.bits.leadingBytes := io.in.bits.leadingBytes
  io.out.bits.transmittedBytes := io.in.bits.transmittedBytes
  io.out.bits.residualBytes := Cat(packedBytes.reverse)
  io.in.ready := Mux(validRecord, io.out.ready, true.B)

  io.error.valid := io.in.valid && io.in.ready && !validRecord
  io.error.bits := StreamStatus.ProtocolViolation
}
