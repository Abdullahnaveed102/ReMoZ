/*
 * ReMoZ | streamvbyte | StreamVByteValueAssembler
 *
 * - Inputs: control (StreamVByteDecodedControl), data (StreamVByteDataGroup).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reconstructs one StreamVByte value group from validated control and data.
  *
  * The two inputs deliberately remain independent: a format-level layout
  * reader may obtain all control bytes before it reaches the data region. This
  * module joins one control record with one data record atomically, verifies
  * their lengths and frame metadata, and extracts each little-endian value.
  * A malformed pair is consumed and reported without leaking an output beat.
  */
class StreamVByteValueAssembler(val valueBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteValueAssembler supports unsigned 16- or 32-bit values")

  private val groupSize = StreamVByteConstants.ValuesPerGroup
  private val payloadBits = StreamVByteConstants.MaxDataBytesPerGroup * 8

  val io = IO(new Bundle {
    val control = Flipped(Decoupled(new StreamVByteDecodedControl))
    val data    = Flipped(Decoupled(new StreamVByteDataGroup))
    val out     = Decoupled(new SampleBeat(groupSize, valueBits))
    val error   = Valid(StreamStatus())
  })

  val laneBytes = Wire(Vec(groupSize, UInt(3.W)))
  val prefixBytes = Wire(Vec(groupSize, UInt(5.W)))
  val decodedValues = Wire(Vec(groupSize, UInt(valueBits.W)))

  for (index <- 0 until groupSize) {
    val valid = index.U < io.control.bits.nValues
    laneBytes(index) := Mux(valid, io.control.bits.codes(index) +& 1.U, 0.U)
    if (index == 0) {
      prefixBytes(index) := 0.U
    } else {
      prefixBytes(index) := prefixBytes(index - 1) + laneBytes(index - 1)
    }

    val shiftedPayload = io.data.bits.payload >> (prefixBytes(index) << 3)
    val byteMask = MuxLookup(io.control.bits.codes(index), 0.U(valueBits.W),
      (0 until 4).map { code =>
        val representedBits = math.min((code + 1) * 8, valueBits)
        code.U -> ((BigInt(1) << representedBits) - 1).U(valueBits.W)
      })
    decodedValues(index) := Mux(valid,
      shiftedPayload(valueBits - 1, 0) & byteMask, 0.U)
  }

  val recomputedBytes = laneBytes.reduce(_ +& _)
  val invalidCount = io.control.bits.nValues < 1.U ||
    io.control.bits.nValues > groupSize.U
  val invalidControlBytes = io.control.bits.dataBytes < 1.U ||
    io.control.bits.dataBytes > StreamVByteConstants.MaxDataBytesPerGroup.U ||
    io.control.bits.dataBytes =/= recomputedBytes
  val partialBeforeFrameEnd =
    io.control.bits.nValues < groupSize.U && !io.control.bits.frameEnd
  val invalidUnusedCodes = (0 until groupSize).map { index =>
    index.U >= io.control.bits.nValues && io.control.bits.codes(index) =/= 0.U
  }.reduce(_ || _)
  val unsupported16BitCode =
    if (valueBits == 16) {
      (0 until groupSize).map { index =>
        index.U < io.control.bits.nValues && io.control.bits.codes(index) > 1.U
      }.reduce(_ || _)
    } else {
      false.B
    }

  val invalidDataBytes = io.data.bits.nBytes < 1.U ||
    io.data.bits.nBytes > StreamVByteConstants.MaxDataBytesPerGroup.U
  val metadataMismatch = io.control.bits.nValues =/= io.data.bits.nValues ||
    io.control.bits.frameStart =/= io.data.bits.frameStart ||
    io.control.bits.frameEnd =/= io.data.bits.frameEnd
  val lengthMismatch = io.control.bits.dataBytes =/= io.data.bits.nBytes

  val payloadMasks = (0 to StreamVByteConstants.MaxDataBytesPerGroup).map { bytes =>
    val mask = if (bytes == 0) BigInt(0) else (BigInt(1) << (bytes * 8)) - 1
    bytes.U -> mask.U(payloadBits.W)
  }
  val usedPayloadMask = MuxLookup(
    io.data.bits.nBytes, 0.U(payloadBits.W), payloadMasks)
  val nonzeroPayloadPadding =
    (io.data.bits.payload & ~usedPayloadMask).orR

  val invalidControl = invalidCount || invalidControlBytes ||
    partialBeforeFrameEnd || invalidUnusedCodes || unsupported16BitCode
  val invalidData = invalidDataBytes || nonzeroPayloadPadding
  val malformed = metadataMismatch || lengthMismatch || invalidControl || invalidData
  val pairValid = io.control.valid && io.data.valid

  io.out.valid           := pairValid && !malformed
  io.out.bits.samples    := decodedValues
  io.out.bits.nSamples   := io.control.bits.nValues
  io.out.bits.frameStart := io.control.bits.frameStart
  io.out.bits.frameEnd   := io.control.bits.frameEnd

  // A bad pair cannot be repaired by backpressure, so consume it immediately.
  val pairCanRetire = malformed || io.out.ready
  io.control.ready := io.data.valid && pairCanRetire
  io.data.ready    := io.control.valid && pairCanRetire

  io.error.valid := pairValid && malformed
  io.error.bits := Mux(metadataMismatch, StreamStatus.ProtocolViolation,
    Mux(lengthMismatch, StreamStatus.LengthMismatch,
      StreamStatus.MalformedStream))
}

/** Emits a 32-bit StreamVByte inverse value assembler for RTL inspection. */
object EmitStreamVByteValueAssembler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteValueAssembler(valueBits = 32),
    Array("--target-dir", "build/streamvbyte_value_assembler")
  )
}
