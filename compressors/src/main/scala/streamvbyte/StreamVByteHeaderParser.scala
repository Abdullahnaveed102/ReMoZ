/*
 * ReMoZ | streamvbyte | StreamVByteHeaderParser
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (StreamVByteDecodedHeader), error (StreamStatus).
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Parses and validates the fixed 16-byte project StreamVByte header.
  *
  * Reserved bytes are ignored to match the local C decoder. Magic, version,
  * element width, scalar-byte shape, and frame markers are validated before a
  * decoded header is released. Malformed input never produces an output.
  */
class StreamVByteHeaderParser(val sampleBits: Int = 32) extends Module {
  require(Seq(16, 32).contains(sampleBits),
    "StreamVByteHeaderParser supports unsigned 16- or 32-bit values")

  private val headerBytes = StreamVByteConstants.HeaderBytes

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new StreamVByteDecodedHeader)
    val error = Valid(StreamStatus())
  })

  val indexReg       = RegInit(0.U(log2Ceil(headerBytes).W))
  val sourceCountReg = RegInit(0.U(64.W))
  val outReg         = Reg(new StreamVByteDecodedHeader)
  val outValidReg    = RegInit(false.B)
  val errorValidReg  = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedSourceCount = sourceCountReg | (byte.asUInt << 56)
  val wrongMagic = (indexReg === 0.U && byte =/= 'S'.U) ||
    (indexReg === 1.U && byte =/= 'V'.U) ||
    (indexReg === 2.U && byte =/= 'B'.U) ||
    (indexReg === 3.U && byte =/= 'I'.U)
  val wrongVersion = indexReg === 4.U && byte =/= 1.U
  val wrongFormat = indexReg === 5.U && byte =/= sampleBits.U
  val wrongMarkersBeforeEnd =
    (indexReg =/= 0.U && io.in.bits.frameStart) ||
      (indexReg =/= (headerBytes - 1).U && io.in.bits.frameEnd)
  val wrongFirstMarker = indexReg === 0.U && !io.in.bits.frameStart
  val wrongFinalMarker = indexReg === (headerBytes - 1).U &&
    (io.in.bits.frameEnd =/= (completedSourceCount === 0.U))
  val malformed = wrongMagic || wrongVersion || wrongFormat ||
    wrongMarkersBeforeEnd || wrongFirstMarker || wrongFinalMarker ||
    io.in.bits.nBytes =/= 1.U

  io.in.ready    := !outValidReg
  io.out.valid   := outValidReg
  io.out.bits    := outReg
  io.error.valid := errorValidReg
  io.error.bits  := StreamStatus.MalformedStream

  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg    := false.B
    indexReg       := 0.U
    sourceCountReg := 0.U
  }

  when(io.in.fire) {
    when(malformed) {
      indexReg       := 0.U
      sourceCountReg := 0.U
      outValidReg    := false.B
      errorValidReg  := true.B
    }.otherwise {
      when(indexReg >= 8.U && indexReg <= 14.U) {
        val shift = (indexReg - 8.U) << 3
        sourceCountReg := sourceCountReg | (byte.asUInt << shift)
      }
      when(indexReg === 15.U) {
        sourceCountReg         := completedSourceCount
        outReg.elementBits     := sampleBits.U
        outReg.sourceItemCount := completedSourceCount
        outValidReg            := true.B
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

/** Emits the 32-bit StreamVByte header parser for RTL inspection. */
object EmitStreamVByteHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteHeaderParser(sampleBits = 32),
    Array("--target-dir", "build/streamvbyte_header_parser")
  )
}
