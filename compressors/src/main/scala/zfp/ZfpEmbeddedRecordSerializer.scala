/*
 * ReMoZ | zfp | ZfpEmbeddedRecordSerializer
 *
 * - Input: in (ZfpInt32EmbeddedBlock).
 * - Output: out (LsbBitField).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts one bounded embedded block into its exact physical zfp bit field.
  *
  * The five-bit precision code is earliest and therefore occupies data bits
  * 4:0. The embedded payload follows at bit five. No alignment is introduced
  * between records; the downstream reservoir owns all word boundaries.
  */
class ZfpEmbeddedRecordSerializer extends Module {
  import ZfpInt32EmbeddedFormat._

  private val MaxRecordBits = MaxPayloadBits + 5

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32EmbeddedBlock))
    val out = Decoupled(new LsbBitField(MaxRecordBits))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.data := Cat(io.in.bits.payload, io.in.bits.precisionCode)
  io.out.bits.bitCount := io.in.bits.payloadBitCount + 5.U
  io.out.bits.frameStart := io.in.bits.tag.blockIndex === 0.U
  io.out.bits.frameEnd := io.in.bits.tag.lastBlock

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= 4.U,
      "ZfpEmbeddedRecordSerializer: itemCount must be one through four")
    assert(io.in.bits.payloadBitCount >= 1.U &&
      io.in.bits.payloadBitCount <= MaxPayloadBits.U,
      "ZfpEmbeddedRecordSerializer: payload count is outside one through 131")
    assert((io.in.bits.payload >> io.in.bits.payloadBitCount) === 0.U,
      "ZfpEmbeddedRecordSerializer: unused payload bits must be zero")
  }
}

object EmitZfpEmbeddedRecordSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedRecordSerializer,
    Array("--target-dir", "build/zfp_embedded_record_serializer")
  )
}
