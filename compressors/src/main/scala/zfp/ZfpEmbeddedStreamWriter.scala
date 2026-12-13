/*
 * ReMoZ | zfp | ZfpEmbeddedStreamWriter
 *
 * - Input: in (ZfpInt32EmbeddedBlock).
 * - Output: out (LsbBitWord).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.protocol._

/**
  * Complete embedded-record writer before the zfp file header is introduced.
  *
  * The serializer forms each 6..136-bit record and the shared
  * reservoir packs records contiguously into 64-bit LSB-first words. Only the
  * final word may be partial; a later file boundary materializes its high zeros
  * while sharing the same reservoir with the 96-bit zfp header.
  */
class ZfpEmbeddedStreamWriter extends Module {
  import ZfpInt32EmbeddedFormat._

  private val MaxRecordBits = MaxPayloadBits + 5

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32EmbeddedBlock))
    val out = Decoupled(new LsbBitWord(64))
  })

  private val serializer = Module(new ZfpEmbeddedRecordSerializer)
  private val reservoir = Module(new LsbBitReservoirWriter(MaxRecordBits, 64))

  serializer.io.in <> io.in
  reservoir.io.in <> serializer.io.out
  io.out <> reservoir.io.out
}

object EmitZfpEmbeddedStreamWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedStreamWriter,
    Array("--target-dir", "build/zfp_embedded_stream_writer")
  )
}
