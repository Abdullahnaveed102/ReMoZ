/*
 * ReMoZ | adapters | RawBlockBinary32NumericView
 *
 * - Input: in (RawBlockArtifactReadResponse).
 * - Output: out (RawBlockArtifactReadResponse).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.Decoupled
import modularhwcomp.protocol.RawBlockArtifactReadResponse

/**
  * Zero-arithmetic semantic adapter for an addressed binary32 raw-store response.
  *
  * The generic artifact owner deliberately treats stored patterns as opaque.
  * Floating arithmetic must not silently reinterpret that boundary, so this
  * explicit adapter publishes the same physical ready/valid record as binary32
  * numeric data. Every bit and all block/address metadata remain unchanged.
  */
class RawBlockBinary32NumericView(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 raw numeric-view capacity must be in [1, 4096]")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize)))
    val out = Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize))
  })

  io.out.valid := io.in.valid
  io.out.bits := io.in.bits
  io.in.ready := io.out.ready
}

object EmitRawBlockBinary32NumericView128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RawBlockBinary32NumericView(128),
    Array("--target-dir", "build/raw_block_binary32_numeric_view_128")
  )
}
