/*
 * ReMoZ | szx | SzxFp32ResidualRoundTrip
 *
 * - Inputs: cfg (SzxFp32ResidualBlockConfig), in (RawBlockArtifactReadResponse).
 * - Outputs: out (SzxFp32ReconstructedSample), error (StreamStatus).
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  DecoupledFork2,
  RawBlockBinary32NumericView
}
import modularhwcomp.protocol._

/**
  * Connected genuine-SZx binary32 residual compressor/inverse slice.
  *
  * One retained block configuration is atomically delivered to the encoder and
  * decoder with the reusable decoupled fork. Opaque raw-store responses cross
  * the explicit binary32 numeric-view adapter, and encoded symbols cross the
  * exact SZx symbol-to-fragment format boundary before reconstruction. This is
  * a validation/characterization slice, not the complete blocked stream codec.
  */
class SzxFp32ResidualRoundTrip(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx residual round-trip capacity must be in [1, 4096]")

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new SzxFp32ResidualBlockConfig(maxBlockSize)))
    val in = Flipped(Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize)))
    val out = Decoupled(
      new SzxFp32ReconstructedSample(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  private val configFork = Module(new DecoupledFork2(
    new SzxFp32ResidualBlockConfig(maxBlockSize)))
  private val numericView =
    Module(new RawBlockBinary32NumericView(maxBlockSize))
  private val encoder =
    Module(new SzxFp32ResidualEncoder(maxBlockSize))
  private val bridge =
    Module(new SzxFp32ResidualSymbolToFragment(maxBlockSize))
  private val decoder =
    Module(new SzxFp32ResidualDecoder(maxBlockSize))

  encoder.io.abort := false.B

  configFork.io.in <> io.cfg
  encoder.io.cfg <> configFork.io.first
  decoder.io.cfg <> configFork.io.second

  numericView.io.in <> io.in
  encoder.io.in <> numericView.io.out
  bridge.io.in <> encoder.io.out
  decoder.io.in <> bridge.io.out
  io.out <> decoder.io.out

  io.error.valid :=
    encoder.io.cfgError.valid ||
      decoder.io.cfgError.valid ||
      bridge.io.error.valid
  io.error.bits := Mux(
    encoder.io.cfgError.valid,
    encoder.io.cfgError.bits,
    Mux(
      decoder.io.cfgError.valid,
      decoder.io.cfgError.bits,
      bridge.io.error.bits
    )
  )
}

object EmitSzxFp32ResidualRoundTrip128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32ResidualRoundTrip(128),
    Array("--target-dir", "build/szx_fp32_residual_round_trip_128")
  )
}
