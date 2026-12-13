/*
 * ReMoZ | experiments | EmitR85AlpBoundary
 *
 * Export the ALP stored-bit stages for scheduling comparisons.
 * - Keep the input representation fixed across implementations.
 */

package modularhwcomp.experiments

import chisel3._
import modularhwcomp.pipelines.alp.{AlpFp32FrameCompressor4096, AlpFp32FrameDecompressor4096}
import java.nio.file.{Files, Paths}

/** Isolated matched tops; production defaults and previous RTL are not replaced. */
object EmitR85AlpBoundary extends App {
  require(args.length == 1, "usage: EmitR85AlpBoundary OUTPUT_DIRECTORY")
  val root = Paths.get(args(0)).toAbsolutePath.normalize()
  require(!Files.exists(root), s"refusing to overwrite $root")
  Files.createDirectories(root)
  for (variant <- Vector("modular", "streamed", "fused"); direction <- Vector("encoder", "decoder")) {
    val fused = variant == "fused"
    val streamed = variant == "streamed"
    val name = s"r85_alp_${direction}_${variant}"
    val target = root.resolve(name)
    val generator: () => RawModule = if (direction == "encoder")
      () => new AlpFp32FrameCompressor4096(usePipelinedArithmetic = true,
        usePipelinedAddSubtract = false, useFusedRdBoundary = fused, useStreamedRdBoundary = streamed)
    else () => new AlpFp32FrameDecompressor4096(useFusedRdBoundary = fused, useStreamedRdBoundary = streamed)
    (new chisel3.stage.ChiselStage).emitVerilog(generator(), Array("--target-dir", target.toString))
    println(s"R85_ALP_EMIT|case=$name|variant=$variant|direction=$direction|target=$target")
  }
}
