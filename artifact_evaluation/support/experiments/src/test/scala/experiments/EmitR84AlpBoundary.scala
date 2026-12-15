/*
 * ReMoZ | experiments | EmitR84AlpBoundary
 *
 * Export the ALP stored-bit stages for scheduling comparisons.
 * - Keep the input representation fixed across implementations.
 */

package modularhwcomp.experiments

import chisel3._
import modularhwcomp.pipelines.alp.{AlpFp32FrameCompressor4096, AlpFp32FrameDecompressor4096}
import java.nio.file.{Files, Paths}

/** Isolated matched tops; production defaults and previous RTL are not replaced. */
object EmitR84AlpBoundary extends App {
  require(args.length == 1, "usage: EmitR84AlpBoundary OUTPUT_DIRECTORY")
  val root = Paths.get(args(0)).toAbsolutePath.normalize()
  require(!Files.exists(root), s"refusing to overwrite $root")
  Files.createDirectories(root)
  for (fused <- Vector(false, true); direction <- Vector("encoder", "decoder")) {
    val name = s"r84_alp_${direction}_${if (fused) "fused" else "modular"}"
    val target = root.resolve(name)
    val generator: () => RawModule = if (direction == "encoder")
      () => new AlpFp32FrameCompressor4096(usePipelinedArithmetic = true,
        usePipelinedAddSubtract = false, useFusedRdBoundary = fused)
    else () => new AlpFp32FrameDecompressor4096(useFusedRdBoundary = fused)
    (new chisel3.stage.ChiselStage).emitVerilog(generator(), Array("--target-dir", target.toString))
    println(s"R84_ALP_EMIT|case=$name|fused=$fused|direction=$direction|target=$target")
  }
}
