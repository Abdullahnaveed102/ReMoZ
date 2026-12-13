/*
 * ReMoZ | manifest | ExportCurrentPublicContractBindings
 * Export the live registry to a new file without modifying dated releases.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths, StandardOpenOption}

/** Export the live registry to a new file without modifying dated releases. */
object ExportCurrentPublicContractBindings extends App {
  require(args.length == 1, "usage: ExportCurrentPublicContractBindings OUTPUT_TSV")
  val output = Paths.get(args(0)).toAbsolutePath.normalize()
  Files.createDirectories(output.getParent)
  Files.write(output, PublicationContractBindings20261001R17.tsv.getBytes(StandardCharsets.UTF_8),
    StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
}
