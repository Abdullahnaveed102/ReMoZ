/*
 * ReMoZ | manifest | EmitPublicationContractBindings20260923
 * Export only the dated scope; the September 20 binding table is immutable.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

/** Export only the dated scope; the September 20 binding table is immutable. */
object EmitPublicationContractBindings20260923 extends App {
  require(args.isEmpty, "this exporter does not accept output arguments")
  val start = Paths.get("").toAbsolutePath.normalize
  val root = Iterator.iterate(start)(_.getParent).takeWhile(_ != null)
    .find(path => Files.isDirectory(path.resolve("evaluation/config")))
    .getOrElse(throw new IllegalStateException("cannot locate evaluation/config"))
  val output = root.resolve(
    "evaluation/results/publication_scope_20260923/public_contract_bindings.tsv")
  Files.createDirectories(output.getParent)
  require(!Files.isSymbolicLink(output), "refusing symbolic-link binding table")
  Files.write(output,
    PublicationContractBindings20260923.tsv.getBytes(StandardCharsets.UTF_8))
}
