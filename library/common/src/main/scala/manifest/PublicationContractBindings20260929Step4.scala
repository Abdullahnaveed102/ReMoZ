/*
 * ReMoZ | manifest | PublicationContractBindings20260929Step4
 *
 * Same nine-column schema as every dated publication-binding table.
 * - Methods: registry, tsv.
 */

package modularhwcomp.manifest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import modularhwcomp.manifest.registry.{
  PublicationContractBinding,
  PublicationContractRegistry,
  PublicationContractRegistryIssue
}

/**
  * Additive Step-4 parameter-profile successor for the September 29 release.
  *
  * The optimized QSM1 and ZXI1 consumers widen UInt16 block arithmetic to a
  * 33-bit dividend and a 32-bit divisor.  Both the scalar restoring schedule
  * and the exact radix-8 schedule implement the same public request/result
  * contract; they differ only in the declared quotient bits advanced per
  * cycle.  Keeping both bindings makes the area/throughput choice explicit
  * without changing the public source-type count or silently replacing the
  * scalar default used by existing compressor constructors.
  */
object PublicationContractBindings20260929Step4 {
  private val implementation = "quantization/IterativeUnsignedDivider.scala"
  private val contracts = "manifest/IntegerArithmeticContracts.scala"

  val implementationAlternativeBindings: Vector[PublicationContractBinding] =
    Vector(
      PublicationContractBinding.requireValid(
        "IterativeAsymmetricUnsignedDivider",
        "uint33_uint32_q1",
        "connected-codec-internal",
        implementation,
        contracts,
        IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
          dividendBits = 33,
          divisorBits = 32,
          quotientBitsPerCycle = 1
        )
      ),
      PublicationContractBinding.requireValid(
        "IterativeAsymmetricUnsignedDivider",
        "uint33_uint32_q3",
        "connected-codec-internal",
        implementation,
        contracts,
        IntegerArithmeticContracts.iterativeAsymmetricUnsignedDivider(
          dividendBits = 33,
          divisorBits = 32,
          quotientBitsPerCycle = 3
        )
      )
    )

  val bindings: Vector[PublicationContractBinding] =
    PublicationContractBindings20260923.bindings ++
      implementationAlternativeBindings

  def registry:
      Either[Vector[PublicationContractRegistryIssue], PublicationContractRegistry] =
    PublicationContractRegistry.build(bindings)

  /** Same nine-column schema as every dated publication-binding table. */
  def tsv: String = {
    val rows = bindings.sortBy(row => (row.sourceType, row.profileId)).map { row =>
      Vector(
        row.sourceType,
        row.profileId,
        row.usage,
        row.implementationSource,
        row.contractSource,
        row.contract.identity.value,
        row.contract.category.id,
        row.contract.interfaceProfile.id,
        row.parameterSet.value
      ).mkString("\t")
    }
    (PublicationContractBindings.tsvHeader.mkString("\t") +: rows)
      .mkString("\n") + "\n"
  }
}

/** Export the dated Step-4 binding table without rewriting earlier releases. */
object EmitPublicationContractBindings20260929Step4 extends App {
  require(args.isEmpty, "this exporter does not accept output arguments")
  val start = Paths.get("").toAbsolutePath.normalize
  val root = Iterator.iterate(start)(_.getParent).takeWhile(_ != null)
    .find(path => Files.isDirectory(path.resolve("evaluation/config")))
    .getOrElse(throw new IllegalStateException("cannot locate evaluation/config"))
  val output = root.resolve(
    "evaluation/results/step4_current_source_bindings_20260929/" +
      "public_contract_bindings.tsv")
  Files.createDirectories(output.getParent)
  require(!Files.isSymbolicLink(output), "refusing symbolic-link binding table")
  Files.write(output,
    PublicationContractBindings20260929Step4.tsv.getBytes(StandardCharsets.UTF_8))
}
