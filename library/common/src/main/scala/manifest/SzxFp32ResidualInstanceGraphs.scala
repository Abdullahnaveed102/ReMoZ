/*
 * ReMoZ | manifest | SzxFp32ResidualInstanceGraphs
 *
 * Native direct graph from generic raw storage through SZx residual symbols.
 * - Methods: instances, path.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native direct graph from generic raw storage through SZx residual symbols. */
object SzxFp32ResidualInstanceGraphs {
  final case class PathInstances(
      rawStore: ModuleInstanceEntry,
      numericView: ModuleInstanceEntry,
      residual: ModuleInstanceEntry
  ) {
    val entries: Vector[ModuleInstanceEntry] = Vector(rawStore, numericView, residual)
  }

  val identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-addressed-residual-path"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def instances(maxBlockSize: Int): PathInstances = PathInstances(
    entry(
      "raw-store",
      RawBlockArtifactStoreContracts.store(
        ScalarFormat.binary32, maxBlockSize)),
    entry(
      "numeric-view",
      RawBlockBinary32NumericViewContracts.adapter(maxBlockSize)),
    entry(
      "residual",
      SzxFp32ResidualEncoderContracts.service(maxBlockSize)))

  def path(
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val pathInstances = instances(maxBlockSize)

    ModuleInstanceGraph.build(
      identity,
      pathInstances.entries,
      Vector(
        ModuleInstanceEdge(
          pathInstances.rawStore.identity, "read_out",
          pathInstances.numericView.identity, "in"),
        ModuleInstanceEdge(
          pathInstances.numericView.identity, "out",
          pathInstances.residual.identity, "in")
      )
    )
  }
}
