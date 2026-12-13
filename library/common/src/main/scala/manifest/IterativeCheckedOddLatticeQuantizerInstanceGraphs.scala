/*
 * ReMoZ | manifest | IterativeCheckedOddLatticeQuantizerInstanceGraphs
 *
 * Truthful standalone-service graph for the checked odd-lattice quantizer.
 * - Method: service.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.ModuleIdentity

/** Truthful standalone-service graph for the checked odd-lattice quantizer. */
object IterativeCheckedOddLatticeQuantizerInstanceGraphs {
  val serviceIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.iterative-checked-odd-lattice-quantizer-service"
  )

  /** Request and result remain typed external endpoints; no inverse is implied. */
  def service: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract = IterativeCheckedOddLatticeQuantizerContracts.quantizer
    val node = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("quantizer", contract),
      contract
    )
    ModuleInstanceGraph.build(serviceIdentity, Vector(node), Vector.empty)
  }
}
