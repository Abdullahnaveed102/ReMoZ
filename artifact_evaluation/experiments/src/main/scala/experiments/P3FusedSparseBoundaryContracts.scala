/*
 * ReMoZ | experiments | P3FusedSparseBoundaryContracts
 *
 * Experiment-only contract for the P3C SPM direct-integration treatment.
 * - Method: fusedSparseMapBlockCollector.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  CorrectnessClass,
  ReuseScope,
  StallBehavior,
  StateScope,
  ZeroBitmapContracts
}
import modularhwcomp.manifest.schema._

/** Experiment-only contract for the P3C SPM direct-integration treatment. */
object P3FusedSparseBoundaryContracts {
  val fusedCollectorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.experiment.p3.fused-sparse-map-block-collector"
  )

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  def fusedSparseMapBlockCollector(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    require(format != null, "sample format cannot be null")
    require(maxBlockSize >= 1 && maxBlockSize <= 255)
    require(format.storageBits >= 8 && format.storageBits % 8 == 0,
      "P3 fused sparse collector requires a byte-aligned stored format")

    ModuleContract(
      identity = fusedCollectorIdentity,
      displayName = "P3 fused block collector and zero-map selector",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.BitstreamEntropy,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.BlockSample(format, maxBlockSize),
          blockData,
          "one stored scalar pattern with canonical block annotations"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          ZeroBitmapContracts.sparseMapBlock(format, maxBlockSize),
          blockData,
          "canonical raw or strictly-smaller zero-bitmap block"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("p3-experiment"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "experiment" -> "p3-spm-standard-boundary-ablation",
        "format" -> format.canonicalName,
        "max-block-size" -> maxBlockSize.toString,
        "selection-policy" -> "strict-smaller-sparse-raw-wins-ties"
      )
    )
  }
}
