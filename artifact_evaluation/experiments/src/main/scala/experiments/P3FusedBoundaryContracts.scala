/*
 * ReMoZ | experiments | P3FusedBoundaryContracts
 *
 * Experiment-only contract for the P3B direct-integration treatment.
 * - Method: fusedBlockMinMaxCollector.
 */

package modularhwcomp.experiments

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{
  CorrectnessClass,
  ExactBlockBitPackingContracts,
  ReuseScope,
  StallBehavior,
  StateScope
}
import modularhwcomp.manifest.schema._

/** Experiment-only contract for the P3B direct-integration treatment. */
object P3FusedBoundaryContracts {
  val fusedCollectorIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.experiment.p3.fused-block-min-max-collector"
  )

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  def fusedBlockMinMaxCollector(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    require(format != null, "sample format cannot be null")
    require(maxBlockSize >= 1, "maximum block size must be positive")
    val integer = format match {
      case value: ScalarFormat.IntegerFormat => value
      case _ => throw new IllegalArgumentException(
        s"P3 fused collector requires UInt or SInt, not ${format.canonicalName}"
      )
    }

    ModuleContract(
      identity = fusedCollectorIdentity,
      displayName = "P3 fused block collector and exact min/max treatment",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.BlockSample(integer, maxBlockSize),
          blockData,
          "one integer sample with canonical block annotations"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          ExactBlockBitPackingContracts.minMaxBlock(integer, maxBlockSize),
          blockData,
          "one registered exact block with accumulated minimum and maximum"
        )
      ),
      stateScope = StateScope.Block,
      stallBehavior = StallBehavior.InternallyReserved,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("p3-experiment"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "experiment" -> "p3-standard-boundary-ablation",
        "format" -> integer.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      )
    )
  }
}
