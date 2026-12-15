/*
 * ReMoZ | experiments | P3MinMaxSubstitutionContracts
 *
 * Experiment-only contract for the P3 ZXI1 min/max substitution study.
 * - Method: combinationalBlockMinMax.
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

/**
  * Experiment-only contract for the P3 ZXI1 min/max substitution study.
  *
  * The payload meaning deliberately matches the production sequential service,
  * while the state and stall declarations describe the combinational
  * [[modularhwcomp.statistics.BlockMinMax]] treatment. This object is excluded
  * from the publication catalog: it is an architecture alternative, not a new
  * public primitive or codec profile.
  */
object P3MinMaxSubstitutionContracts {
  val combinationalIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.experiment.p3.combinational-block-min-max"
  )

  private val blockData = PortSemantics(
    role = PortRole.Data,
    transfer = TransferProtocol.ReadyValid,
    boundary = BoundarySemantics.Block,
    ordering = OrderingSemantics.InOrder
  )

  def combinationalBlockMinMax(
      format: ScalarFormat,
      maxBlockSize: Int
  ): ModuleContract = {
    require(format != null, "sample format cannot be null")
    require(maxBlockSize >= 1, "maximum block size must be positive")
    val integer = format match {
      case value: ScalarFormat.IntegerFormat => value
      case _ => throw new IllegalArgumentException(
        s"P3 min/max substitution requires UInt or SInt, not ${format.canonicalName}"
      )
    }

    ModuleContract(
      identity = combinationalIdentity,
      displayName = "P3 combinational exact block min/max treatment",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.PredictionStatistics,
      interfaceProfile = InterfaceProfile.BlockTransform,
      ports = Vector(
        PortContract(
          "in",
          PortDirection.Input,
          PayloadType.Block(integer, maxBlockSize),
          blockData,
          "bounded integer samples with canonical frame and block metadata"
        ),
        PortContract(
          "out",
          PortDirection.Output,
          ExactBlockBitPackingContracts.minMaxBlock(integer, maxBlockSize),
          blockData,
          "the unchanged block and exact signed or unsigned minimum and maximum"
        )
      ),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Structural,
      maxOutputPerInput = Some(1),
      inverse = None,
      reuseScope = ReuseScope.FamilyCore("p3-experiment"),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "experiment" -> "p3-min-max-substitution",
        "format" -> integer.canonicalName,
        "max-block-size" -> maxBlockSize.toString
      )
    )
  }
}
