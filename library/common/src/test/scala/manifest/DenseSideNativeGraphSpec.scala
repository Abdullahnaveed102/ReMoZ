/*
 * ReMoZ | manifest | DenseSideNativeGraphSpec
 *
 * - Declare the exact framed dense and unframed side record shapes.
 * - Satisfy category, inverse, state, and output-bound rules.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class DenseSideNativeGraphSpec extends AnyFlatSpec {
  behavior of "the native dense/side split-join data path"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue => s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  it should "declare the exact framed dense and unframed side record shapes" in {
    val splitter = DenseSideContracts.splitter(7, 16)
    val joiner = DenseSideContracts.joiner(7, 16)
    val atom = PayloadType.Record(
      "modularhwcomp.record.dense-side-atom",
      Vector(
        RecordParameterBinding("dense-bits", "7"),
        RecordParameterBinding("side-bits", "16")
      )
    )
    val dense = PayloadType.Record(
      "modularhwcomp.record.dense-side-dense-beat",
      Vector(RecordParameterBinding("dense-bits", "7"))
    )
    val side = PayloadType.Record(
      "modularhwcomp.record.dense-side-value",
      Vector(RecordParameterBinding("side-bits", "16"))
    )

    assert(splitter.inputs.map(_.name) == Vector("in"))
    assert(splitter.outputs.map(_.name) == Vector("dense", "side", "error"))
    assert(joiner.inputs.map(_.name) == Vector("dense", "side"))
    assert(joiner.outputs.map(_.name) == Vector("out"))
    assert(input(splitter, "in").payload == atom)
    assert(output(splitter, "dense").payload == dense)
    assert(output(splitter, "side").payload == side)
    assert(input(joiner, "dense").payload == dense)
    assert(input(joiner, "side").payload == side)
    assert(output(joiner, "out").payload == atom)

    assert(input(splitter, "in").semantics.boundary == BoundarySemantics.Frame)
    assert(output(splitter, "dense").semantics.boundary == BoundarySemantics.Frame)
    assert(output(splitter, "side").semantics.boundary == BoundarySemantics.Beat)
    assert(input(joiner, "side").semantics.boundary == BoundarySemantics.Beat)
    assert(output(splitter, "error").semantics.role == PortRole.Status)
    assert(output(splitter, "error").semantics.transfer == TransferProtocol.ValidPulse)
    assert(output(splitter, "error").semantics.boundary == BoundarySemantics.Beat)
  }

  it should "satisfy category, inverse, state, and output-bound rules" in {
    val splitter = DenseSideContracts.splitter(7, 16)
    val joiner = DenseSideContracts.joiner(7, 16)

    Seq(splitter, joiner).foreach { contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
    }
    assert(splitter.stateScope == StateScope.Beat)
    assert(joiner.stateScope == StateScope.Stateless)
    assert(splitter.stallBehavior == StallBehavior.InternallyReserved)
    assert(splitter.maxOutputPerInput.contains(2))
    assert(joiner.stallBehavior == StallBehavior.FullyStallable)
    assert(joiner.maxOutputPerInput.contains(1))
    assert(splitter.inverse.contains(DenseSideContracts.joinerIdentity))
    assert(joiner.inverse.contains(DenseSideContracts.splitterIdentity))
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(splitter),
      RegistryEntry(joiner)
    )).isRight)
  }

  it should "build the fully native two-node and two-edge physical graph" in {
    val graph = requireGraph(DenseSideInstanceGraphs.splitJoin(7, 16))

    assert(graph.identity == DenseSideInstanceGraphs.graphIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 2)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet == Set("splitter", "joiner"))
    assert(graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}").toSet == Set(
      "splitter.dense->joiner.dense",
      "splitter.side->joiner.side"
    ))
  }

  it should "reject a dense-record width substitution" in {
    val splitter = entry("splitter", DenseSideContracts.splitter(7, 16))
    val joiner = entry("joiner", DenseSideContracts.joiner(8, 16))
    val result = ModuleInstanceGraph.build(
      DenseSideInstanceGraphs.graphIdentity,
      Seq(splitter, joiner),
      Seq(
        ModuleInstanceEdge(splitter.identity, "dense", joiner.identity, "dense"),
        ModuleInstanceEdge(splitter.identity, "side", joiner.identity, "side")
      )
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("record parameter mismatch")
    )))
  }

  it should "reject a side-record width substitution" in {
    val splitter = entry("splitter", DenseSideContracts.splitter(7, 16))
    val joiner = entry("joiner", DenseSideContracts.joiner(7, 32))
    val result = ModuleInstanceGraph.build(
      DenseSideInstanceGraphs.graphIdentity,
      Seq(splitter, joiner),
      Seq(
        ModuleInstanceEdge(splitter.identity, "dense", joiner.identity, "dense"),
        ModuleInstanceEdge(splitter.identity, "side", joiner.identity, "side")
      )
    )

    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" && issue.message.contains("record parameter mismatch")
    )))
  }

  it should "derive authoritative width bindings and reject false instance labels" in {
    val contract = DenseSideContracts.splitter(7, 16)
    val truthful = ModuleInstanceIdentity.requireForContract("splitter", contract)
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "splitter",
      contract.identity,
      ParameterSetIdentity.requireValid("dense-bits=8,side-bits=16")
    )

    assert(truthful.parameterSet.value == "dense-bits=7,side-bits=16")
    val result = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(mislabeled, contract)
    ))
    assert(result.isLeft)
    assert(result.left.toOption.exists(_.exists(
      _.code == "instance-parameter-set-mismatch"
    )))

    assertThrows[IllegalArgumentException](DenseSideContracts.splitter(0, 16))
    assertThrows[IllegalArgumentException](DenseSideContracts.splitter(7, 0))
    assertThrows[IllegalArgumentException](DenseSideContracts.joiner(0, 16))
    assertThrows[IllegalArgumentException](DenseSideContracts.joiner(7, 0))
  }
}
