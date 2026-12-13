/*
 * ReMoZ | manifest | PositiveBinary32Binary64NativeContractsSpec
 *
 * - Publish reciprocal exact combinational representation boundaries.
 * - Lock restricted-domain validity and canonical invalid output.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the checked exact positive binary32/binary64 adapter contracts. */
class PositiveBinary32Binary64NativeContractsSpec extends AnyFlatSpec {
  behavior of "native positive binary32/binary64 exact conversion contracts"

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing $name"))

  it should "publish reciprocal exact combinational representation boundaries" in {
    val forward = PositiveBinary32Binary64Contracts.binary32ToBinary64
    val inverse = PositiveBinary32Binary64Contracts.binary64ToBinary32
    assert(input(forward).payload == PayloadType.Scalar(
      ScalarFormat.binary32, envelope = ScalarEnvelope.BareCombinational))
    assert(output(forward, "out").payload == PayloadType.Scalar(
      ScalarFormat.binary64, envelope = ScalarEnvelope.BareCombinational))
    assert(TypeCompatibility.ports(output(forward, "out"), input(inverse)) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(output(inverse, "out"), input(forward)) ==
      TypeCompatibility.Direct)
    assert(forward.inverse.contains(inverse.identity))
    assert(inverse.inverse.contains(forward.identity))
  }

  it should "lock restricted-domain validity and canonical invalid output" in {
    Vector(
      PositiveBinary32Binary64Contracts.binary32ToBinary64,
      PositiveBinary32Binary64Contracts.binary64ToBinary32
    ).foreach { contract =>
      assert(contract.category == ModuleCategory.InterfaceAdapter)
      assert(contract.interfaceProfile == InterfaceProfile.BeatTransform)
      assert(contract.stateScope == StateScope.Stateless)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.elaborationParameters.isEmpty)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
      assert(output(contract, "valid").semantics.role == PortRole.Status)
      val words = contract.ports.map(_.description.toLowerCase).mkString(" ")
      assert(words.contains("same-cycle"))
      assert(words.contains("valid"))
      assert(words.contains("not a pulse"))
      assert(words.contains("canonical zero"))
      assert(words.contains("without rounding"))
      assert(words.contains("recovery sequence"))
    }
  }

  it should "register both stable parameterless module identities" in {
    val forward = PositiveBinary32Binary64Contracts.binary32ToBinary64
    val inverse = PositiveBinary32Binary64Contracts.binary64ToBinary32
    val registry = ModuleRegistry.build(Vector(
      RegistryEntry(forward), RegistryEntry(inverse)
    )).fold(
      issues => fail(issues.map(_.message).mkString("; ")),
      identity
    )
    assert(registry.connect(
      forward.identity, "out", inverse.identity, "in").isRight)
    assert(registry.connect(
      inverse.identity, "out", forward.identity, "in").isRight)
    assert(registry.connect(
      forward.identity, "valid", inverse.identity, "in").isLeft)
  }
}
