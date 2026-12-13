/*
 * ReMoZ | manifest | ModuleRegistrySpec
 *
 * - Resolve canonical identities and aliases and connect exact ports.
 * - Reject duplicate canonical identities and colliding aliases.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.manifest.{
  ImplementedModuleManifests,
  Signed64DyadicToBinary32RneContracts
}
import modularhwcomp.manifest.schema.{
  InterfaceProfile,
  LegacyManifestBridge,
  ModuleCategory,
  ModuleContract,
  ModuleIdentity
}
import org.scalatest.flatspec.AnyFlatSpec

class ModuleRegistrySpec extends AnyFlatSpec {
  behavior of "ModuleRegistry"

  private val packerId =
    ModuleIdentity.requireValid("modularhwcomp.generic.byte-packer")
  private val unpackerId =
    ModuleIdentity.requireValid("modularhwcomp.generic.byte-unpacker")

  private def packer: ModuleContract = LegacyManifestBridge.wrap(
    ImplementedModuleManifests.bytePacker(4),
    packerId,
    ModuleCategory.InterfaceAdapter,
    InterfaceProfile.BeatTransform,
    inverse = Some(unpackerId)
  )

  private def unpacker: ModuleContract = LegacyManifestBridge.wrap(
    ImplementedModuleManifests.byteUnpacker(4),
    unpackerId,
    ModuleCategory.InterfaceAdapter,
    InterfaceProfile.BeatTransform,
    inverse = Some(packerId)
  )

  it should "resolve canonical identities and aliases and connect exact ports" in {
    val alias = ModuleIdentity.requireValid("legacy.byte-packer")
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(packer, Set(alias)),
      RegistryEntry(unpacker)
    )).toOption.get

    assert(registry.size == 2)
    assert(registry.resolve(alias).exists(_.identity == packerId))
    assert(registry.connect(packerId, "out", unpackerId, "in") == Right(()))
  }

  it should "reject duplicate canonical identities and colliding aliases" in {
    val result = ModuleRegistry.build(Seq(
      RegistryEntry(packer, Set(unpackerId)),
      RegistryEntry(packer),
      RegistryEntry(unpacker)
    ))

    assert(result.isLeft)
    val codes = result.left.toOption.get.map(_.code).toSet
    assert(codes.contains("duplicate-module-identity"))
    assert(codes.contains("alias-collides-with-canonical-identity"))
  }

  it should "reject absent or nonreciprocal inverse declarations" in {
    val missing = ModuleRegistry.build(Seq(RegistryEntry(packer)))
    assert(missing.left.toOption.get.exists(_.code == "missing-inverse"))

    val nonreciprocalUnpacker = unpacker.copy(inverse = None)
    val nonreciprocal = ModuleRegistry.build(Seq(
      RegistryEntry(packer),
      RegistryEntry(nonreciprocalUnpacker)
    ))
    assert(nonreciprocal.left.toOption.get.exists(_.code == "nonreciprocal-inverse"))
  }

  it should "reject a connection that only matches at a physical width" in {
    val widerUnpackerId =
      ModuleIdentity.requireValid("modularhwcomp.generic.byte-unpacker-wide")
    val widerUnpacker = LegacyManifestBridge.wrap(
      ImplementedModuleManifests.byteUnpacker(8),
      widerUnpackerId,
      ModuleCategory.InterfaceAdapter,
      InterfaceProfile.BeatTransform
    )
    val packerWithoutInverse = packer.copy(inverse = None)
    val registry = ModuleRegistry.build(Seq(
      RegistryEntry(packerWithoutInverse),
      RegistryEntry(widerUnpacker)
    )).toOption.get

    assert(registry.connect(packerId, "out", widerUnpackerId, "in").isLeft)
  }

  it should "accept schema 1.7 contracts and reject unknown required capabilities" in {
    val contract = Signed64DyadicToBinary32RneContracts.converter
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)

    val unsupported = contract.copy(schema = contract.schema.copy(
      capabilities = contract.schema.capabilities +
        "example.capability.unknown-numeric-semantics"
    ))
    val result = ModuleRegistry.build(Seq(RegistryEntry(unsupported)))
    assert(result.left.toOption.exists(_.exists(
      _.code == "unsupported-contract-schema"
    )))
  }
}
