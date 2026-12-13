/*
 * ReMoZ | manifest | SzxFp32FormatAdapterInstanceGraphs
 *
 * Native SZx family-to-generic metadata packing graphs.
 * - Methods: statePath, leadingPath, residualRoundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native SZx family-to-generic metadata packing graphs. */
object SzxFp32FormatAdapterInstanceGraphs {
  val stateIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-state-map-packing"
  )
  val leadingIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-leading-map-packing"
  )
  val residualRoundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.szx-binary32-residual-round-trip"
  )

  private def entry(
      key: String,
      contract: ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract),
    contract
  )

  def statePath(
      maxBlockSize: Int,
      maxBlocks: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    require(maxBlocks >= 1 && maxBlocks <= 4096,
      "SZx state-map capacity must be in [1,4096]")
    val precision = entry(
      "precision",
      SzxFp32PrecisionSelectorContracts.service(maxBlockSize)
    )
    val adapter = entry(
      "state-adapter",
      SzxFp32FormatAdapterContracts.state(maxBlockSize)
    )
    val packer = entry(
      "state-packer",
      MsbFixedFieldContracts.packer(1, maxBlocks)
    )
    ModuleInstanceGraph.build(
      stateIdentity,
      Vector(precision, adapter, packer),
      Vector(
        ModuleInstanceEdge(
          precision.identity, "out", adapter.identity, "in"),
        ModuleInstanceEdge(
          adapter.identity, "out", packer.identity, "in")
      )
    )
  }

  def leadingPath(
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val residual = entry(
      "residual",
      SzxFp32ResidualEncoderContracts.service(maxBlockSize)
    )
    val adapter = entry(
      "leading-adapter",
      SzxFp32FormatAdapterContracts.leading(maxBlockSize)
    )
    val packer = entry(
      "leading-packer",
      MsbFixedFieldContracts.packer(2, maxBlockSize)
    )
    ModuleInstanceGraph.build(
      leadingIdentity,
      Vector(residual, adapter, packer),
      Vector(
        ModuleInstanceEdge(
          residual.identity, "out", adapter.identity, "in"),
        ModuleInstanceEdge(
          adapter.identity, "out", packer.identity, "in")
      )
    )
  }

  def residualRoundTrip(
      maxBlockSize: Int
  ): Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val encoder = entry(
      "encoder",
      SzxFp32ResidualEncoderContracts.service(maxBlockSize)
    )
    val adapter = entry(
      "fragment-adapter",
      SzxFp32FormatAdapterContracts.fragment(maxBlockSize)
    )
    val decoder = entry(
      "decoder",
      SzxFp32ResidualDecoderContracts.service(maxBlockSize)
    )
    ModuleInstanceGraph.build(
      residualRoundTripIdentity,
      Vector(encoder, adapter, decoder),
      Vector(
        ModuleInstanceEdge(
          encoder.identity, "out", adapter.identity, "in"),
        ModuleInstanceEdge(
          adapter.identity, "out", decoder.identity, "in")
      )
    )
  }
}
