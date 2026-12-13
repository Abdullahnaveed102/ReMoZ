/*
 * ReMoZ | manifest | Binary32OddLatticeBlockCompressorAddressedInstanceGraphs
 *
 * Native service and direct-edge implementation graphs for the BOL1 forward block.
 * - Methods: service64, implementation64.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity}

/** Native service and direct-edge implementation graphs for the BOL1 forward block. */
object Binary32OddLatticeBlockCompressorAddressedInstanceGraphs {
  val service64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-compressor-addressed64-service"
  )
  val implementation64Identity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.binary32-odd-lattice-bol1-block-compressor-addressed64-implementation"
  )

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )

  /** The connected wrapper as one reusable native block-format service. */
  def service64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val contract =
      Binary32OddLatticeBlockCompressorAddressedContracts.compressor(64)
    ModuleInstanceGraph.build(
      service64Identity,
      Vector(entry("compressor64", contract)),
      Vector.empty
    )
  }

  /**
    * Every declared edge below is one direct physical ready/valid connection
    * in the RTL. The wrapper-local command/config fanout, atomic source fork,
    * scaler-decision plus error-bound command assembly, proof/serializer raw
    * read arbitration and response routing, and diagnostic/busy reduction are
    * intentionally not misrepresented as direct edges: each performs field
    * construction, fanout, arbitration, or combinational aggregation in the
    * connected parent and has no standalone native contract node yet.
    */
  def implementation64
      : Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val rawStore = entry(
      "rawstore64",
      RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64))
    val splitter = entry(
      "splitter1",
      FramedFloatingDomainBoundaryContracts.splitter(
        ScalarFormat.binary32, lanes = 1))
    val dyadic = entry(
      "dyadic1",
      FramedBinary32DyadicContracts.encoder(lanes = 1))
    val scaler = entry(
      "scaler64",
      FramedBinary32BlockScaledInt64Contracts.scaler(64))
    val proof = entry(
      "proof64",
      Binary32OddLatticeProofBlockContracts.block(64))
    val candidateStore = entry(
      "candidatestore64",
      Binary32OddLatticeCandidateArtifactStoreContracts.store(64))
    val cost = entry(
      "cost64",
      Binary32OddLatticeBlockCostContracts.calculator(64))
    val selector = entry(
      "selector64",
      Binary32OddLatticeBlockStrictSelectorContracts.selector(64))
    val scheduled = entry(
      "scheduled64",
      Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(64))

    ModuleInstanceGraph.build(
      implementation64Identity,
      Vector(
        rawStore, splitter, dyadic, scaler, proof,
        candidateStore, cost, selector, scheduled),
      Vector(
        ModuleInstanceEdge(splitter.identity, "out", dyadic.identity, "in"),
        ModuleInstanceEdge(dyadic.identity, "out", scaler.identity, "in"),
        ModuleInstanceEdge(scaler.identity, "out", proof.identity, "scaled_in"),
        ModuleInstanceEdge(
          proof.identity, "decision", candidateStore.identity, "decision"),
        ModuleInstanceEdge(
          proof.identity, "candidate", candidateStore.identity, "candidate_in"),
        ModuleInstanceEdge(
          candidateStore.identity, "descriptor", cost.identity, "descriptor"),
        ModuleInstanceEdge(
          rawStore.identity, "descriptor", selector.identity, "raw_descriptor"),
        ModuleInstanceEdge(cost.identity, "cost", selector.identity, "cost"),
        ModuleInstanceEdge(
          selector.identity, "decision", scheduled.identity, "decision"),
        ModuleInstanceEdge(
          scheduled.identity, "candidate_read", candidateStore.identity, "read"),
        ModuleInstanceEdge(
          candidateStore.identity, "read_out", scheduled.identity,
          "candidate_read_out"),
        ModuleInstanceEdge(
          scheduled.identity, "raw_release", rawStore.identity, "release"),
        ModuleInstanceEdge(
          scheduled.identity, "candidate_release", candidateStore.identity,
          "release")
      )
    )
  }
}
