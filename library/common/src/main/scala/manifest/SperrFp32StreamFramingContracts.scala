/*
 * ReMoZ | manifest | SperrFp32StreamFramingContracts
 *
 * Strict reciprocal contracts for the selected official SPERR FP32 layout.
 * - Method: roundTrip.
 */

package modularhwcomp.manifest

import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Strict reciprocal contracts for the selected official SPERR FP32 layout. */
object SperrFp32StreamFramingContracts {
  val assemblerIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.sperr.binary32-2d-16x16-pwe-assembler")
  val parserIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.format.sperr.binary32-2d-16x16-pwe-parser")
  val roundTripIdentity: ModuleIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.composition.sperr-binary32-2d-framing-roundtrip")
  val formatIdentity: String =
    "modularhwcomp.format.sperr-v0-8-5-binary32-2d-16x16-pwe"

  val descriptor: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.sperr-binary32-2d-stream-descriptor",
    Vector(
      RecordParameterBinding("constant-flag-bits", "1"),
      RecordParameterBinding("main-byte-count-bits", "13"),
      RecordParameterBinding("mean-or-constant-bits", "64"),
      RecordParameterBinding("outlier-byte-count-bits", "11"),
      RecordParameterBinding("quantization-step-bits", "64")))
  val mainStream: PayloadType.Record = SperrSpeck2dContracts.stream
  val outlierStream: PayloadType.Record = SperrSpeck1dContracts.stream
  val bytes: PayloadType.Bytes = PayloadType.Bytes(
    bytesPerBeat = 1, formatIdentity = Some(formatIdentity))
  val status: PayloadType.Record = PayloadType.Record(
    "modularhwcomp.record.stream-status")

  private val frameData = PortSemantics(
    PortRole.Data, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameMetadata = PortSemantics(
    PortRole.Metadata, TransferProtocol.ReadyValid,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val frameStatus = PortSemantics(
    PortRole.Status, TransferProtocol.ValidPulse,
    BoundarySemantics.Frame, OrderingSemantics.InOrder)
  private val parameters = ElaborationParameterBinding.canonical(
    "conditioner-bytes" -> "17",
    "dimensions" -> "16x16",
    "main-max-bytes" -> "4105",
    "outer-header-bytes" -> "10",
    "outlier-max-bytes" -> "1033",
    "profile" -> "binary32-2d-pwe",
    "reference-commit" -> "9f930a3970f86c8e390e135c97162b79a40d165b")

  val assembler: ModuleContract = ModuleContract(
    identity = assemblerIdentity,
    displayName = "Official SPERR FP32 2D bounded-profile assembler",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("descriptor", PortDirection.Input, descriptor, frameMetadata,
        "one finite conditioner record plus exact main and optional outlier " +
          "substream byte counts; constant tiles carry neither substream"),
      PortContract("main_in", PortDirection.Input, mainStream, frameData,
        "one complete canonical bounded SPECK2D substream for a nonconstant tile"),
      PortContract("outlier_in", PortDirection.Input, outlierStream, frameData,
        "one complete canonical bounded SPECK1D suffix when outlier bytes are nonzero"),
      PortContract("out", PortDirection.Output, bytes, frameData,
        "the exact SPERR v0.8.5 C-API header, conditioner record, SPECK2D " +
          "payload, and optional SPECK1D suffix as scalar bytes"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "typed pulse for unsupported descriptor values or malformed child markers")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(parserIdentity),
    reuseScope = ReuseScope.FormatBoundary("sperr"),
    elaborationParameters = parameters)

  val parser: ModuleContract = ModuleContract(
    identity = parserIdentity,
    displayName = "Validating official SPERR FP32 2D bounded-profile parser",
    schema = ContractSchema.moduleContract17,
    contractRevision = SchemaRevision(1, 0),
    category = ModuleCategory.FormatEncapsulation,
    interfaceProfile = InterfaceProfile.FormatBoundary,
    ports = Vector(
      PortContract("in", PortDirection.Input, bytes, frameData,
        "one complete selected SPERR scalar-byte frame; progressive, alternate " +
          "dimension, alternate datatype, and oversized substreams are rejected"),
      PortContract("descriptor", PortDirection.Output, descriptor, frameMetadata,
        "one validated conditioner record and exact bounded child-stream lengths"),
      PortContract("main_out", PortDirection.Output, mainStream, frameData,
        "the canonical SPECK2D substream with child-relative markers"),
      PortContract("outlier_out", PortDirection.Output, outlierStream, frameData,
        "the optional canonical SPECK1D suffix with child-relative markers"),
      PortContract("error", PortDirection.Output, status, frameStatus,
        "one-cycle MalformedStream or CapacityExceeded status; no partial child " +
          "stream is released before whole-frame validation")),
    stateScope = StateScope.Frame,
    stallBehavior = StallBehavior.InternallyReserved,
    correctness = CorrectnessClass.Exact,
    maxOutputPerInput = None,
    inverse = Some(assemblerIdentity),
    reuseScope = ReuseScope.FormatBoundary("sperr"),
    elaborationParameters = parameters)

  def roundTrip: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph] = {
    val forward = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("assembler", assembler), assembler)
    val inverse = ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract("parser", parser), parser)
    ModuleInstanceGraph.build(
      roundTripIdentity,
      Vector(forward, inverse),
      Vector(ModuleInstanceEdge(forward.identity, "out", inverse.identity, "in")))
  }
}
