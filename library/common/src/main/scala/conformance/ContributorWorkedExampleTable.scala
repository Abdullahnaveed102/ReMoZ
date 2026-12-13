/*
 * ReMoZ | conformance | ContributorWorkedExampleTable
 *
 * Machine-readable projection of the executable contributor examples.
 * - Method: tsv.
 */

package modularhwcomp.conformance

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import modularhwcomp.manifest.schema.TypeCompatibility

/**
  * Machine-readable projection of the executable contributor examples.
  *
  * The publication table is generated from the same typed contracts and
  * evidence objects validated by `ContributorWorkedExamples`; it is not a
  * separately maintained spreadsheet. This keeps the contributor-facing
  * examples, their positive/negative composition lessons, and the retained
  * physical-evidence pointers source-bound.
  */
object ContributorWorkedExampleTable {
  final case class Row(
      exampleId: String,
      lesson: String,
      stage: String,
      moduleIdentity: String,
      category: String,
      interfaceProfile: String,
      owner: String,
      sourcePath: String,
      testPath: String,
      conformanceCasePath: String,
      parameterSets: String,
      requiredRuntimeObligations: String,
      verifiedRuntimeObligations: String,
      acceptedEdge: String,
      acceptedCompatibility: String,
      rejectedEdge: String,
      rejectedCompatibility: String,
      targetPart: String,
      targetMHz: String,
      achievedMHz: String,
      timingReport: String,
      utilizationReport: String
  )

  val header: Vector[String] = Vector(
    "example_id", "lesson", "stage", "module_identity", "category",
    "interface_profile", "owner", "source_path", "test_path",
    "conformance_case_path", "parameter_sets",
    "required_runtime_obligations", "verified_runtime_obligations",
    "accepted_edge", "accepted_compatibility", "rejected_edge",
    "rejected_compatibility", "target_part", "target_mhz", "achieved_mhz",
    "timing_report", "utilization_report"
  )

  private def compatibility(edge: ContributorCompositionEdge): TypeCompatibility = {
    val output = edge.producer.outputs.find(_.name == edge.outputName).getOrElse(
      throw new IllegalArgumentException(
        s"${edge.producer.identity} has no output ${edge.outputName}"))
    val input = edge.consumer.inputs.find(_.name == edge.inputName).getOrElse(
      throw new IllegalArgumentException(
        s"${edge.consumer.identity} has no input ${edge.inputName}"))
    TypeCompatibility.ports(output, input)
  }

  private def compatibilityLabel(value: TypeCompatibility): String = value match {
    case TypeCompatibility.Direct => "direct"
    case TypeCompatibility.ExplicitAdapterRequired(reason) =>
      s"explicit-adapter-required:$reason"
    case TypeCompatibility.Incompatible(reason) => s"incompatible:$reason"
  }

  private def edgeLabel(edge: ContributorCompositionEdge): String =
    s"${edge.producer.identity}.${edge.outputName}->" +
      s"${edge.consumer.identity}.${edge.inputName}"

  val rows: Vector[Row] = ContributorWorkedExamples.all.map { example =>
    val issues = ContributorWorkedExamples.validate(example)
    require(issues.isEmpty, s"invalid worked example ${example.id}: ${issues.mkString(", ")}")
    val submission = example.submission
    val contract = submission.entry.contract
    val evidence = submission.evidence
    val physical = evidence.physical.getOrElse(
      throw new IllegalArgumentException(
        s"physically qualified example ${example.id} lacks physical evidence"))
    val required = ContributorConformance.requiredRuntimeObligations(contract)
      .toVector.map(_.id).sorted.mkString(";")
    val verified = evidence.verifiedRuntimeObligations.toVector
      .map(_.id).sorted.mkString(";")
    Row(
      exampleId = example.id,
      lesson = example.lesson,
      stage = example.stage.id,
      moduleIdentity = contract.identity.toString,
      category = contract.category.id,
      interfaceProfile = contract.interfaceProfile.id,
      owner = evidence.owner,
      sourcePath = evidence.sourcePath,
      testPath = evidence.testPath,
      conformanceCasePath = evidence.conformanceCasePath,
      parameterSets = evidence.parameterSets.mkString(";"),
      requiredRuntimeObligations = required,
      verifiedRuntimeObligations = verified,
      acceptedEdge = edgeLabel(example.acceptedEdge),
      acceptedCompatibility = compatibilityLabel(compatibility(example.acceptedEdge)),
      rejectedEdge = edgeLabel(example.rejectedEdge),
      rejectedCompatibility = compatibilityLabel(compatibility(example.rejectedEdge)),
      targetPart = physical.targetPart,
      targetMHz = f"${physical.targetMHz}%.6f",
      achievedMHz = f"${physical.achievedMHz}%.6f",
      timingReport = physical.timingReport,
      utilizationReport = physical.utilizationReport
    )
  }

  private def fields(row: Row): Vector[String] = Vector(
    row.exampleId, row.lesson, row.stage, row.moduleIdentity, row.category,
    row.interfaceProfile, row.owner, row.sourcePath, row.testPath,
    row.conformanceCasePath, row.parameterSets, row.requiredRuntimeObligations,
    row.verifiedRuntimeObligations, row.acceptedEdge,
    row.acceptedCompatibility, row.rejectedEdge, row.rejectedCompatibility,
    row.targetPart, row.targetMHz, row.achievedMHz, row.timingReport,
    row.utilizationReport
  )

  private def sanitize(value: String): String =
    value.replace('\t', ' ').replace('\n', ' ').replace('\r', ' ')

  def tsv: String =
    (header.mkString("\t") +: rows.map(row => fields(row).map(sanitize).mkString("\t")))
      .mkString("\n") + "\n"
}

/** Write the current typed contributor examples to one caller-selected TSV. */
object ExportContributorWorkedExamples extends App {
  require(args.length == 1, "usage: ExportContributorWorkedExamples <output.tsv>")
  val output = Paths.get(args(0)).toAbsolutePath.normalize
  Option(output.getParent).foreach(Files.createDirectories(_))
  Files.write(
    output,
    ContributorWorkedExampleTable.tsv.getBytes(StandardCharsets.UTF_8)
  )
  println(
    s"CONTRIBUTOR_WORKED_EXAMPLES|status=pass|examples=" +
      s"${ContributorWorkedExampleTable.rows.size}|output=$output")
}
