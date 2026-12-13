/*
 * ReMoZ | conformance | ContributorWorkedExampleTableSpec
 *
 * - Export a rectangular tab-separated table without embedded records.
 */

package modularhwcomp.conformance

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ContributorWorkedExampleTableSpec extends AnyFlatSpec with Matchers {
  "The contributor worked-example table" should
    "derive three distinct physically qualified categories from typed examples" in {
      val rows = ContributorWorkedExampleTable.rows

      rows.size shouldBe 3
      rows.map(_.exampleId).distinct.size shouldBe 3
      rows.map(_.category).toSet shouldBe Set(
        "storage-buffering", "quantization-transform", "bitstream-entropy")
      all(rows.map(_.stage)) shouldBe "physically-qualified"
      all(rows.map(_.acceptedCompatibility)) shouldBe "direct"
      all(rows.map(_.rejectedCompatibility)) should not be "direct"
      all(rows.map(_.targetPart)) shouldBe ContributorConformance.v80Part
    }

  it should "export a rectangular tab-separated table without embedded records" in {
    val lines = ContributorWorkedExampleTable.tsv.linesIterator.toVector

    lines.size shouldBe 4
    all(lines.map(_.split("\\t", -1).length)) shouldBe
      ContributorWorkedExampleTable.header.size
  }
}
