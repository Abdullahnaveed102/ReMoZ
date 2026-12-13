/*
 * ReMoZ | quantization | IterativeAsymmetricUnsignedDividerElaborationSpec
 *
 * - Reject undersized specialized quotient schedules before slicing.
 * - Still elaborate the legal neighboring schedules.
 */

package modularhwcomp.quantization

import chisel3.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec

/** Guards the specialized radix-4/radix-8 branches against zero-width slices. */
class IterativeAsymmetricUnsignedDividerElaborationSpec extends AnyFlatSpec {
  behavior of "IterativeAsymmetricUnsignedDivider elaboration guards"

  private def elaborate(
      dividendBits: Int,
      divisorBits: Int,
      quotientBitsPerCycle: Int
  ): String = (new ChiselStage).emitChirrtl(
    new IterativeAsymmetricUnsignedDivider(
      dividendBits,
      divisorBits,
      quotientBitsPerCycle
    )
  )

  it should "reject undersized specialized quotient schedules before slicing" in {
    val invalid = Seq(
      (2, 2, 2, "two-bit quotient schedule"),
      (3, 2, 3, "three-bit quotient schedule"),
      (3, 3, 3, "three-bit quotient schedule")
    )

    invalid.foreach { case (dividendBits, divisorBits, bitsPerCycle, message) =>
      val thrown = intercept[IllegalArgumentException] {
        elaborate(dividendBits, divisorBits, bitsPerCycle)
      }
      assert(thrown.getMessage.contains(message))
    }
  }

  it should "still elaborate the legal neighboring schedules" in {
    Seq(
      (2, 2, 1),
      (4, 2, 2),
      (6, 2, 3),
      (6, 3, 3)
    ).foreach { case (dividendBits, divisorBits, bitsPerCycle) =>
      val chirrtl = elaborate(dividendBits, divisorBits, bitsPerCycle)
      assert(chirrtl.contains("circuit IterativeAsymmetricUnsignedDivider"))
    }
  }
}
