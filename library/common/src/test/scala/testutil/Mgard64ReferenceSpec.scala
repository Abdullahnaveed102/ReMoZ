/*
 * ReMoZ | testutil | Mgard64ReferenceSpec
 *
 * - Return all 64 original signed index bit patterns.
 * - Keep previously returned arrays independent.
 */

package modularhwcomp.testutil

import java.security.MessageDigest
import org.scalatest.flatspec.AnyFlatSpec

class Mgard64ReferenceSpec extends AnyFlatSpec {
  behavior of "the isolated MGARD64 reference"
  it should "return all 64 original signed index bit patterns" in {
    val bytes = Mgard64Reference.bytes("quantized_i64.bin")
    assert(bytes.length == 64 * 8)
    val sum = MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"${b & 255}%02x").mkString
    assert(sum == "74d66174f517cbede1ae402111b6b02ff37b087762ba00fcb47f8aed9e1f7e1f")
  }
  it should "keep previously returned arrays independent" in {
    val a = Mgard64Reference.bytes("input_fp32.bin")
    val first = a(0)
    a(0) = (a(0) ^ 255).toByte
    assert(Mgard64Reference.bytes("input_fp32.bin")(0) == first)
  }
  it should "reject arbitrary paths rather than reading a local file" in {
    for (n <- Seq("missing.bin", "../input_fp32.bin", "/tmp/input_fp32.bin"))
      intercept[IllegalArgumentException](Mgard64Reference.bytes(n))
  }
}
