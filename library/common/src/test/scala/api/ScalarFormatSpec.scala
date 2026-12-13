/*
 * ReMoZ | api | ScalarFormatSpec
 *
 * - Describe integer, IEEE binary, fixed-point, and opaque representations.
 * - Reject incomplete or unstable representations.
 */

package modularhwcomp.api

import org.scalatest.flatspec.AnyFlatSpec

class ScalarFormatSpec extends AnyFlatSpec {
  behavior of "ScalarFormat"

  it should "describe integer, IEEE binary, fixed-point, and opaque representations" in {
    import ScalarFormat._

    assert(UInt(16).storageBits == 16)
    assert(UInt(16).canonicalName == "uint16")
    assert(SInt(32).canonicalName == "sint32")
    assert(binary16.storageBits == 16)
    assert(binary32.storageBits == 32)
    assert(binary64.canonicalName == "ieee-binary64")
    assert(BFloat16.storageBits == 16)
    assert(BFloat16.canonicalName == "bfloat16")
    assert(Fixed(24, 8, signed = true).canonicalName == "sfixed24-q8")
    assert(Opaque(32, "example.raw-sample").canonicalName ==
      "opaque:example.raw-sample:32")
  }

  it should "reject incomplete or unstable representations" in {
    import ScalarFormat._

    assertThrows[IllegalArgumentException](UInt(0))
    assertThrows[IllegalArgumentException](SInt(1))
    assertThrows[IllegalArgumentException](IeeeBinary(1, 23))
    assertThrows[IllegalArgumentException](Fixed(16, 16, signed = false))
    assertThrows[IllegalArgumentException](Opaque(32, "Raw Sample"))
  }

  it should "map external catalog IDs to one unambiguous scalar vocabulary" in {
    import ScalarFormat._

    val portable = Seq[ScalarFormat](
      UInt(9), SInt(16), binary16, binary32, binary64, BFloat16,
      Fixed(24, 8, signed = true), Fixed(16, 4, signed = false),
      ScalarFormatId.opaqueByte8
    )
    portable.foreach { format =>
      val rendered = ScalarFormatId.render(format)
      assert(rendered.isRight)
      assert(rendered.flatMap(ScalarFormatId.parse) == Right(format))
    }

    assert(ScalarFormatId.parse("uint32") == Right(UInt(32)))
    assert(ScalarFormatId.parse("ieee_binary32") == Right(binary32))
    assert(ScalarFormatId.parse("bfloat16") == Right(BFloat16))
    assert(ScalarFormatId.parse("sfixed24_q8") ==
      Right(Fixed(24, 8, signed = true)))
  }

  it should "reject incomplete or misleading external datatype aliases" in {
    import ScalarFormat._

    assert(ScalarFormatId.parse("fixed_point").isLeft)
    assert(ScalarFormatId.parse("sint1").isLeft)
    assert(ScalarFormatId.parse("ieee_binary_e8_f7").isLeft)
    assert(ScalarFormatId.render(IeeeBinary(8, 7)).isLeft)
    assert(ScalarFormatId.render(Opaque(32, "example.float-bits")).isLeft)
  }

  it should "require explicit modules for bit casts and numeric conversions" in {
    import ScalarCompatibility._
    import ScalarFormat._

    assert(compare(UInt(32), UInt(32)) == Direct)
    assert(compare(UInt(32), binary32).isInstanceOf[ExplicitNumericConversionRequired])
    assert(compare(UInt(16), binary32).isInstanceOf[ExplicitNumericConversionRequired])
    assert(compare(
      Opaque(32, "example.float-bits"),
      binary32
    ).isInstanceOf[ExplicitBitCastRequired])
    assert(compare(Opaque(8, "example.byte"), UInt(16)).isInstanceOf[Incompatible])
  }
}
