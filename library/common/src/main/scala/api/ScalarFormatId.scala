/*
 * ReMoZ | api | ScalarFormatId
 *
 * Stable external identifiers for scalar representations.
 * - Methods: parse, render.
 */

package modularhwcomp.api

import scala.util.Try

/**
  * Stable external identifiers for scalar representations.
  *
  * Evaluation queries and serialized catalogs use underscore-separated IDs,
  * while [[ScalarFormat.canonicalName]] remains the human-facing contract
  * name. Keeping the translation here prevents those vocabularies from
  * drifting independently. A bare `fixed_point` ID is deliberately invalid:
  * total width, fractional width, and signedness are required semantics.
  */
object ScalarFormatId {
  val opaqueByte8: ScalarFormat.Opaque =
    ScalarFormat.Opaque(8, "modularhwcomp.opaque-byte")

  private val UIntPattern = "uint([1-9][0-9]*)".r
  private val SIntPattern = "sint([1-9][0-9]*)".r
  private val FixedPattern = "([su])fixed([1-9][0-9]*)_q([0-9]+)".r

  /** Parse one complete, unambiguous external datatype ID. */
  def parse(value: String): Either[String, ScalarFormat] = Option(value) match {
    case None => Left("scalar format ID cannot be null")
    case Some("opaque_byte8") => Right(opaqueByte8)
    case Some("ieee_binary16") => Right(ScalarFormat.binary16)
    case Some("ieee_binary32") => Right(ScalarFormat.binary32)
    case Some("ieee_binary64") => Right(ScalarFormat.binary64)
    case Some("bfloat16") => Right(ScalarFormat.BFloat16)
    case Some("fixed_point") =>
      Left(
        "fixed_point is incomplete; use sfixed<total>_q<fraction> " +
          "or ufixed<total>_q<fraction>"
      )
    case Some(UIntPattern(bits)) =>
      parseInt(bits, minimum = 1, "unsigned integer width").map(ScalarFormat.UInt)
    case Some(SIntPattern(bits)) =>
      parseInt(bits, minimum = 2, "signed integer width").map(ScalarFormat.SInt)
    case Some(FixedPattern(sign, totalBits, fractionBits)) =>
      for {
        total <- parseInt(totalBits, minimum = 1, "fixed-point total width")
        fraction <- parseInt(
          fractionBits,
          minimum = 0,
          "fixed-point fractional width"
        )
        format <- Try(ScalarFormat.Fixed(total, fraction, signed = sign == "s"))
          .toEither.left.map(_.getMessage)
      } yield format
    case Some(other) => Left(s"unknown or incomplete scalar format ID '$other'")
  }

  /**
    * Render a representation into the external query vocabulary.
    * Custom IEEE layouts and opaque application formats need an owning schema
    * and therefore cannot be silently collapsed into a generic alias.
    */
  def render(format: ScalarFormat): Either[String, String] = format match {
    case ScalarFormat.UInt(bits) => Right(s"uint$bits")
    case ScalarFormat.SInt(bits) => Right(s"sint$bits")
    case value if value == ScalarFormat.binary16 => Right("ieee_binary16")
    case value if value == ScalarFormat.binary32 => Right("ieee_binary32")
    case value if value == ScalarFormat.binary64 => Right("ieee_binary64")
    case ScalarFormat.BFloat16 => Right("bfloat16")
    case ScalarFormat.Fixed(totalBits, fractionBits, signed) =>
      val sign = if (signed) "s" else "u"
      Right(s"${sign}fixed${totalBits}_q$fractionBits")
    case value if value == opaqueByte8 => Right("opaque_byte8")
    case other =>
      Left(s"${other.canonicalName} has no portable external scalar format ID")
  }

  private def parseInt(
      value: String,
      minimum: Int,
      label: String
  ): Either[String, Int] =
    Try(BigInt(value)).toEither.left.map(_ => s"$label is not an integer").flatMap {
      parsed =>
        if (parsed < minimum)
          Left(s"$label must be at least $minimum")
        else if (!parsed.isValidInt)
          Left(s"$label exceeds the supported elaboration range")
        else Right(parsed.toInt)
    }
}
