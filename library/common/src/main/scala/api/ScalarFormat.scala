/*
 * ReMoZ | api | ScalarFormat
 *
 * Elaboration-time description of one scalar value at a reusable-module port.
 * - Methods: storageBits, canonicalName, isNumeric.
 */

package modularhwcomp.api

/**
  * Elaboration-time description of one scalar value at a reusable-module port.
  *
  * A ScalarFormat describes representation, not Chisel implementation.  It is
  * intentionally kept out of the existing RTL bundles so adding another
  * datatype cannot change an established codec's ports or encoded bytes.
  */
sealed trait ScalarFormat {
  def storageBits: Int
  def canonicalName: String
  def isNumeric: Boolean
}

object ScalarFormat {
  sealed trait IntegerFormat extends ScalarFormat {
    final override val isNumeric: Boolean = true
  }

  /** Unsigned two-state integer with exactly `bits` stored bits. */
  final case class UInt(bits: Int) extends IntegerFormat {
    require(bits >= 1, "UInt width must be positive")
    override val storageBits: Int = bits
    override val canonicalName: String = s"uint$bits"
  }

  /** Two's-complement signed integer with exactly `bits` stored bits. */
  final case class SInt(bits: Int) extends IntegerFormat {
    require(bits >= 2, "SInt width must include a sign and value bit")
    override val storageBits: Int = bits
    override val canonicalName: String = s"sint$bits"
  }

  /**
    * IEEE-754 binary interchange representation.
    * `fractionBits` excludes the implicit leading significand bit.
    */
  final case class IeeeBinary(exponentBits: Int, fractionBits: Int)
      extends ScalarFormat {
    require(exponentBits >= 2, "IEEE binary exponent must contain at least two bits")
    require(fractionBits >= 2, "IEEE binary fraction must contain at least two bits")

    override val storageBits: Int = 1 + exponentBits + fractionBits
    override val isNumeric: Boolean = true
    override val canonicalName: String = (exponentBits, fractionBits) match {
      case (5, 10)  => "ieee-binary16"
      case (8, 23)  => "ieee-binary32"
      case (11, 52) => "ieee-binary64"
      case (15, 112) => "ieee-binary128"
      case _ => s"ieee-binary-e${exponentBits}-f${fractionBits}"
    }
  }

  /**
    * Google Brain floating-point storage format. It is intentionally distinct
    * from [[IeeeBinary]] because bfloat16 is not an IEEE basic interchange
    * format even though both representations use sign/exponent/fraction bits.
    */
  case object BFloat16 extends ScalarFormat {
    override val storageBits: Int = 16
    override val isNumeric: Boolean = true
    override val canonicalName: String = "bfloat16"
  }

  /**
    * Binary fixed-point value. `totalBits` includes a sign bit when signed;
    * `fractionBits` is the number of stored bits below the binary point.
    */
  final case class Fixed(totalBits: Int, fractionBits: Int, signed: Boolean)
      extends ScalarFormat {
    require(totalBits >= 1, "fixed-point width must be positive")
    require(!signed || totalBits >= 2, "signed fixed point requires a sign and value bit")
    require(fractionBits >= 0, "fixed-point fractional width cannot be negative")
    require(
      fractionBits < totalBits,
      "fixed-point representation must retain at least one integral/sign bit"
    )

    override val storageBits: Int = totalBits
    override val isNumeric: Boolean = true
    override val canonicalName: String = {
      val prefix = if (signed) "sfixed" else "ufixed"
      s"$prefix$totalBits-q$fractionBits"
    }
  }

  /**
    * Bit-preserving scalar whose arithmetic meaning is deliberately unknown to
    * the library. `formatId` must be a stable, lowercase semantic identifier.
    */
  final case class Opaque(bits: Int, formatId: String) extends ScalarFormat {
    require(bits >= 1, "opaque scalar width must be positive")
    require(
      ScalarFormat.isCanonicalId(formatId),
      s"opaque format ID '$formatId' is not canonical"
    )

    override val storageBits: Int = bits
    override val isNumeric: Boolean = false
    override val canonicalName: String = s"opaque:$formatId:$bits"
  }

  val binary16: IeeeBinary = IeeeBinary(5, 10)
  /**
    * FrameCommand signedness for integer-like stored representations.
    * Floating-point sign fields do not make their transport signed integer
    * data, while SInt and signed fixed-point values do.
    */
  def signedData(format: ScalarFormat): Boolean = format match {
    case _: SInt                    => true
    case Fixed(_, _, signed)        => signed
    case _                          => false
  }
  val binary32: IeeeBinary = IeeeBinary(8, 23)
  val binary64: IeeeBinary = IeeeBinary(11, 52)
  val binary128: IeeeBinary = IeeeBinary(15, 112)

  private[modularhwcomp] def isCanonicalId(value: String): Boolean =
    value != null && value.matches("[a-z][a-z0-9-]*(\\.[a-z][a-z0-9-]*)+")
}

/** Result of comparing scalar representations at two connected ports. */
sealed trait ScalarCompatibility {
  def directlyConnectable: Boolean
}

object ScalarCompatibility {
  case object Direct extends ScalarCompatibility {
    override val directlyConnectable: Boolean = true
  }

  final case class ExplicitBitCastRequired(reason: String)
      extends ScalarCompatibility {
    require(reason.nonEmpty)
    override val directlyConnectable: Boolean = false
  }

  final case class ExplicitNumericConversionRequired(reason: String)
      extends ScalarCompatibility {
    require(reason.nonEmpty)
    override val directlyConnectable: Boolean = false
  }

  final case class Incompatible(reason: String) extends ScalarCompatibility {
    require(reason.nonEmpty)
    override val directlyConnectable: Boolean = false
  }

  /**
    * Direct wiring is deliberately strict: only identical representations are
    * directly compatible. Equal-width reinterpretation and numeric conversion
    * must be visible as explicit modules in a composition graph.
    */
  def compare(source: ScalarFormat, sink: ScalarFormat): ScalarCompatibility = {
    if (source == sink) Direct
    else if (source.isNumeric && sink.isNumeric)
      ExplicitNumericConversionRequired(
        s"${source.canonicalName} to ${sink.canonicalName} changes numeric representation"
      )
    else if (source.storageBits == sink.storageBits)
      ExplicitBitCastRequired(
        s"${source.canonicalName} to ${sink.canonicalName} changes scalar meaning"
      )
    else
      Incompatible(
        s"${source.canonicalName} and ${sink.canonicalName} have no implicit conversion"
      )
  }
}
