/*
 * ReMoZ | manifest | PhysicalRecordLayout
 *
 * Immutable, contributor-owned description of an RTL record layout.
 * - Methods: bundle, register.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.experimental.{EnumMetadataIntrospection, EnumType}
import modularhwcomp.manifest.schema.PayloadType

/**
  * Immutable, contributor-owned description of an RTL record layout.
  *
  * This is ordinary Scala metadata, not a Chisel type factory. Constructing or
  * registering a layout cannot create ports, wires, registers, or callbacks.
  * Field declaration order, nested fields, vector lengths and Bool/UInt/SInt
  * distinctions are explicit. Numeric meaning remains in the exact PayloadType
  * and native contract; this descriptor checks representation only.
  */
sealed trait PhysicalRecordLayout {
  private[registry] def compare(data: Data, path: String): Either[String, Unit]
}

object PhysicalRecordLayout {
  /**
    * Describe a Chisel 3.5 Bundle in Scala declaration order. That supported
    * compiler stores Bundle.elements in reverse declaration order; explicit
    * custom Records instead use OrderedRecord with their actual elements order.
    * The reversal is pure metadata and is applied recursively by the caller.
    */
  def bundle(fieldsInDeclarationOrder: Vector[(String, PhysicalRecordLayout)]): OrderedRecord = {
    require(fieldsInDeclarationOrder != null, "Bundle layout fields cannot be null")
    OrderedRecord(fieldsInDeclarationOrder.reverse)
  }
  /** Bool is deliberately distinct from a one-bit UInt. */
  case object BoolLeaf extends PhysicalRecordLayout {
    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case _: Bool => Right(())
        case _ => Left(s"$path: expected Bool, observed ${data.getClass.getSimpleName}")
      }
  }

  final case class UIntLeaf(bits: Int) extends PhysicalRecordLayout {
    require(bits > 0, "layout UInt width must be positive")
    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case _: Bool => Left(s"$path: expected UInt($bits), observed Bool")
        case value: UInt if value.getWidth == bits => Right(())
        case value: UInt => Left(s"$path: UInt width ${value.getWidth} != $bits")
        case _ => Left(s"$path: expected UInt($bits), observed ${data.getClass.getSimpleName}")
      }
  }

  final case class SIntLeaf(bits: Int) extends PhysicalRecordLayout {
    require(bits > 0, "layout SInt width must be positive")
    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case value: SInt if value.getWidth == bits => Right(())
        case value: SInt => Left(s"$path: SInt width ${value.getWidth} != $bits")
        case _ => Left(s"$path: expected SInt($bits), observed ${data.getClass.getSimpleName}")
      }
  }

  /**
    * A declared ChiselEnum is not interchangeable with an equal-width UInt.
    * Read only its immutable factory identity and literal member encodings;
    * no cast, type factory, callback, wire, or register participates in this
    * representation check. The narrow metadata bridge is pinned to Chisel
    * 3.5.6 and requires upgrade testing before another compiler is advertised.
    */
  final case class EnumLeaf(
      bits: Int, enumIdentity: String, encodings: Vector[(String, BigInt)])
      extends PhysicalRecordLayout {
    require(bits > 0, "layout enum width must be positive")
    require(enumIdentity != null && enumIdentity.nonEmpty,
      "layout enum requires an explicit factory identity")
    require(encodings != null && encodings.nonEmpty,
      "layout enum requires literal member encodings")
    require(encodings.forall { member =>
      member != null && member._1 != null &&
        member._1.matches("[A-Za-z_][A-Za-z0-9_]*") && member._2 != null &&
        member._2 >= 0 && member._2.bitLength <= bits
    }, "layout enum requires legal names and unsigned in-width literal encodings")
    require(encodings.map(_._1).distinct.size == encodings.size,
      "layout enum members must have unique names")
    require(encodings.map(_._2).distinct.size == encodings.size,
      "layout enum members must have unique encodings")

    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case value: EnumType =>
          val observed = EnumMetadataIntrospection.snapshot(value)
          if (observed.bits != bits)
            Left(s"$path: enum width ${observed.bits} != $bits")
          else if (observed.identity != enumIdentity)
            Left(s"$path: enum identity ${observed.identity} != $enumIdentity")
          else if (observed.encodings != encodings)
            Left(s"$path: enum ordered encodings ${observed.encodings} != $encodings")
          else Right(())
        case _ => Left(s"$path: expected Enum($enumIdentity,$bits), observed ${data.getClass.getSimpleName}")
      }
  }

  final case class VectorOf(length: Int, element: PhysicalRecordLayout)
      extends PhysicalRecordLayout {
    require(length > 0, "layout vector length must be positive")
    require(element != null, "layout vector element cannot be null")
    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case vector: Vec[_] if vector.length == length =>
          (0 until length).foldLeft[Either[String, Unit]](Right(())) { (result, lane) =>
            result.flatMap(_ => element.compare(vector(lane), s"$path[$lane]"))
          }
        case vector: Vec[_] => Left(s"$path: vector length ${vector.length} != $length")
        case _ => Left(s"$path: expected Vec($length), observed ${data.getClass.getSimpleName}")
      }
  }

  /** Fields are in the exact order of the physical Record.elements map. */
  final case class OrderedRecord(fields: Vector[(String, PhysicalRecordLayout)])
      extends PhysicalRecordLayout {
    require(fields != null && fields.nonEmpty, "layout record requires fields")
    require(fields.forall { case (name, layout) =>
      name != null && name.matches("[A-Za-z_][A-Za-z0-9_]*") && layout != null
    }, "layout record requires legal field names and non-null layouts")
    require(fields.map(_._1).distinct.size == fields.size,
      "layout record fields must have unique names")
    override private[registry] def compare(data: Data, path: String): Either[String, Unit] =
      data match {
        case record: Record =>
          val observed = record.elements.keys.toVector
          val expected = fields.map(_._1)
          if (observed != expected)
            Left(s"$path: ordered fields $observed != $expected")
          else fields.foldLeft[Either[String, Unit]](Right(())) {
            case (result, (name, layout)) =>
              result.flatMap(_ => layout.compare(record.elements(name), s"$path.$name"))
          }
        case _ => Left(s"$path: expected Record, observed ${data.getClass.getSimpleName}")
      }
  }
}

/**
  * A local immutable registry keyed by the complete semantic payload, including
  * parameters, numeric field meanings, and capacity. There is no global mutable
  * registration and no catch-all schema callback. Register each supported
  * parameter instantiation explicitly. Built-in layouts cannot be replaced.
  */
final class PhysicalRecordLayoutRegistry private (
    val registrations: Vector[(PayloadType, PhysicalRecordLayout)]
) {
  private val byPayload = registrations.toMap

  def register(payload: PayloadType, layout: PhysicalRecordLayout): PhysicalRecordLayoutRegistry = {
    require(payload != null && layout != null, "layout registration cannot contain null")
    require(PhysicalRecordLayoutRegistry.isRecord(payload),
      "contributor layouts require an explicit record payload")
    require(!PhysicalRecordShapeValidator.hasBuiltinRecord(payload),
      "contributor registration cannot shadow a built-in record layout")
    byPayload.get(payload).foreach { previous =>
      val reason = if (previous == layout) "duplicate" else "conflicting"
      throw new IllegalArgumentException(s"$reason layout registration for $payload")
    }
    new PhysicalRecordLayoutRegistry(registrations :+ (payload -> layout))
  }

  private[registry] def get(payload: PayloadType): Option[PhysicalRecordLayout] =
    byPayload.get(payload)
}

object PhysicalRecordLayoutRegistry {
  val empty: PhysicalRecordLayoutRegistry = new PhysicalRecordLayoutRegistry(Vector.empty)

  private def isRecord(payload: PayloadType): Boolean = payload match {
    case _: PayloadType.Record | _: PayloadType.NumericRecord |
         _: PayloadType.NumericBlockRecord | _: PayloadType.ScalarBlockRecord |
         _: PayloadType.FramedNumericRecord => true
    case _ => false
  }
}
