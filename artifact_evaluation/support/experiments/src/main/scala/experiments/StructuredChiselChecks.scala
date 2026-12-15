/*
 * ReMoZ | experiments | StructuredChiselChecks
 *
 * A deliberately capable explicit-Chisel comparator, independent of CoMo schemas.
 * - Method: shape.
 */

package modularhwcomp.experiments.r84

import chisel3._
import chisel3.experimental.{BaseModule, DataMirror, EnumMetadataIntrospection, EnumType}
import chisel3.util.DecoupledIO
import scala.collection.mutable

/** A deliberately capable explicit-Chisel comparator, independent of CoMo schemas.
  * These checks are study-local reusable infrastructure, not per-edge boilerplate.
  * PortOwnerIntrospection is the shared pinned-Chisel identity shim, not a codec
  * schema/checker. Runtime values, progress, and configuration agreement remain
  * test obligations in both arms.
  */
object StructuredChiselChecks {
  final case class Meaning(numeric: String, grammar: String, role: String,
      boundary: String, ordering: String = "in-order")
  final case class Endpoint[T <: Data](key: String, port: DecoupledIO[T],
      output: Boolean, meaning: Meaning, shape: String)

  def shape(data: Data): String = data match {
    case value: Bool => "Bool"
    case value: EnumType =>
      val e = EnumMetadataIntrospection.snapshot(value)
      s"Enum(${e.identity},${e.bits},${e.encodings.mkString(",")})"
    case value: UInt => s"UInt(${value.getWidth})"
    case value: SInt => s"SInt(${value.getWidth})"
    case value: Vec[_] => value.map(shape).mkString("Vec[", ",", "]")
    case value: Record => value.elements.toVector.map { case (name, child) =>
      s"$name:${shape(child)}" }.mkString("Record{", ",", "}")
    case other => throw new IllegalArgumentException(s"unsupported typed field $other")
  }

  final class Checker(expected: Set[String]) {
    private val bound = mutable.Map.empty[String, Endpoint[_ <: Data]]
    private val accounted = mutable.Set.empty[String]
    private var edges = 0
    private var sealedState = false
    private def open(): Unit = require(!sealedState, "structured checker is sealed")
    def bind[T <: Data](owner: BaseModule, key: String, port: DecoupledIO[T],
        output: Boolean, meaning: Meaning, expectedBits: Data): Endpoint[T] = {
      open()
      require(expected.contains(key), s"unknown endpoint $key")
      require(!bound.contains(key) && !bound.values.exists(_.port eq port),
        s"duplicate physical binding $key")
      require(DataMirror.isIO(port) && PortOwnerIntrospection.ownerOf(port).contains(owner),
        s"wrong owner for $key")
      require(PortOwnerIntrospection.relativePathOf(owner, port) == key.split('.').last,
        s"wrong child IO path for $key")
      require(DataMirror.directionOf(port.valid) ==
        (if (output) ActualDirection.Output else ActualDirection.Input),
        s"wrong ready/valid direction for $key")
      val actual = shape(port.bits)
      require(actual == shape(expectedBits), s"physical shape mismatch for $key")
      val endpoint = Endpoint(key, port, output, meaning, actual)
      bound += key -> endpoint
      endpoint
    }
    private def account(endpoint: Endpoint[_ <: Data]): Unit = {
      open()
      require(bound.get(endpoint.key).exists(_ eq endpoint), "foreign binding token")
      require(!accounted(endpoint.key), s"duplicate endpoint consumption ${endpoint.key}")
      accounted += endpoint.key
    }
    def connect[T <: Data](source: Endpoint[T], sink: Endpoint[T]): Unit = {
      require(source.output && !sink.output, "connection directions disagree")
      require(source.shape == sink.shape, "connected payload shapes disagree")
      require(source.meaning == sink.meaning, s"semantic mismatch ${source.key} -> ${sink.key}")
      account(source); account(sink)
      sink.port <> source.port
      edges += 1
    }
    def parentOrExternal(endpoint: Endpoint[_ <: Data]): Unit = account(endpoint)
    def seal(): (Int, Int) = {
      open()
      require(bound.keySet.toSet == expected && accounted.toSet == expected,
        "unaccounted advertised endpoint")
      sealedState = true
      (edges, accounted.size)
    }
  }
}
