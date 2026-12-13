/*
 * ReMoZ | chisel3 | EnumMetadataIntrospection
 *
 * Immutable enum representation metadata for the pinned Chisel 3.5.6 build.
 * - Method: snapshot.
 */

package chisel3.experimental

/**
  * Immutable enum representation metadata for the pinned Chisel 3.5.6 build.
  *
  * EnumType.factory is Scala-package-private although its JVM getter is public.
  * This narrow package-bound shim reads already-declared names/literal values;
  * it does not expose the factory, instantiate Data, cast signals, invoke a
  * generative callback, or add hardware. A Chisel upgrade must rerun enum and
  * checked/plain RTL correspondence tests before this bridge is reused.
  */
object EnumMetadataIntrospection {
  final case class Snapshot(
      bits: Int, identity: String, encodings: Vector[(String, BigInt)])

  def snapshot(value: EnumType): Snapshot = {
    require(value != null, "enum metadata requires a non-null EnumType")
    val factory = value.factory
    Snapshot(value.getWidth, factory.getClass.getName.stripSuffix("$"),
      factory.allNames.zip(factory.all.map(_.litValue)).toVector)
  }
}
