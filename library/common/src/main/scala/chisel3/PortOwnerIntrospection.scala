/*
 * ReMoZ | chisel3 | PortOwnerIntrospection
 *
 * Identify the module that owns a Chisel port.
 * - Return the relative path and leaf name used for port binding.
 */

package chisel3

import chisel3.experimental.BaseModule

/**
  * Narrow compatibility shim for the Chisel 3.5.6 ownership information that
  * is package-visible but absent from DataMirror.
  *
  * Keeping this access in the Chisel package avoids reflection. Callers use it
  * only during elaboration to prove that a bound contract port is an IO member
  * of the claimed physical module instance.
  */
object PortOwnerIntrospection {
  def ownerOf(data: Data): Option[BaseModule] = {
    require(data != null, "physical data cannot be null")
    data._parent
  }

  /**
    * Return the complete child-IO-relative path containing one exact Data
    * object. The root IO record is omitted, so a direct `io.out` port returns
    * `out`, while `io.channel.out` returns `channel.out`.
    *
    * The lookup walks the owner's actual bound IO aggregate by object identity.
    * It is therefore available while a parent is wiring a closed child, before
    * FIRRTL target strings have been assigned. Keeping every path segment is
    * important: two nested interfaces may legally contain equal leaf names.
    */
  def relativePathOf(owner: BaseModule, data: Data): String = {
    require(owner != null, "physical module owner cannot be null")
    require(data != null, "physical data cannot be null")

    def nested(record: Record, prefix: Vector[String]): Vector[String] =
      record.elements.toVector.flatMap { case (name, child) =>
        val path = prefix :+ name
        if (child eq data) Vector(path.mkString("."))
        else child match {
          case inner: Record => nested(inner, path)
          case _ => Vector.empty
        }
      }

    val matches = owner.getModulePorts.toVector.flatMap {
      case record: Record => nested(record, Vector.empty)
      case direct if direct eq data => direct.seedOpt.toVector
      case _ => Vector.empty
    }
    require(matches.size == 1,
      s"physical data must resolve to exactly one child IO path, found ${matches.size}")
    matches.head
  }

  /** Backward-compatible leaf-only view for non-contract callers. */
  def leafNameOf(owner: BaseModule, data: Data): String =
    relativePathOf(owner, data).split('.').last
}
