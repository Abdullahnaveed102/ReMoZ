/*
 * ReMoZ | testutil | Mgard64Reference
 *
 * Load the 64-element MGARD reference vector from test resources.
 * - Return the fixture bytes in little-endian order.
 */

package modularhwcomp.testutil

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

/** Immutable 64-element little-endian vector fixture, loaded from the test
  * classpath rather than a sibling checkout or simulator working directory.
  * Expected words originate in the retained upstream/model references, not in RTL.
  */
object Mgard64Reference {
  private val manifestDigest = "2c805694d1e2e6d58c374575400bf2426ee19236354901aae7b56a764222a8a0"
  private def sha(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"${b & 255}%02x").mkString
  private lazy val entries: Map[String, Array[Byte]] = {
    val in = Option(getClass.getResourceAsStream("/mgard64/reference.tsv"))
      .getOrElse(throw new IllegalStateException("missing MGARD64 test-vector resource"))
    val manifest = try in.readAllBytes() finally in.close()
    require(sha(manifest) == manifestDigest, "MGARD64 golden manifest does not match its pinned digest")
    val rows = new String(manifest, StandardCharsets.US_ASCII).linesIterator.map { line =>
      val f = line.split("\t", -1)
      require(f.length == 5 && f(2) == "64" && f(0).matches("[a-z0-9_]+\\.bin"), "invalid MGARD64 fixture entry")
      val bytesPerValue = f(1) match {
        case "binary32le" => 4
        case "int64le" => 8
        case other => throw new IllegalArgumentException("invalid MGARD64 datatype: " + other)
      }
      require(f(4).length == 64 * bytesPerValue * 2 && f(4).matches("[0-9a-f]+"), "invalid MGARD64 fixture extent")
      val bytes = f(4).grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
      require(sha(bytes) == f(3), "MGARD64 fixture digest mismatch: " + f(0))
      f(0) -> bytes
    }.toVector
    require(rows.size == 15 && rows.toMap.size == rows.size, "missing or duplicated MGARD64 vector")
    rows.toMap
  }
  def bytes(name: String): Array[Byte] = entries.getOrElse(name,
    throw new IllegalArgumentException("unknown MGARD64 fixture: " + name)).clone()
}
