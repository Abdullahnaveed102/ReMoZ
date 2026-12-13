/*
 * ReMoZ | testutil | RepresentativeFrameDataSpec
 *
 * - Load selected little-endian chunks and retain the final partial chunk.
 * - Seek to selected raw-byte chunks and retain unsigned tail bytes.
 */

package modularhwcomp.testutil

import java.nio.file.{Files, Paths}
import java.util.UUID

import org.scalatest.flatspec.AnyFlatSpec

class RepresentativeFrameDataSpec extends AnyFlatSpec {
  behavior of "RepresentativeFrameData"

  private def workspaceFile(name: String) = {
    val directory = Paths.get(
      "test_run_dir",
      "RepresentativeFrameDataSpec_" + UUID.randomUUID().toString
    )
    Files.createDirectories(directory)
    directory.resolve(name)
  }

  it should "load selected little-endian chunks and retain the final partial chunk" in {
    val path = workspaceFile("values_u16le.dat")
    val values = Seq(0, 1, 255, 256, 4095, 17, 65535)
    val bytes = values.flatMap(value =>
      Seq((value & 0xff).toByte, ((value >> 8) & 0xff).toByte)).toArray
    Files.write(path, bytes)

    try {
      val chunks = RepresentativeFrameData.loadLittleEndianUInt16Chunks(
        path.toString,
        chunkValues = 3,
        indices = Seq(0, 2)
      )
      assert(chunks.map(_.index) == Seq(0, 2))
      assert(chunks.forall(_.chunkCount == 3))
      assert(chunks.head.startElement == 0)
      assert(chunks.head.values == Vector(0, 1, 255).map(BigInt(_)))
      assert(!chunks.head.isFinal)
      assert(chunks.last.startElement == 6)
      assert(chunks.last.values == Vector(BigInt(65535)))
      assert(chunks.last.isFinal)
    } finally {
      Files.deleteIfExists(path)
      Files.deleteIfExists(path.getParent)
    }
  }
  it should "seek to selected raw-byte chunks and retain unsigned tail bytes" in {
    val path = workspaceFile("raw_bytes.dat")
    Files.write(
      path,
      Array[Byte](0, 1, 127, 128.toByte, 255.toByte, 42, 99))

    try {
      val chunks = RepresentativeFrameData.loadByteChunks(
        path.toString,
        chunkBytes = 3,
        indices = Seq(1, 2)
      )
      assert(chunks.map(_.index) == Seq(1, 2))
      assert(chunks.forall(_.chunkCount == 3))
      assert(chunks.head.startByte == 3)
      assert(chunks.head.bytes == Vector(128, 255, 42))
      assert(!chunks.head.isFinal)
      assert(chunks.last.startByte == 6)
      assert(chunks.last.bytes == Vector(99))
      assert(chunks.last.isFinal)

      assertThrows[IllegalArgumentException] {
        RepresentativeFrameData.loadByteChunks(
          path.toString, chunkBytes = 3, indices = Seq(3))
      }
    } finally {
      Files.deleteIfExists(path)
      Files.deleteIfExists(path.getParent)
    }
  }

  it should "reject duplicate indices and odd-length inputs" in {
    assertThrows[IllegalArgumentException] {
      RepresentativeFrameData.parseChunkIndices("1,2,1")
    }

    val path = workspaceFile("odd.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    try {
      assertThrows[IllegalArgumentException] {
        RepresentativeFrameData.loadLittleEndianUInt16Chunks(
          path.toString,
          chunkValues = 2,
          indices = Seq(0)
        )
      }
    } finally {
      Files.deleteIfExists(path)
      Files.deleteIfExists(path.getParent)
    }
  }
}
