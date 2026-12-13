/*
 * ReMoZ | testutil | RepresentativeFrameData
 *
 * Workspace-dataset loader used only by gated characterization suites.
 * - Methods: parseChunkIndices, loadLittleEndianUInt16Chunks, loadByteChunks.
 */

package modularhwcomp.testutil

import java.nio.ByteBuffer
import java.nio.file.{Files, Paths, StandardOpenOption}

/**
  * Workspace-dataset loader used only by gated characterization suites.
  *
  * Supported source contracts are explicit little-endian uint16 and uninterpreted
  * raw bytes. Callers select native hardware-sized chunks by index, so only the
  * requested chunks become boxed Scala vectors. The final short chunk is retained.
  */
object RepresentativeFrameData {
  final case class UInt16Chunk(
      index: Int,
      chunkCount: Int,
      startElement: Long,
      values: Vector[BigInt]
  ) {
    require(index >= 0 && index < chunkCount)
    require(startElement >= 0)
    require(values.nonEmpty)

    def isFinal: Boolean = index == chunkCount - 1
  }

  /** One raw-byte hardware frame read without reinterpreting its contents. */
  final case class ByteChunk(
      index: Int,
      chunkCount: Int,
      startByte: Long,
      bytes: Vector[Int]
  ) {
    require(index >= 0 && index < chunkCount)
    require(startByte >= 0)
    require(bytes.nonEmpty)

    def isFinal: Boolean = index == chunkCount - 1
  }

  def parseChunkIndices(text: String): Vector[Int] = {
    val parsed = text.split(",").iterator
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(_.toInt)
      .toVector
    require(parsed.nonEmpty, "at least one dataset chunk index is required")
    require(parsed.forall(_ >= 0), "dataset chunk indices must be nonnegative")
    require(parsed.distinct.size == parsed.size,
      "dataset chunk indices must be unique")
    parsed
  }

  def loadLittleEndianUInt16Chunks(
      pathText: String,
      chunkValues: Int,
      indices: Seq[Int]
  ): Vector[UInt16Chunk] = {
    require(chunkValues > 0, "chunkValues must be positive")
    require(indices.nonEmpty, "at least one chunk index is required")
    require(indices.distinct.size == indices.size,
      "chunk indices must be unique")

    val path = Paths.get(pathText)
    val fileBytes = Files.size(path)
    require(fileBytes > 0, "representative dataset must not be empty")
    require((fileBytes & 1L) == 0L,
      "representative dataset must be uint16 aligned")

    val elementCount = fileBytes / 2L
    val chunkCountLong = (elementCount + chunkValues - 1L) / chunkValues
    require(chunkCountLong <= Int.MaxValue,
      "representative dataset has too many addressable chunks")
    val chunkCount = chunkCountLong.toInt
    require(indices.forall(index => index >= 0 && index < chunkCount),
      s"chunk index outside 0..${chunkCount - 1}")

    val channel = Files.newByteChannel(path, StandardOpenOption.READ)
    try {
      indices.toVector.map { index =>
        val start = index.toLong * chunkValues
        val length = math.min(chunkValues.toLong, elementCount - start).toInt
        val buffer = ByteBuffer.allocate(2 * length)
        channel.position(2L * start)
        while (buffer.hasRemaining) {
          require(channel.read(buffer) > 0,
            s"unexpected end of representative dataset at element $start")
        }
        val bytes = buffer.array()
        val values = Vector.tabulate(length) { lane =>
          val byteOffset = 2 * lane
          val low = bytes(byteOffset) & 0xff
          val high = bytes(byteOffset + 1) & 0xff
          BigInt(low | (high << 8))
        }
        UInt16Chunk(index, chunkCount, start, values)
      }
    } finally {
      channel.close()
    }
  }
  /**
    * Reads selected raw-byte frames with bounded storage.
    *
    * This path seeks directly to each requested byte range and never reads the
    * complete source file into the test JVM.
    */
  def loadByteChunks(
      pathText: String,
      chunkBytes: Int,
      indices: Seq[Int]
  ): Vector[ByteChunk] = {
    require(chunkBytes > 0, "chunkBytes must be positive")
    require(indices.nonEmpty, "at least one chunk index is required")
    require(indices.distinct.size == indices.size,
      "chunk indices must be unique")

    val path = Paths.get(pathText)
    val fileBytes = Files.size(path)
    require(fileBytes > 0, "representative dataset must not be empty")
    val chunkCountLong = (fileBytes + chunkBytes - 1L) / chunkBytes
    require(chunkCountLong <= Int.MaxValue,
      "representative dataset has too many addressable chunks")
    val chunkCount = chunkCountLong.toInt
    require(indices.forall(index => index >= 0 && index < chunkCount),
      s"chunk index outside 0..${chunkCount - 1}")

    val channel = Files.newByteChannel(path, StandardOpenOption.READ)
    try {
      indices.toVector.map { index =>
        val start = index.toLong * chunkBytes
        val length = math.min(chunkBytes.toLong, fileBytes - start).toInt
        val buffer = ByteBuffer.allocate(length)
        channel.position(start)
        while (buffer.hasRemaining) {
          require(channel.read(buffer) > 0,
            s"unexpected end of representative dataset at byte $start")
        }
        ByteChunk(
          index, chunkCount, start,
          buffer.array().iterator.map(_ & 0xff).toVector)
      }
    } finally {
      channel.close()
    }
  }
}
