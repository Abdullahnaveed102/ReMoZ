/*
 * ReMoZ | testutil | Sz3NativeReference
 *
 * Host-side oracle for the concrete external-Zstd SZ3 integration tests.
 * - Methods: zstdCompress, zstdDecompress, simplifiedCompress.
 */

package modularhwcomp.testutil

import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters._

/**
  * Host-side oracle for the concrete external-Zstd SZ3 integration tests.
  *
  * The helper deliberately launches the checked-in C/C++ references instead
  * of reimplementing their byte formats in Scala. `sz3_zstd_bridge` produces
  * and consumes the reference wrapper: an eight-byte little-endian decoded-
  * size prefix followed by a level-3 libzstd frame. The controller test strips
  * or restores that prefix at the external-service boundary, where only the
  * raw Zstd frame is exchanged. The complete simplified and original SZ3
  * executables remain independent whole-file oracles.
  */
object Sz3NativeReference {
  private val Utf8 = StandardCharsets.UTF_8

  private lazy val projectRoot: Path = {
    var candidate = Paths.get("").toAbsolutePath.normalize()
    var found: Option[Path] = None
    while (candidate != null && found.isEmpty) {
      val marker =
        candidate.resolve("compressors/01_simple_INT/SZ3_simple_INT/Makefile")
      if (Files.isRegularFile(marker)) {
        found = Some(candidate)
      }
      candidate = candidate.getParent
    }
    found.getOrElse(
      throw new IllegalStateException(
        "cannot locate compressors/01_simple_INT/SZ3_simple_INT from the test directory"))
  }

  private lazy val referenceDir =
    projectRoot.resolve("compressors/01_simple_INT/SZ3_simple_INT")
  private lazy val originalSz3 =
    projectRoot.resolve("compressors/00_original/SZ3/install/bin/sz3")

  private def run(command: Seq[String], directory: Path): String = {
    val process = new ProcessBuilder(command: _*)
      .directory(directory.toFile)
      .redirectErrorStream(true)
      .start()
    val output =
      new String(process.getInputStream.readAllBytes(), Utf8)
    val exitCode = process.waitFor()
    if (exitCode != 0) {
      throw new IllegalStateException(
        s"native command failed ($exitCode): " +
          s"${command.mkString(" ")}\n$output")
    }
    output
  }

  private lazy val nativeToolsReady: Unit = {
    run(Seq("make", "-s", "all"), referenceDir)
    val required = Seq(
      referenceDir.resolve("sz3_int_compress"),
      referenceDir.resolve("sz3_int_decompress"),
      referenceDir.resolve("sz3_zstd_bridge"),
      originalSz3
    )
    required.foreach { executable =>
      if (!Files.isExecutable(executable)) {
        throw new IllegalStateException(
          s"required native SZ3 executable is unavailable: $executable")
      }
    }
  }

  private def withTemporaryDirectory[A](
      prefix: String
  )(body: Path => A): A = {
    val directory = Files.createTempDirectory(prefix)
    try {
      body(directory)
    } finally {
      val paths = Files.walk(directory)
      try {
        paths.iterator().asScala.toSeq
          .sortBy(_.getNameCount)
          .reverse
          .foreach(path => Files.deleteIfExists(path))
      } finally {
        paths.close()
      }
    }
  }

  private def unsigned(bytes: Array[Byte]): Seq[Int] =
    bytes.toSeq.map(_ & 0xff)

  private def writeBytes(path: Path, bytes: Seq[Int]): Unit =
    Files.write(path, bytes.map(_.toByte).toArray)

  private def writeInt32(path: Path, values: Seq[Int]): Unit = {
    val buffer = ByteBuffer
      .allocate(values.size * Integer.BYTES)
      .order(ByteOrder.LITTLE_ENDIAN)
    values.foreach(buffer.putInt)
    Files.write(path, buffer.array())
  }

  private def readInt32(path: Path): Seq[Int] = {
    val bytes = Files.readAllBytes(path)
    require(
      bytes.length % Integer.BYTES == 0,
      s"native int32 output has ${bytes.length} bytes")
    val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    Seq.fill(bytes.length / Integer.BYTES)(buffer.getInt())
  }

  private def transformZstd(
      mode: String,
      bytes: Seq[Int]
  ): Seq[Int] = {
    nativeToolsReady
    withTemporaryDirectory(s"sz3-zstd-$mode-") { directory =>
      val input = directory.resolve("input.bin")
      val output = directory.resolve("output.bin")
      writeBytes(input, bytes)
      run(
        Seq(
          referenceDir.resolve("sz3_zstd_bridge").toString,
          mode,
          input.toString,
          output.toString
        ),
        referenceDir
      )
      unsigned(Files.readAllBytes(output))
    }
  }

  def zstdCompress(staged: Seq[Int]): Seq[Int] =
    transformZstd("compress", staged)

  def zstdDecompress(wrapped: Seq[Int]): Seq[Int] =
    transformZstd("decompress", wrapped)

  def simplifiedCompress(
      values: Seq[Int],
      absoluteErrorBound: Int
  ): Seq[Int] = {
    nativeToolsReady
    withTemporaryDirectory("sz3-simple-compress-") { directory =>
      val input = directory.resolve("input.i32")
      val output = directory.resolve("output.sz3")
      writeInt32(input, values)
      run(
        Seq(
          referenceDir.resolve("sz3_int_compress").toString,
          input.toString,
          "32",
          absoluteErrorBound.toString,
          output.toString
        ),
        referenceDir
      )
      unsigned(Files.readAllBytes(output))
    }
  }

  def simplifiedDecompress(file: Seq[Int]): Seq[Int] = {
    nativeToolsReady
    withTemporaryDirectory("sz3-simple-decompress-") { directory =>
      val input = directory.resolve("input.sz3")
      val output = directory.resolve("output.i32")
      writeBytes(input, file)
      run(
        Seq(
          referenceDir.resolve("sz3_int_decompress").toString,
          input.toString,
          "32",
          output.toString
        ),
        referenceDir
      )
      readInt32(output)
    }
  }

  def originalCompress(
      values: Seq[Int],
      absoluteErrorBound: Int
  ): Seq[Int] = {
    nativeToolsReady
    withTemporaryDirectory("sz3-original-compress-") { directory =>
      val input = directory.resolve("input.i32")
      val output = directory.resolve("output.sz3")
      writeInt32(input, values)
      run(
        Seq(
          originalSz3.toString,
          "-I", "32",
          "-i", input.toString,
          "-z", output.toString,
          "-1", values.size.toString,
          "-M", "ABS", absoluteErrorBound.toString
        ),
        projectRoot
      )
      unsigned(Files.readAllBytes(output))
    }
  }

  def originalDecompress(
      file: Seq[Int],
      sampleCount: Int,
      absoluteErrorBound: Int
  ): Seq[Int] = {
    nativeToolsReady
    withTemporaryDirectory("sz3-original-decompress-") { directory =>
      val input = directory.resolve("input.sz3")
      val output = directory.resolve("output.i32")
      writeBytes(input, file)
      run(
        Seq(
          originalSz3.toString,
          "-I", "32",
          "-z", input.toString,
          "-o", output.toString,
          "-1", sampleCount.toString,
          "-M", "ABS", absoluteErrorBound.toString
        ),
        projectRoot
      )
      readInt32(output)
    }
  }
}
