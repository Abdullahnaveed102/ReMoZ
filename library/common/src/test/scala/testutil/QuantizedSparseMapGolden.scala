/*
 * ReMoZ | testutil | QuantizedSparseMapGolden
 *
 * Independent byte and reconstruction model for the unsigned lossy QSM1 format.
 * - Methods: header, compressWithStatistics, compressDenseWithStatistics.
 */

package modularhwcomp.testutil

/**
  * Independent byte and reconstruction model for the unsigned lossy QSM1
  * format.
  *
  * This model intentionally uses ordinary Scala arithmetic instead of calling
  * hardware helpers. It is therefore suitable as the byte-level oracle for
  * complete-pipeline and cycle-characterization tests.
  */
object QuantizedSparseMapGolden {
  final case class Statistics(
      rawBlocks: Int,
      denseBlocks: Int,
      sparseBlocks: Int
  )

  final case class Encoded(bytes: Vector[Int], statistics: Statistics)

  private final case class EncodedBlock(mode: Int, bytes: Vector[Int])

  private def littleEndian(value: BigInt, bytes: Int): Vector[Int] =
    Vector.tabulate(bytes)(index => ((value >> (8 * index)) & 0xff).toInt)

  private def pack(indices: Seq[BigInt], bitWidth: Int): Vector[Int] = {
    require(bitWidth >= 0)
    if (bitWidth == 0) {
      require(indices.forall(_ == 0))
      Vector.empty
    } else {
      val payload = indices.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) =>
          require(value >= 0 && value < (BigInt(1) << bitWidth))
          packed | (value << (index * bitWidth))
      }
      littleEndian(payload, (indices.size * bitWidth + 7) / 8)
    }
  }

  private def encodeBlock(
      values: Seq[BigInt],
      elementBits: Int,
      errorBound: Int
  ): EncodedBlock = {
    require(values.nonEmpty && values.size <= 255)
    val sampleBytes = elementBits / 8
    val step = BigInt(2 * errorBound + 1)
    val indices = values.map(value => (value + errorBound) / step)
    val bitWidth = indices.map(_.bitLength).max
    val densePayload = pack(indices, bitWidth)

    val bitmap = indices.zipWithIndex.foldLeft(BigInt(0)) {
      case (bits, (value, index)) =>
        if (value == 0) bits else bits | (BigInt(1) << index)
    }
    val nonzeros = indices.filter(_ != 0)
    val bitmapBytes = (values.size + 7) / 8
    val sparsePayload = pack(nonzeros, bitWidth)

    val rawBytes = 2 + values.size * sampleBytes
    val denseBytes = 3 + densePayload.size
    val sparseBytes = 3 + bitmapBytes + sparsePayload.size
    val best = Seq(rawBytes, denseBytes, sparseBytes).min

    if (rawBytes == best) {
      EncodedBlock(
        0,
        (Vector(0, values.size) ++
          values.flatMap(value => littleEndian(value, sampleBytes))).toVector
      )
    } else if (denseBytes == best) {
      EncodedBlock(
        1,
        Vector(1, values.size, bitWidth) ++ densePayload
      )
    } else {
      EncodedBlock(
        2,
        Vector(2, values.size, bitWidth) ++
          littleEndian(bitmap, bitmapBytes) ++ sparsePayload
      )
    }
  }

  private def encodeDenseBlock(
      values: Seq[BigInt],
      errorBound: Int
  ): EncodedBlock = {
    require(values.nonEmpty && values.size <= 255)
    val step = BigInt(2 * errorBound + 1)
    val indices = values.map(value => (value + errorBound) / step)
    val bitWidth = indices.map(_.bitLength).max
    EncodedBlock(
      1,
      Vector(1, values.size, bitWidth) ++ pack(indices, bitWidth)
    )
  }

  def header(
      elementBits: Int,
      blockSize: Int,
      errorBound: Int,
      sourceItems: BigInt
  ): Vector[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(blockSize >= 1 && blockSize <= 255)
    require(errorBound >= 1 &&
      BigInt(errorBound) <= ((BigInt(1) << elementBits) - 1) / 2)
    Vector('Q', 'S', 'M', '1').map(_.toInt) ++
      Vector(elementBits, blockSize, 0, 0) ++
      littleEndian(errorBound, 4) ++ littleEndian(sourceItems, 8)
  }

  def compressWithStatistics(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      errorBound: Int
  ): Encoded = {
    val limit = BigInt(1) << elementBits
    require(values.forall(value => value >= 0 && value < limit))
    val blocks = values.grouped(blockSize)
      .map(encodeBlock(_, elementBits, errorBound)).toVector
    Encoded(
      header(elementBits, blockSize, errorBound, values.size) ++
        blocks.flatMap(_.bytes),
      Statistics(
        blocks.count(_.mode == 0),
        blocks.count(_.mode == 1),
        blocks.count(_.mode == 2)
      )
    )
  }


  /** Independent byte oracle for the dense-only QSD1 controlled baseline. */
  def compressDenseWithStatistics(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      errorBound: Int
  ): Encoded = {
    val limit = BigInt(1) << elementBits
    require(values.forall(value => value >= 0 && value < limit))
    val blocks = values.grouped(blockSize)
      .map(encodeDenseBlock(_, errorBound)).toVector
    val denseHeader = Vector('Q', 'S', 'D', '1').map(_.toInt) ++
      Vector(elementBits, blockSize, 0, 0) ++
      littleEndian(errorBound, 4) ++ littleEndian(values.size, 8)
    Encoded(
      denseHeader ++ blocks.flatMap(_.bytes),
      Statistics(0, blocks.size, 0)
    )
  }

  def compressDense(
      values: Seq[BigInt], elementBits: Int, blockSize: Int, errorBound: Int
  ): Vector[Int] =
    compressDenseWithStatistics(values, elementBits, blockSize, errorBound).bytes
  def compress(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      errorBound: Int
  ): Vector[Int] =
    compressWithStatistics(values, elementBits, blockSize, errorBound).bytes

  /** Reconstruct the adaptive stream: raw blocks remain exact. */
  def reconstructAdaptive(
      values: Seq[BigInt],
      elementBits: Int,
      blockSize: Int,
      errorBound: Int
  ): Vector[BigInt] = {
    require(blockSize >= 1 && blockSize <= 255)
    values.grouped(blockSize).flatMap { block =>
      if (encodeBlock(block, elementBits, errorBound).mode == 0) block
      else reconstruct(block, elementBits, errorBound)
    }.toVector
  }

  def reconstruct(
      values: Seq[BigInt],
      elementBits: Int,
      errorBound: Int
  ): Vector[BigInt] = {
    val step = BigInt(2 * errorBound + 1)
    val maximum = (BigInt(1) << elementBits) - 1
    values.map { value =>
      ((value + errorBound) / step * step).min(maximum)
    }.toVector
  }
}
