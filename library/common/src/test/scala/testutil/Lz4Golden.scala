/*
 * ReMoZ | testutil | Lz4Golden
 *
 * Independent software model for the raw LZ4 block and local `L4I1` wrapper.
 * - Methods: encodeBlock, wrap, decodeBlock.
 */

package modularhwcomp.testutil

/** Independent software model for the raw LZ4 block and local `L4I1` wrapper. */
object Lz4Golden {
  final case class Sequence(
      literals: Vector[Int],
      offset: Int = 0,
      matchLength: Int = 0
  ) {
    require(literals.forall(byte => byte >= 0 && byte <= 255))
    require((offset == 0) == (matchLength == 0))
    require(offset >= 0 && offset <= 65535)
    require(matchLength == 0 || matchLength >= 4)
  }

  private def extensions(extra: Int): Vector[Int] = {
    require(extra >= 0)
    Vector.fill(extra / 255)(255) :+ (extra % 255)
  }

  def encodeBlock(sequences: Seq[Sequence]): Vector[Int] = {
    require(sequences.nonEmpty)
    sequences.zipWithIndex.flatMap { case (sequence, index) =>
      require(sequence.matchLength != 0 || index == sequences.size - 1)
      val literalNibble = math.min(sequence.literals.size, 15)
      val matchCode =
        if (sequence.matchLength == 0) 0 else sequence.matchLength - 4
      val token = (literalNibble << 4) | math.min(matchCode, 15)
      Vector(token) ++
        (if (sequence.literals.size >= 15)
           extensions(sequence.literals.size - 15)
         else Vector.empty) ++
        sequence.literals ++
        (if (sequence.matchLength == 0) Vector.empty
         else Vector(sequence.offset & 0xff, (sequence.offset >>> 8) & 0xff)) ++
        (if (matchCode >= 15) extensions(matchCode - 15)
         else Vector.empty)
    }.toVector
  }

  def wrap(elementBits: Int, sourceBytes: Int, payload: Seq[Int]): Vector[Int] = {
    require(Seq(8, 16, 32).contains(elementBits))
    require(sourceBytes >= 0)
    require(payload.nonEmpty)
    def u64(value: BigInt): Vector[Int] =
      (0 until 8).map(index => ((value >> (8 * index)) & 0xff).toInt).toVector
    Vector('L', '4', 'I', '1').map(_.toInt) ++
      Vector(elementBits, 0, 0, 0) ++
      u64(sourceBytes) ++ u64(payload.size) ++ payload
  }

  def decodeBlock(payload: Seq[Int], expectedBytes: Int): Vector[Int] = {
    val input = payload.toVector
    val output = scala.collection.mutable.ArrayBuffer.empty[Int]
    var index = 0
    while (index < input.size) {
      val token = input(index)
      index += 1
      var literalLength = token >>> 4
      if (literalLength == 15) {
        var extension = 255
        while (extension == 255) {
          require(index < input.size)
          extension = input(index)
          index += 1
          literalLength += extension
        }
      }
      require(index + literalLength <= input.size)
      output ++= input.slice(index, index + literalLength)
      index += literalLength
      if (index < input.size) {
        require(index + 2 <= input.size)
        val offset = input(index) | (input(index + 1) << 8)
        index += 2
        require(offset > 0 && offset <= output.size)
        var matchLength = (token & 15) + 4
        if ((token & 15) == 15) {
          var extension = 255
          while (extension == 255) {
            require(index < input.size)
            extension = input(index)
            index += 1
            matchLength += extension
          }
        }
        (0 until matchLength).foreach { _ =>
          output += output(output.size - offset)
        }
      }
    }
    require(output.size == expectedBytes)
    output.toVector
  }
}
