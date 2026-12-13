/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneTables
 * Compile-time transition tables for the four-lane zfp embedded code.
 */

package modularhwcomp.families.zfp

/**
  * Compile-time transition tables for the four-lane zfp embedded code.
  *
  * `activeCount` is the persistent number of coefficient lanes already exposed
  * by earlier planes. Encoder entries append at most seven LSB-first bits for one
  * plane. Building these constants in Scala stays close to the C state machine
  * without implementing a variable-iteration combinational loop.
  */
private[zfp] object ZfpEmbeddedBitPlaneTables {
  val ActiveCountValues = 8
  val PlanePatterns = 16
  val MaxPlaneBits = 7

  final case class EncoderEntry(bits: Int, bitCount: Int, nextActiveCount: Int)

  /** One exact inverse lookup result for an active-count/seven-bit prefix. */
  final case class DecoderEntry(
      pattern: Int,
      bitCount: Int,
      nextActiveCount: Int,
      valid: Boolean
  ) {
    // [3:0] pattern, [6:4] count, [9:7] next active count, [10] valid.
    def packed: Int =
      pattern | (bitCount << 4) | (nextActiveCount << 7) |
        (if (valid) 1 << 10 else 0)
  }

  private def encodePlane(activeCount: Int, pattern: Int): EncoderEntry = {
    if (activeCount > 4)
      return EncoderEntry(0, 1, 4)

    var n = activeCount
    var remaining = pattern >> n
    var bits = 0
    var bitCount = 0

    def append(bit: Int): Unit = {
      bits |= (bit & 1) << bitCount
      bitCount += 1
    }

    // Coefficients exposed by an earlier plane are emitted directly.
    for (lane <- 0 until n)
      append((pattern >> lane) & 1)

    var continue = n < 4
    while (continue) {
      val anyRemaining = if (remaining != 0) 1 else 0
      append(anyRemaining)
      if (anyRemaining == 0) {
        continue = false
      } else {
        // A zero scans past an inactive lane; a one exposes that lane.
        var exposed = false
        while (n < 3 && !exposed) {
          val laneBit = remaining & 1
          append(laneBit)
          if (laneBit != 0)
            exposed = true
          else {
            remaining >>= 1
            n += 1
          }
        }

        // At lane three, the preceding nonzero group bit implies activation.
        remaining >>= 1
        n += 1
        continue = n < 4
      }
    }

    EncoderEntry(bits, bitCount, n)
  }

  val EncoderEntries: IndexedSeq[EncoderEntry] =
    for {
      activeCount <- 0 until ActiveCountValues
      pattern <- 0 until PlanePatterns
    } yield encodePlane(activeCount, pattern)

  /**
    * Inverts one complete plane from the low seven payload bits.
    *
    * For every legal active count the 16 plane codes are prefix-free. The
    * elaboration-time checks below make that property explicit instead of
    * relying on a priority encoder in hardware. Counts greater than four map
    * to invalid entries and are retained only to fill the three-bit address.
    */
  val DecoderEntries: IndexedSeq[DecoderEntry] =
    for {
      activeCount <- 0 until ActiveCountValues
      prefix <- 0 until (1 << MaxPlaneBits)
    } yield {
      if (activeCount > 4) {
        DecoderEntry(0, 0, 0, valid = false)
      } else {
        val matches = (0 until PlanePatterns).flatMap { pattern =>
          val entry = EncoderEntries(activeCount * PlanePatterns + pattern)
          val mask = (1 << entry.bitCount) - 1
          Option.when((prefix & mask) == entry.bits)(pattern -> entry)
        }
        require(
          matches.size == 1,
          s"zfp plane inverse is not unique: active=$activeCount prefix=$prefix"
        )
        val (pattern, entry) = matches.head
        DecoderEntry(
          pattern,
          entry.bitCount,
          entry.nextActiveCount,
          valid = true
        )
      }
    }
}
