/*
 * ReMoZ | adapters | FloatingSortableKeySpec
 *
 * - Select only the audited formats and stable key identities.
 * - Exhaustively encode, decode, round-trip, and uniquely map binary16.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import modularhwcomp.api.ScalarFormat
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Evaluates encoder, decoder, and their composition in one combinational
  * settle per input pattern. This keeps exhaustive 16-bit simulation bounded.
  */
private class FloatingSortableKeyCombinationalHarness(
    format: ScalarFormat
) extends Module {
  private val width = FloatingSortableKey.requireParameters(format).width

  val io = IO(new Bundle {
    val storedBits = Input(UInt(width.W))
    val sortableKey = Input(UInt(width.W))
    val encoded = Output(UInt(width.W))
    val decoded = Output(UInt(width.W))
    val roundTripped = Output(UInt(width.W))
  })

  private val encoder = Module(new FloatingSortableKeyEncoder(format))
  private val decoder = Module(new FloatingSortableKeyDecoder(format))
  private val roundTripDecoder = Module(new FloatingSortableKeyDecoder(format))

  encoder.io.in.valid := true.B
  encoder.io.in.bits := io.storedBits
  roundTripDecoder.io.in <> encoder.io.out
  roundTripDecoder.io.out.ready := true.B

  decoder.io.in.valid := true.B
  decoder.io.in.bits := io.sortableKey
  decoder.io.out.ready := true.B

  io.encoded := encoder.io.out.bits
  io.decoded := decoder.io.out.bits
  io.roundTripped := roundTripDecoder.io.out.bits
}

/**
  * Exact stored-bit and finite-order verification. These tests deliberately do
  * not interpret NaNs or claim IEEE totalOrder/floating-point arithmetic.
  */
class FloatingSortableKeySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FloatingSortableKey"

  private def referenceEncode(bits: BigInt, width: Int): BigInt = {
    val signMask = BigInt(1) << (width - 1)
    val valueMask = (BigInt(1) << width) - 1
    if ((bits & signMask) != 0) (~bits) & valueMask else bits ^ signMask
  }

  private def referenceDecode(key: BigInt, width: Int): BigInt = {
    val signMask = BigInt(1) << (width - 1)
    val valueMask = (BigInt(1) << width) - 1
    if ((key & signMask) != 0) key ^ signMask else (~key) & valueMask
  }

  private def exerciseExhaustive16(format: ScalarFormat): Unit = {
    test(new FloatingSortableKeyCombinationalHarness(format)) { dut =>
      val observedKeys = Array.fill[Boolean](1 << 16)(false)
      var raw = 0
      while (raw < (1 << 16)) {
        val pattern = BigInt(raw)
        val encoded = referenceEncode(pattern, 16)
        val decoded = referenceDecode(pattern, 16)

        assert(FloatingSortableKey.encodeStoredBits(pattern, format) == encoded)
        assert(FloatingSortableKey.decodeStoredBits(pattern, format) == decoded)

        dut.io.storedBits.poke(pattern.U)
        dut.io.sortableKey.poke(pattern.U)
        dut.io.encoded.expect(encoded.U)
        dut.io.decoded.expect(decoded.U)
        dut.io.roundTripped.expect(pattern.U)

        assert(!observedKeys(encoded.toInt), s"duplicate key 0x${encoded.toString(16)}")
        observedKeys(encoded.toInt) = true
        raw += 1
      }
      assert(observedKeys.forall(identity), "the 16-bit map was not surjective")
    }
  }

  it should "select only the audited formats and stable key identities" in {
    val accepted = Seq(
      ScalarFormat.binary16 -> FloatingSortableKey.binary16KeyFormat,
      ScalarFormat.BFloat16 -> FloatingSortableKey.bfloat16KeyFormat,
      ScalarFormat.binary32 -> FloatingSortableKey.binary32KeyFormat
    )
    accepted.foreach { case (format, keyFormat) =>
      val selected = FloatingSortableKey.parameters(format).toOption.get
      assert(selected.sourceFormat == format)
      assert(selected.width == format.storageBits)
      assert(selected.keyFormat == keyFormat)
      assert(selected.keyFormat.storageBits == format.storageBits)
    }
    assert(
      FloatingSortableKey.binary16KeyFormat.formatId ==
        "modularhwcomp.floating-sortable-key.ieee-binary16"
    )
    assert(
      FloatingSortableKey.bfloat16KeyFormat.formatId ==
        "modularhwcomp.floating-sortable-key.bfloat16"
    )
    assert(
      FloatingSortableKey.binary32KeyFormat.formatId ==
        "modularhwcomp.floating-sortable-key.ieee-binary32"
    )

    val rejected: Seq[ScalarFormat] = Seq(
      ScalarFormat.binary64,
      ScalarFormat.binary128,
      ScalarFormat.IeeeBinary(6, 9),
      ScalarFormat.UInt(16),
      ScalarFormat.SInt(16),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.Opaque(16, "test.unsupported-format"),
      null.asInstanceOf[ScalarFormat]
    )
    rejected.foreach { format =>
      assert(FloatingSortableKey.parameters(format).isLeft)
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(new FloatingSortableKeyEncoder(format))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(new FloatingSortableKeyDecoder(format))
      }
    }

    assertThrows[IllegalArgumentException] {
      FloatingSortableKey.encodeStoredBits(BigInt(-1), ScalarFormat.binary16)
    }
    assertThrows[IllegalArgumentException] {
      FloatingSortableKey.decodeStoredBits(BigInt(1) << 16, ScalarFormat.binary16)
    }
    assertThrows[IllegalArgumentException] {
      FloatingSortableKey.encodeStoredBits(
        null.asInstanceOf[BigInt],
        ScalarFormat.binary16
      )
    }
  }

  it should "exhaustively encode, decode, round-trip, and uniquely map binary16" in {
    exerciseExhaustive16(ScalarFormat.binary16)
  }

  it should "exhaustively encode, decode, round-trip, and uniquely map bfloat16" in {
    exerciseExhaustive16(ScalarFormat.BFloat16)
  }

  it should "match deterministic special patterns and randomized binary32 patterns" in {
    val specials = Seq(
      BigInt("00000000", 16), // +zero
      BigInt("80000000", 16), // -zero
      BigInt("00000001", 16), // minimum positive subnormal
      BigInt("80000001", 16), // minimum negative subnormal
      BigInt("007fffff", 16), // maximum positive subnormal
      BigInt("00800000", 16), // minimum positive normal
      BigInt("3f800000", 16), // +1.0
      BigInt("bf800000", 16), // -1.0
      BigInt("7f7fffff", 16), // maximum positive finite
      BigInt("ff7fffff", 16), // maximum-magnitude negative finite
      BigInt("7f800000", 16), // +infinity
      BigInt("ff800000", 16), // -infinity
      BigInt("7f800001", 16), // signaling NaN payload
      BigInt("7fc00000", 16), // quiet NaN
      BigInt("ffc12345", 16), // signed quiet NaN payload
      BigInt("ffffffff", 16)
    )
    val random = new Random(0x5033324bL)
    val randomPatterns =
      Vector.fill(8192)(BigInt(random.nextInt().toLong & 0xffffffffL))
    val patterns = (specials ++ randomPatterns).distinct

    test(new FloatingSortableKeyCombinationalHarness(ScalarFormat.binary32)) {
      dut =>
        val keys = scala.collection.mutable.HashSet.empty[BigInt]
        patterns.foreach { pattern =>
          val encoded = referenceEncode(pattern, 32)
          dut.io.storedBits.poke(pattern.U)
          dut.io.sortableKey.poke(pattern.U)
          dut.io.encoded.expect(encoded.U)
          dut.io.decoded.expect(referenceDecode(pattern, 32).U)
          dut.io.roundTripped.expect(pattern.U)
          assert(keys.add(encoded), "distinct binary32 inputs collided")
        }
    }
  }

  it should "place every finite binary16 representation in numeric order" in {
    // Negative finite encodings descend in raw magnitude from the most
    // negative value to -0; nonnegative encodings ascend from +0.
    val numericOrder =
      (0xfbff to 0x8000 by -1).iterator ++
        (0x0000 to 0x7bff).iterator
    var previous: Option[BigInt] = None
    var count = 0
    numericOrder.foreach { raw =>
      val exponent = (raw >>> 10) & 0x1f
      assert(exponent != 0x1f)
      val key = FloatingSortableKey.encodeStoredBits(
        BigInt(raw),
        ScalarFormat.binary16
      )
      previous.foreach(old => assert(old < key, s"nonmonotone finite key at 0x${raw.toHexString}"))
      previous = Some(key)
      count += 1
    }
    assert(count == 63488)
  }

  it should "match finite binary32 numeric order on randomized pairs" in {
    val random = new Random(0x32f10a7L)
    def nextFiniteBits(): Int = {
      var bits = 0
      do bits = random.nextInt()
      while (((bits >>> 23) & 0xff) == 0xff)
      bits
    }
    var index = 0
    while (index < 100000) {
      val a = nextFiniteBits()
      val b = nextFiniteBits()
      val numeric = java.lang.Float.compare(
        java.lang.Float.intBitsToFloat(a),
        java.lang.Float.intBitsToFloat(b)
      )
      val aKey = FloatingSortableKey.encodeStoredBits(
        BigInt(a.toLong & 0xffffffffL),
        ScalarFormat.binary32
      )
      val bKey = FloatingSortableKey.encodeStoredBits(
        BigInt(b.toLong & 0xffffffffL),
        ScalarFormat.binary32
      )
      val keyOrder = aKey.compare(bKey)
      assert(
        Integer.signum(numeric) == Integer.signum(keyOrder),
        f"finite order mismatch: 0x$a%08x versus 0x$b%08x"
      )
      index += 1
    }
  }

  private def exerciseStalls(
      format: ScalarFormat,
      encoder: Boolean,
      seed: Long
  ): Unit = {
    val selected = FloatingSortableKey.requireParameters(format)
    val width = selected.width
    val mask = (BigInt(1) << width) - 1
    val random = new Random(seed)
    val values =
      Vector.fill(512)(BigInt(random.nextLong()) & mask) ++
        Vector(BigInt(0), mask, BigInt(1) << (width - 1))

    def expected(value: BigInt): BigInt =
      if (encoder) referenceEncode(value, width)
      else referenceDecode(value, width)

    if (encoder) {
      test(new FloatingSortableKeyEncoder(format)) { dut =>
        var sourceIndex = 0
        var sourceHolding = false
        var observed = 0
        var heldOutput: Option[BigInt] = None
        var cycles = 0
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)

        while (observed < values.size && cycles < 10000) {
          if (!sourceHolding && sourceIndex < values.size && random.nextInt(3) != 0)
            sourceHolding = true
          dut.io.in.valid.poke(sourceHolding.B)
          if (sourceIndex < values.size)
            dut.io.in.bits.poke(values(sourceIndex).U)

          val ready = random.nextInt(4) != 0
          dut.io.out.ready.poke(ready.B)
          val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
          val outputValid = dut.io.out.valid.peek().litToBoolean
          assert(dut.io.in.ready.peek().litToBoolean == ready)

          heldOutput.foreach { held =>
            assert(outputValid, "encoder withdrew a stalled output")
            assert(dut.io.out.bits.peek().litValue == held)
          }
          if (outputValid) {
            val current = dut.io.out.bits.peek().litValue
            assert(current == expected(values(observed)))
            if (ready) {
              observed += 1
              heldOutput = None
            } else heldOutput = Some(current)
          }
          dut.clock.step()
          if (inputFire) {
            sourceIndex += 1
            sourceHolding = false
          }
          cycles += 1
        }
        assert(cycles < 10000 && observed == values.size)
      }
    } else {
      test(new FloatingSortableKeyDecoder(format)) { dut =>
        var sourceIndex = 0
        var sourceHolding = false
        var observed = 0
        var heldOutput: Option[BigInt] = None
        var cycles = 0
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)

        while (observed < values.size && cycles < 10000) {
          if (!sourceHolding && sourceIndex < values.size && random.nextInt(3) != 0)
            sourceHolding = true
          dut.io.in.valid.poke(sourceHolding.B)
          if (sourceIndex < values.size)
            dut.io.in.bits.poke(values(sourceIndex).U)

          val ready = random.nextInt(4) != 0
          dut.io.out.ready.poke(ready.B)
          val inputFire = sourceHolding && dut.io.in.ready.peek().litToBoolean
          val outputValid = dut.io.out.valid.peek().litToBoolean
          assert(dut.io.in.ready.peek().litToBoolean == ready)

          heldOutput.foreach { held =>
            assert(outputValid, "decoder withdrew a stalled output")
            assert(dut.io.out.bits.peek().litValue == held)
          }
          if (outputValid) {
            val current = dut.io.out.bits.peek().litValue
            assert(current == expected(values(observed)))
            if (ready) {
              observed += 1
              heldOutput = None
            } else heldOutput = Some(current)
          }
          dut.clock.step()
          if (inputFire) {
            sourceIndex += 1
            sourceHolding = false
          }
          cycles += 1
        }
        assert(cycles < 10000 && observed == values.size)
      }
    }
  }

  it should "preserve encoder output under randomized source and sink stalls" in {
    exerciseStalls(ScalarFormat.binary32, encoder = true, seed = 0x31e0c0deL)
  }

  it should "preserve decoder output under randomized source and sink stalls" in {
    exerciseStalls(ScalarFormat.BFloat16, encoder = false, seed = 0xdec0de16L)
  }
}
