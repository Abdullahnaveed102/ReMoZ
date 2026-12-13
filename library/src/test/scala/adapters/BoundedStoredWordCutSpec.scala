/*
 * ReMoZ | adapters | BoundedStoredWordCutSpec
 *
 * - Split every ALP-RD cut and exact deterministic stored patterns.
 * - Round-trip randomized words under independent source and sink stalls.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

private class BoundedStoredWordCutRoundTrip(
    parameters: BoundedStoredWordCutParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BoundedStoredWordCutWord(parameters)))
    val out = Decoupled(new BoundedStoredWordCutWord(parameters))
  })
  private val splitter = Module(new BoundedStoredWordCutSplitter(parameters))
  private val joiner = Module(new BoundedStoredWordCutJoiner(parameters))
  splitter.io.in <> io.in
  joiner.io.in <> splitter.io.out
  io.out <> joiner.io.out
}

class BoundedStoredWordCutSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedStoredWordCut"

  private val parameters = AlpRdStoredWordCutParameters.binary32
  private val mask32 = (BigInt(1) << 32) - 1

  private def splitReference(word: BigInt, rightWidth: Int): (BigInt, BigInt) = {
    val rightMask = (BigInt(1) << rightWidth) - 1
    (word >> rightWidth, word & rightMask)
  }

  it should "split every ALP-RD cut and exact deterministic stored patterns" in {
    test(new BoundedStoredWordCutSplitter(parameters)) { dut =>
      val patterns = Seq(
        BigInt(0),
        BigInt(1),
        BigInt("80000000", 16),
        BigInt("7f800000", 16),
        BigInt("ff800000", 16),
        BigInt("7fc12345", 16),
        BigInt("ffffffff", 16)
      )
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      for {
        rightWidth <- parameters.minimumRightWidth to parameters.maximumRightWidth
        word <- patterns
      } {
        val (left, right) = splitReference(word, rightWidth)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.storedBits.poke(word.U)
        dut.io.in.bits.rightWidth.poke(rightWidth.U)
        dut.io.in.bits.isValid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.leftBits.expect(left.U)
        dut.io.out.bits.rightBits.expect(right.U)
        dut.io.out.bits.rightWidth.expect(rightWidth.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }
    }
  }

  it should "round-trip randomized words under independent source and sink stalls" in {
    test(new BoundedStoredWordCutRoundTrip(parameters)) { dut =>
      val random = new Random(0x414c505244L)
      val requests = Vector.fill(2048) {
        val word = BigInt(random.nextInt().toLong & 0xffffffffL)
        val rightWidth =
          parameters.minimumRightWidth +
            random.nextInt(parameters.maximumRightWidth -
              parameters.minimumRightWidth + 1)
        (word, rightWidth)
      }
      val expected = mutable.Queue.from(requests)
      var sourceIndex = 0
      var sourceHolding = false
      var observed = 0
      var heldOutput: Option[(BigInt, BigInt, Boolean)] = None
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      while (observed < requests.size && cycles < 30000) {
        if (!sourceHolding && sourceIndex < requests.size &&
            random.nextInt(4) != 0)
          sourceHolding = true
        dut.io.in.valid.poke(sourceHolding.B)
        if (sourceIndex < requests.size) {
          dut.io.in.bits.storedBits.poke(requests(sourceIndex)._1.U)
          dut.io.in.bits.rightWidth.poke(requests(sourceIndex)._2.U)
          dut.io.in.bits.isValid.poke(true.B)
        }
        val sinkReady = random.nextInt(3) != 0
        dut.io.out.ready.poke(sinkReady.B)

        val inputFire =
          sourceHolding && dut.io.in.ready.peek().litToBoolean
        val outputValid = dut.io.out.valid.peek().litToBoolean
        val output = if (outputValid) Some((
          dut.io.out.bits.storedBits.peek().litValue,
          dut.io.out.bits.rightWidth.peek().litValue,
          dut.io.out.bits.isValid.peek().litToBoolean
        )) else None

        heldOutput.foreach(previous =>
          assert(output.contains(previous), "stalled output changed"))
        if (outputValid && sinkReady) {
          val wanted = expected.dequeue()
          assert(output.get._1 == wanted._1)
          assert(output.get._2 == wanted._2)
          assert(output.get._3)
          observed += 1
          heldOutput = None
        } else if (outputValid) heldOutput = output
        else heldOutput = None

        dut.clock.step()
        if (inputFire) {
          sourceIndex += 1
          sourceHolding = false
        }
        cycles += 1
      }
      assert(cycles < 30000)
      assert(sourceIndex == requests.size)
      assert(expected.isEmpty)
    }
  }

  it should "canonicalize illegal splitter requests to an invalid record" in {
    test(new BoundedStoredWordCutSplitter(parameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      for ((word, width, valid) <- Seq(
        (BigInt(1), 15, true),
        (BigInt(1), 32, true),
        (BigInt(1), 0, false),
        (BigInt(0), 0, false)
      )) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.storedBits.poke(word.U)
        dut.io.in.bits.rightWidth.poke(width.U)
        dut.io.in.bits.isValid.poke(valid.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.leftBits.expect(0.U)
        dut.io.out.bits.rightBits.expect(0.U)
        dut.io.out.bits.rightWidth.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject noncanonical join parts and accept every canonical cut" in {
    test(new BoundedStoredWordCutJoiner(parameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      val random = new Random(0x4a4f494eL)
      for (rightWidth <- 16 to 31) {
        val word = BigInt(random.nextInt().toLong & 0xffffffffL)
        val (left, right) = splitReference(word, rightWidth)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.leftBits.poke(left.U)
        dut.io.in.bits.rightBits.poke(right.U)
        dut.io.in.bits.rightWidth.poke(rightWidth.U)
        dut.io.in.bits.isValid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect((word & mask32).U)
        dut.io.out.bits.rightWidth.expect(rightWidth.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }

      val malformed = Seq(
        (BigInt(2), BigInt(0), 31),
        (BigInt(0), BigInt(1) << 16, 16)
      )
      for ((left, right, rightWidth) <- malformed) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.leftBits.poke(left.U)
        dut.io.in.bits.rightBits.poke(right.U)
        dut.io.in.bits.rightWidth.poke(rightWidth.U)
        dut.io.in.bits.isValid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(0.U)
        dut.io.out.bits.rightWidth.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject invalid elaboration ranges" in {
    assertThrows[IllegalArgumentException] {
      BoundedStoredWordCutParameters(1, 1, 1)
    }
    assertThrows[IllegalArgumentException] {
      BoundedStoredWordCutParameters(32, 0, 16)
    }
    assertThrows[IllegalArgumentException] {
      BoundedStoredWordCutParameters(32, 16, 32)
    }
    assertThrows[IllegalArgumentException] {
      BoundedStoredWordCutParameters(32, 20, 19)
    }
  }
}
