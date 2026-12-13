/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameHeaderSpec
 *
 * - Match the independent little-endian oracle for every block size.
 * - Admit the inclusive UInt32 block-index limit and reject the next count for every
 *   block size.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Independent byte-level reference for the frozen BOL1 grammar. */
private object Binary32OddLatticeFrameHeaderOracle {
  final case class Header(
      blockSize: Int,
      errorBoundBits: BigInt,
      sourceItemCount: BigInt)

  final case class Transfer(
      data: Int,
      nBytes: Int,
      frameStart: Boolean,
      frameEnd: Boolean)

  def maxSourceItems(blockSize: Int): BigInt =
    BigInt(blockSize) << 32

  def bytes(header: Header): Vector[Int] =
    Vector('B', 'O', 'L', '1', 32, header.blockSize, 0, 0) ++
      (0 until 4).map { index =>
        ((header.errorBoundBits >> (8 * index)) & 0xff).toInt
      } ++
      (0 until 8).map { index =>
        ((header.sourceItemCount >> (8 * index)) & 0xff).toInt
      }

  val directedBounds: Vector[BigInt] = Vector(
    BigInt("00000001", 16), // minimum positive subnormal
    BigInt("007fffff", 16), // maximum positive subnormal
    BigInt("00800000", 16), // minimum positive normal
    BigInt("3dcccccd", 16), // approximately 0.1, stored as raw bits
    BigInt("3f800000", 16), // 1.0
    BigInt("7f7fffff", 16)  // maximum positive finite binary32
  )
}

class Binary32OddLatticeFrameHeaderSerializerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeFrameHeaderSerializer"

  import Binary32OddLatticeFrameHeaderOracle._

  private def initialize(
      dut: Binary32OddLatticeFrameHeaderSerializer): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
  }

  private def pokeHeader(
      dut: Binary32OddLatticeFrameHeaderSerializer,
      header: Header): Unit = {
    dut.io.in.bits.blockSize.poke(header.blockSize.U)
    dut.io.in.bits.errorBoundBits.poke(header.errorBoundBits.U(32.W))
    dut.io.in.bits.sourceItemCount.poke(header.sourceItemCount.U(64.W))
  }

  private def submit(
      dut: Binary32OddLatticeFrameHeaderSerializer,
      header: Header): Unit = {
    pokeHeader(dut, header)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def collectWithStalls(
      dut: Binary32OddLatticeFrameHeaderSerializer,
      random: Random): Vector[(Int, Boolean, Boolean)] = {
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var cycles = 0
    while (observed.size < 20 && cycles < 2000) {
      val ready = random.nextBoolean()
      dut.io.out.ready.poke(ready.B)
      val valid = dut.io.out.valid.peek().litToBoolean
      if (valid) {
        val snapshot = (
          dut.io.out.bits.data.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        dut.io.out.bits.nBytes.expect(1.U)
        if (ready) {
          // `done` terminates the header itself.  For a nonempty codec frame,
          // the final header byte deliberately does not assert frameEnd.
          dut.io.done.expect((observed.size == 19).B)
          observed += snapshot
          dut.clock.step()
        } else {
          dut.io.done.expect(false.B)
          dut.clock.step()
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.data.expect(snapshot._1.U)
          dut.io.out.bits.frameStart.expect(snapshot._2.B)
          dut.io.out.bits.frameEnd.expect(snapshot._3.B)
          dut.io.out.bits.nBytes.expect(1.U)
        }
      } else {
        dut.io.done.expect(false.B)
        dut.clock.step()
      }
      cycles += 1
    }
    assert(observed.size == 20, "serializer failed to retire one header")
    observed.toVector
  }

  it should "match the independent little-endian oracle for every block size" in {
    test(new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val random = new Random(0x424f4c31L)
        for (blockSize <- 1 to 64) {
          val bound = directedBounds((blockSize - 1) % directedBounds.size)
          val count = if (blockSize == 1) BigInt(0) else
            BigInt(64, random) % (maxSourceItems(blockSize) + 1)
          val header = Header(blockSize, bound, count)
          submit(dut, header)
          dut.io.error.valid.expect(false.B)
          val observed = collectWithStalls(dut, random)
          assert(observed.map(_._1) == bytes(header))
          assert(observed.head._2)
          assert(observed.tail.forall(!_._2))
          assert(observed.last._3 == (header.sourceItemCount == 0))
          assert(observed.dropRight(1).forall(!_._3))
        }
    }
  }

  it should "admit the inclusive UInt32 block-index limit and reject the next count for every block size" in {
    test(new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val random = new Random(0x424f4c32L)
        for (blockSize <- 1 to 64) {
          val maximum = Header(
            blockSize,
            directedBounds((blockSize - 1) % directedBounds.size),
            maxSourceItems(blockSize)
          )
          submit(dut, maximum)
          dut.io.error.valid.expect(false.B)
          val observed = collectWithStalls(dut, random)
          assert(observed.map(_._1) == bytes(maximum),
            s"inclusive maximum was not serialized for block size $blockSize")

          val overflow = maximum.copy(
            sourceItemCount = maxSourceItems(blockSize) + 1)
          submit(dut, overflow)
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
          dut.io.out.valid.expect(false.B)
          dut.io.out.ready.poke(true.B)
          dut.clock.step()
          dut.io.error.valid.expect(false.B)
          dut.io.out.valid.expect(false.B)
        }

        // The final rejected command is non-sticky as well.
        val recovery = Header(1, 0x3f800000L, maxSourceItems(1))
        submit(dut, recovery)
        val observed = collectWithStalls(dut, random)
        assert(observed.map(_._1) == bytes(recovery))
    }
  }

  it should "end only an empty codec frame while completing both headers" in {
    test(new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val empty = Header(1, 0x00000001L, 0)
        submit(dut, empty)
        val emptyObserved = collectWithStalls(dut, new Random(11L))
        assert(emptyObserved.last._3,
          "byte 19 must end an empty source frame")

        val nonempty = Header(64, 0x7f7fffffL, 4096)
        submit(dut, nonempty)
        val nonemptyObserved = collectWithStalls(dut, new Random(12L))
        assert(!nonemptyObserved.last._3,
          "byte 19 must leave a nonempty source frame open for payload")
        assert(nonemptyObserved.forall(!_._3))
    }
  }

  it should "reject every excluded binary32 class and invalid block size before output" in {
    test(new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val invalid = Vector(
          Header(0, 0x3f800000L, 0),
          Header(65, 0x3f800000L, 0),
          Header(8, 0x00000000L, 0), // +0
          Header(8, 0x80000000L, 0), // -0
          Header(8, 0x7f800000L, 0), // +infinity
          Header(8, 0xff800000L, 0), // -infinity
          Header(8, 0x7fc00001L, 0), // positive NaN
          Header(8, 0xffc00001L, 0), // negative NaN
          Header(8, 0xbf800000L, 0), // negative finite normal
          Header(8, 0x80000001L, 0), // negative finite subnormal
          Header(1, 0x3f800000L, maxSourceItems(1) + 1),
          Header(64, 0x3f800000L, maxSourceItems(64) + 1)
        )

        invalid.foreach { header =>
          submit(dut, header)
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
          dut.io.out.valid.expect(false.B)
          dut.io.out.ready.poke(true.B)
          dut.clock.step()
          dut.io.error.valid.expect(false.B)
          dut.io.out.valid.expect(false.B)
        }

        // A rejected command leaves no latent byte or sticky state.
        val recovery = Header(64, 0x00000001L, maxSourceItems(64))
        submit(dut, recovery)
        val observed = collectWithStalls(dut, new Random(91L))
        assert(observed.map(_._1) == bytes(recovery))
    }
  }
}

class Binary32OddLatticeFrameHeaderParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeFrameHeaderParser"

  import Binary32OddLatticeFrameHeaderOracle._

  private def frameBytes(
      rawBytes: Seq[Int],
      emptySource: Boolean): Vector[Transfer] =
    rawBytes.zipWithIndex.map { case (value, index) =>
      Transfer(
        value,
        1,
        index == 0,
        emptySource && index == rawBytes.size - 1)
    }.toVector

  private def frame(header: Header): Vector[Transfer] =
    frameBytes(bytes(header), header.sourceItemCount == 0)

  private def initialize(
      dut: Binary32OddLatticeFrameHeaderParser): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
  }

  /** Returns the number of registered error notifications seen while sending. */
  private def send(
      dut: Binary32OddLatticeFrameHeaderParser,
      transfers: Seq[Transfer]): Int = {
    var errors = 0
    transfers.foreach { transfer =>
      dut.io.in.bits.data.poke(transfer.data.U)
      dut.io.in.bits.nBytes.poke(transfer.nBytes.U)
      dut.io.in.bits.frameStart.poke(transfer.frameStart.B)
      dut.io.in.bits.frameEnd.poke(transfer.frameEnd.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
        if (dut.io.error.valid.peek().litToBoolean) errors += 1
      }
      dut.clock.step()
      if (dut.io.error.valid.peek().litToBoolean) {
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        errors += 1
      }
    }
    dut.io.in.valid.poke(false.B)
    errors
  }

  private def expectAndRetire(
      dut: Binary32OddLatticeFrameHeaderParser,
      expected: Header,
      stallCycles: Int): Unit = {
    dut.io.out.valid.expect(true.B)
    for (_ <- 0 until stallCycles) {
      dut.io.out.bits.blockSize.expect(expected.blockSize.U)
      dut.io.out.bits.errorBoundBits.expect(expected.errorBoundBits.U(32.W))
      dut.io.out.bits.sourceItemCount.expect(
        expected.sourceItemCount.U(64.W))
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
    }
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    dut.io.out.valid.expect(false.B)
  }

  it should "decode all block sizes and hold each atomic record through stalls" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val random = new Random(0x314c4f42L)
      for (blockSize <- 1 to 64) {
        val header = Header(
          blockSize,
          directedBounds(random.nextInt(directedBounds.size)),
          if (blockSize == 64) maxSourceItems(64)
          else BigInt(64, random) % (maxSourceItems(blockSize) + 1))
        assert(send(dut, frame(header)) == 0)
        dut.io.error.valid.expect(false.B)
        expectAndRetire(dut, header, random.nextInt(5))
      }
    }
  }

  it should "decode the inclusive UInt32 block-index limit and recover after every first overflow" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      for (blockSize <- 1 to 64) {
        val maximum = Header(
          blockSize,
          directedBounds((blockSize - 1) % directedBounds.size),
          maxSourceItems(blockSize)
        )
        assert(send(dut, frame(maximum)) == 0,
          s"inclusive maximum was rejected for block size $blockSize")
        dut.io.error.valid.expect(false.B)
        expectAndRetire(dut, maximum, stallCycles = blockSize % 3)

        val overflow = maximum.copy(
          sourceItemCount = maxSourceItems(blockSize) + 1)
        assert(send(dut, frame(overflow)) == 1,
          s"first overflowing count was not rejected for block size $blockSize")
        dut.io.out.valid.expect(false.B)

        // The rejected nonempty prefix has no end marker. A canonical next
        // start must be retained as byte zero and recover without a reset.
        val recovery = maximum.copy(
          errorBoundBits =
            directedBounds(blockSize % directedBounds.size))
        assert(send(dut, frame(recovery)) == 0,
          s"parser did not recover after overflow for block size $blockSize")
        dut.io.error.valid.expect(false.B)
        expectAndRetire(dut, recovery, stallCycles = (blockSize + 1) % 3)
      }
    }
  }

  it should "reject each malformed identity, static field, bound class, and width" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val good = Header(8, 0x3dcccccdL, 12345)
      val base = bytes(good)
      val malformed = Vector(
        base.updated(0, 'X'.toInt),
        base.updated(1, 'X'.toInt),
        base.updated(2, 'X'.toInt),
        base.updated(3, 'X'.toInt),
        base.updated(4, 16),
        base.updated(5, 0),
        base.updated(5, 65),
        base.updated(6, 1),
        base.updated(7, 1),
        base.updated(8, 0).updated(9, 0).updated(10, 0).updated(11, 0),
        base.updated(8, 0).updated(9, 0).updated(10, 0x80).updated(11, 0x7f),
        base.updated(8, 1).updated(9, 0).updated(10, 0xc0).updated(11, 0x7f),
        base.updated(8, 0).updated(9, 0).updated(10, 0x80).updated(11, 0xbf),
        bytes(Header(1, 0x3f800000L, maxSourceItems(1) + 1))
      )

      malformed.zipWithIndex.foreach { case (bad, index) =>
        assert(send(dut, frameBytes(bad, emptySource = false)) == 1,
          s"malformed case $index did not produce exactly one error")
        dut.io.out.valid.expect(false.B)

        // Recovery is checked after every malformed domain, not just once.
        assert(send(dut, frame(good)) == 0)
        expectAndRetire(dut, good, stallCycles = index % 3)
      }

      val goodFrame = frame(good)
      val wrongWidth = goodFrame.updated(
        9, goodFrame(9).copy(nBytes = 0))
      assert(send(dut, wrongWidth) == 1)
      dut.io.out.valid.expect(false.B)
      assert(send(dut, frame(good)) == 0)
      expectAndRetire(dut, good, stallCycles = 1)
    }
  }

  it should "enforce exact markers and resynchronize after premature or missing ends" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val expected = Header(64, 0x00000001L, 0)
      val good = frame(expected)

      val missingStart = good.updated(0, good(0).copy(frameStart = false))
      assert(send(dut, missingStart) == 1)
      dut.io.out.valid.expect(false.B)

      val extraStart = good.updated(7, good(7).copy(frameStart = true))
      assert(send(dut, extraStart) == 1)
      dut.io.out.valid.expect(false.B)

      val premature = good.take(8).zipWithIndex.map { case (beat, index) =>
        beat.copy(frameEnd = index == 7)
      }
      assert(send(dut, premature) == 1)
      assert(send(dut, good) == 0)
      expectAndRetire(dut, expected, stallCycles = 4)

      // Byte 19 without an end marker enters discard mode.  The next valid
      // start marker is itself retained as byte zero, so one frame is enough
      // to recover rather than silently losing the next header.
      val missingEnd = good.updated(19, good(19).copy(frameEnd = false))
      assert(send(dut, missingEnd) == 1)
      assert(send(dut, good) == 0)
      expectAndRetire(dut, expected, stallCycles = 2)

      val simultaneousFinalStart = good.updated(
        19, good(19).copy(frameStart = true))
      assert(send(dut, simultaneousFinalStart) == 1)
      assert(send(dut, good) == 0)
      expectAndRetire(dut, expected, stallCycles = 0)
    }
  }

  it should "retain the next canonical start after every truncated prefix length" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val expected = Header(32, 0x3f000000L, 0)
      val good = frame(expected)

      for (truncatedLength <- 1 until 20) {
        assert(send(dut, good.take(truncatedLength)) == 0,
          s"truncated prefix $truncatedLength reported before a boundary")
        assert(send(dut, good) == 1,
          s"truncated prefix $truncatedLength did not report exactly once")
        expectAndRetire(dut, expected, stallCycles = truncatedLength % 4)
      }
    }
  }

  it should "decode randomized raw metadata against the independent oracle" in {
    test(new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val random = new Random(0x64b011L)
      for (transaction <- 0 until 200) {
        val exponent = random.nextInt(255)
        val fraction = random.nextInt(1 << 23)
        val nonzeroFraction = if (exponent == 0 && fraction == 0) 1 else fraction
        val bound = BigInt((exponent << 23) | nonzeroFraction)
        val blockSize = random.nextInt(64) + 1
        val expected = Header(
          blockSize = blockSize,
          errorBoundBits = bound,
          sourceItemCount = BigInt(64, random) % (maxSourceItems(blockSize) + 1))
        assert(send(dut, frame(expected)) == 0,
          s"valid random transaction $transaction was rejected")
        expectAndRetire(dut, expected, stallCycles = random.nextInt(4))
      }
    }
  }
}
