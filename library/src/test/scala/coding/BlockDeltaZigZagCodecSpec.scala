/*
 * ReMoZ | coding | BlockDeltaZigZagCodecSpec
 *
 * - Encode adjacent deltas with an explicit zero anchor lane.
 * - Preserve legal count boundaries, tags, canonical widths, stalls, and no-turnover.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.{OffsetBlock, SampleBlock, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.signedBits
import org.scalatest.flatspec.AnyFlatSpec

/** Direct block-level composition used to prove the canonical forward inverse. */
private class BlockDeltaZigZagRoundTripHarness(
    sampleBits: Int,
    maxBlockSize: Int,
    signedData: Boolean
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val encoder = Module(
    new BlockDeltaZigZagEncoder(sampleBits, maxBlockSize, signedData))
  private val decoder = Module(
    new BlockDeltaZigZagDecoder(sampleBits, maxBlockSize, signedData))

  encoder.io.in <> io.in
  decoder.io.in <> encoder.io.out
  io.out <> decoder.io.out
  io.error.valid := decoder.io.error.valid
  io.error.bits := decoder.io.error.bits
}

/**
  * Direct reverse composition used only to expose decoder canonicalization.
  *
  * The decoder deliberately accepts some noncanonical OffsetBlock metadata.
  * The following encoder then emits its unique canonical representation, so
  * this direction is not a record-identity graph for arbitrary code blocks.
  */
private class BlockDeltaZigZagCanonicalizationHarness(
    sampleBits: Int,
    maxBlockSize: Int,
    signedData: Boolean
) extends Module {
  private val codeBits = sampleBits + 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, codeBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, codeBits))
    val error = Valid(StreamStatus())
  })

  private val decoder = Module(
    new BlockDeltaZigZagDecoder(sampleBits, maxBlockSize, signedData))
  private val encoder = Module(
    new BlockDeltaZigZagEncoder(sampleBits, maxBlockSize, signedData))

  decoder.io.in <> io.in
  encoder.io.in <> decoder.io.out
  io.out <> encoder.io.out
  io.error.valid := decoder.io.error.valid
  io.error.bits := decoder.io.error.bits
}

/** Checks exact block arithmetic, canonicalization, stalls, and atomic errors. */
class BlockDeltaZigZagCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockDeltaZigZag codec"

  private def pokeSamples(
      block: SampleBlock,
      values: Seq[BigInt],
      maxBlockSize: Int,
      frameId: Int = 17,
      blockIndex: Int = 2,
      lastBlock: Boolean = true
  ): Unit = {
    block.tag.frameId.poke(frameId.U)
    block.tag.blockIndex.poke(blockIndex.U)
    block.tag.itemCount.poke(values.size.U)
    block.tag.lastBlock.poke(lastBlock.B)
    for (index <- 0 until maxBlockSize) {
      block.samples(index).poke(values.lift(index).getOrElse(BigInt(0)).U)
    }
  }

  private def pokeOffsets(
      block: OffsetBlock,
      base: BigInt,
      count: Int,
      width: Int,
      codes: Seq[BigInt],
      maxBlockSize: Int,
      frameId: Int = 18,
      blockIndex: Int = 0,
      lastBlock: Boolean = true
  ): Unit = {
    block.tag.frameId.poke(frameId.U)
    block.tag.blockIndex.poke(blockIndex.U)
    block.tag.itemCount.poke(count.U)
    block.tag.lastBlock.poke(lastBlock.B)
    block.base.poke(base.U)
    block.bitWidth.poke(width.U)
    for (index <- 0 until maxBlockSize) {
      block.offsets(index).poke(codes.lift(index).getOrElse(BigInt(0)).U)
    }
  }

  private def expectTag(
      block: SampleBlock,
      frameId: Int,
      blockIndex: Int,
      count: Int,
      lastBlock: Boolean
  ): Unit = {
    block.tag.frameId.expect(frameId.U)
    block.tag.blockIndex.expect(blockIndex.U)
    block.tag.itemCount.expect(count.U)
    block.tag.lastBlock.expect(lastBlock.B)
  }

  private def expectOffsetTag(
      block: OffsetBlock,
      frameId: Int,
      blockIndex: Int,
      count: Int,
      lastBlock: Boolean
  ): Unit = {
    block.tag.frameId.expect(frameId.U)
    block.tag.blockIndex.expect(blockIndex.U)
    block.tag.itemCount.expect(count.U)
    block.tag.lastBlock.expect(lastBlock.B)
  }

  private def exhaustiveRawVectors(
      valueCount: Int,
      count: Int
  ): Iterator[Vector[BigInt]] = {
    val combinations = BigInt(valueCount).pow(count).toInt
    (0 until combinations).iterator.map { encoded =>
      var remaining = encoded
      Vector.tabulate(count) { _ =>
        val value = remaining % valueCount
        remaining /= valueCount
        BigInt(value)
      }
    }
  }

  it should "encode adjacent deltas with an explicit zero anchor lane" in {
    test(new BlockDeltaZigZagEncoder(
      sampleBits = 16, maxBlockSize = 8, signedData = false)) { dut =>
      val values = Seq[BigInt](100, 104, 97, 97)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      pokeSamples(dut.io.in.bits, values, 8)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.base.expect(100.U)
      dut.io.out.bits.bitWidth.expect(4.U)
      Seq(0, 8, 13, 0, 0, 0, 0, 0).zipWithIndex.foreach {
        case (code, index) => dut.io.out.bits.offsets(index).expect(code.U)
      }

      val held = dut.io.out.bits.offsets.map(_.peek().litValue)
      dut.clock.step(3)
      assert(dut.io.out.bits.offsets.map(_.peek().litValue) == held)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "preserve legal count boundaries, tags, canonical widths, stalls, and no-turnover" in {
    // itemCount in [1,maxBlockSize] is an asserted caller precondition. This
    // test intentionally covers both legal endpoints without firing assertions.
    test(new BlockDeltaZigZagEncoder(
      sampleBits = 4, maxBlockSize = 4, signedData = false)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      // A one-sample block is both a legal count boundary and width-zero block.
      pokeSamples(dut.io.in.bits, Seq[BigInt](7), 4,
        frameId = 0x1234, blockIndex = 0x10203, lastBlock = false)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.base.expect(7.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.offsets.foreach(_.expect(0.U))
      expectOffsetTag(dut.io.out.bits, 0x1234, 0x10203, 1, lastBlock = false)

      // A pending result blocks a second input, remains bit-stable, and cannot
      // turn over on the same edge on which the old output is consumed.
      pokeSamples(dut.io.in.bits, Seq[BigInt](5, 5, 5, 5), 4,
        frameId = 0x2345, blockIndex = 11, lastBlock = true)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 3) {
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.base.expect(7.U)
        dut.io.out.bits.bitWidth.expect(0.U)
        expectOffsetTag(dut.io.out.bits, 0x1234, 0x10203, 1, lastBlock = false)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step() // consumes only the old output
      dut.io.in.ready.expect(true.B)
      dut.clock.step() // accepts the already-present constant block
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.base.expect(5.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.offsets.foreach(_.expect(0.U))
      expectOffsetTag(dut.io.out.bits, 0x2345, 11, 4, lastBlock = true)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      // Alternating unsigned extrema exercise the maximum N+1-bit code width.
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      pokeSamples(dut.io.in.bits, Seq[BigInt](0, 15, 0, 15), 4,
        frameId = 0x3456, blockIndex = 12, lastBlock = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      dut.io.out.bits.base.expect(0.U)
      dut.io.out.bits.bitWidth.expect(5.U)
      Seq(0, 30, 29, 30).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.offsets(index).expect(code.U)
      }
      expectOffsetTag(dut.io.out.bits, 0x3456, 12, 4, lastBlock = true)
      dut.clock.step()
    }
  }

  it should "exhaustively round-trip every legal two-bit UInt and SInt block" in {
    // Raw values 0..3 cover the full UInt2 domain and every SInt2 bit pattern.
    // Counts 1..4 cover every possible sequence through full block capacity.
    Seq(false, true).foreach { signed =>
      test(new BlockDeltaZigZagRoundTripHarness(
        sampleBits = 2, maxBlockSize = 4, signedData = signed)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)

        var ordinal = 0
        for {
          count <- 1 to 4
          values <- exhaustiveRawVectors(valueCount = 4, count)
        } {
          val frameId = (if (signed) 0x5000 else 0x4000) + ordinal
          val blockIndex = 0x10000 + ordinal
          val lastBlock = (ordinal & 1) == 0
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          pokeSamples(dut.io.in.bits, values, 4,
            frameId = frameId, blockIndex = blockIndex, lastBlock = lastBlock)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)

          while (!dut.io.out.valid.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          values.zipWithIndex.foreach { case (value, index) =>
            dut.io.out.bits.samples(index).expect(value.U)
          }
          for (index <- count until 4) {
            dut.io.out.bits.samples(index).expect(0.U)
          }
          expectTag(dut.io.out.bits, frameId, blockIndex, count, lastBlock)
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          ordinal += 1
        }
      }
    }
  }

  it should "decode signed bit patterns exactly and reject unsigned overflow" in {
    test(new BlockDeltaZigZagDecoder(
      sampleBits = 16, maxBlockSize = 4, signedData = true)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeOffsets(dut.io.in.bits, signedBits(-3, 16), 3, 5,
        Seq(0, 3, 18), 4)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
      Seq(-3, -5, 4).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.samples(index).expect(signedBits(value, 16).U)
      }
    }

    test(new BlockDeltaZigZagDecoder(
      sampleBits = 16, maxBlockSize = 4, signedData = false)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeOffsets(dut.io.in.bits, 65535, 2, 2, Seq[BigInt](0, 2), 4,
        frameId = 19)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject base and anchor-code violations atomically and recover during the pulse" in {
    test(new BlockDeltaZigZagDecoder(
      sampleBits = 4, maxBlockSize = 4, signedData = false)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      // base[4] is outside the physical four-bit anchor representation.
      pokeOffsets(dut.io.in.bits, 16, 1, 0, Seq[BigInt](0), 4,
        frameId = 0x61, blockIndex = 7)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      // A clean count-one block is accepted during that unbackpressured pulse.
      pokeOffsets(dut.io.in.bits, 6, 1, 0, Seq[BigInt](0), 4,
        frameId = 0x62, blockIndex = 8, lastBlock = false)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(6.U)
      expectTag(dut.io.out.bits, 0x62, 8, 1, lastBlock = false)

      // The held result is stable and prevents same-edge input turnover.
      pokeOffsets(dut.io.in.bits, 3, 1, 1, Seq[BigInt](1), 4,
        frameId = 0x63, blockIndex = 9)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 2) {
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.samples(0).expect(6.U)
        expectTag(dut.io.out.bits, 0x62, 8, 1, lastBlock = false)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step() // consumes only the clean result
      dut.io.in.ready.expect(true.B)
      dut.clock.step() // now consumes the nonzero anchor-lane code
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      // A second immediate failure can be accepted during the first pulse;
      // adjacent failures may therefore keep Valid high with no low gap.
      pokeOffsets(dut.io.in.bits, 16, 1, 0, Seq[BigInt](0), 4,
        frameId = 0x64, blockIndex = 10)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "report unsigned overflow and underflow on the offending scan cycle" in {
    test(new BlockDeltaZigZagDecoder(
      sampleBits = 4, maxBlockSize = 2, signedData = false)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def expectRangeFailure(base: Int, code: Int, frameId: Int): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        pokeOffsets(dut.io.in.bits, base, 2, 2, Seq[BigInt](0, code), 2,
          frameId = frameId)
        dut.io.in.valid.poke(true.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step() // captures the block only
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.clock.step() // reconstructs lane one and detects the range failure
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      expectRangeFailure(base = 15, code = 2, frameId = 0x71) // +1 overflow
      expectRangeFailure(base = 0, code = 1, frameId = 0x72)  // -1 underflow
    }
  }

  it should "report signed overflow and underflow on the offending scan cycle" in {
    test(new BlockDeltaZigZagDecoder(
      sampleBits = 4, maxBlockSize = 2, signedData = true)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def expectRangeFailure(base: Int, code: Int, frameId: Int): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        pokeOffsets(dut.io.in.bits, base, 2, 2, Seq[BigInt](0, code), 2,
          frameId = frameId)
        dut.io.in.valid.poke(true.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      expectRangeFailure(base = 7, code = 2, frameId = 0x73) // +7 + 1
      expectRangeFailure(base = 8, code = 1, frameId = 0x74) // -8 - 1
    }
  }

  it should "canonicalize permissive decoder inputs rather than claim reverse record identity" in {
    // bitWidth<=codeBits is an asserted precondition. Within that bound the
    // decoder intentionally ignores nonminimal widths and inactive lanes.
    test(new BlockDeltaZigZagCanonicalizationHarness(
      sampleBits = 4, maxBlockSize = 4, signedData = false)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      // This legal count-one record decodes to sample 5, but its declared width
      // and inactive codes cannot survive the following canonical encoder.
      pokeOffsets(dut.io.in.bits, 5, 1, 5, Seq[BigInt](0, 31, 7, 1), 4,
        frameId = 0x81, blockIndex = 21, lastBlock = false)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.bits.base.expect(5.U)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.bits.offsets.foreach(_.expect(0.U))
      expectOffsetTag(dut.io.out.bits, 0x81, 21, 1, lastBlock = false)
      dut.clock.step()

      // The decoder also uses an active code above the declared width. The
      // reconstructed samples are exact, but re-encoding repairs width 0 to 2.
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      pokeOffsets(dut.io.in.bits, 5, 2, 0, Seq[BigInt](0, 2, 0, 0), 4,
        frameId = 0x82, blockIndex = 22, lastBlock = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.out.bits.base.expect(5.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      Seq(0, 2, 0, 0).zipWithIndex.foreach { case (code, index) =>
        dut.io.out.bits.offsets(index).expect(code.U)
      }
      expectOffsetTag(dut.io.out.bits, 0x82, 22, 2, lastBlock = true)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
  }
}
