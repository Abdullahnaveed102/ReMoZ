/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCostSpec
 *
 * - Match an independent exhaustive host byte oracle.
 * - Account every legal hardware candidate tuple exactly.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Independently checks the frozen BOL1 byte-cost grammar. The host sweep does
  * not reuse the implementation formulas, while the hardware sweep covers
  * every represented (item count, bypass count, bit width) candidate.
  */
class Binary32OddLatticeBlockCostSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockCostCalculator"

  private final case class Expected(
      mode: Int,
      numericCount: Int,
      bitmapBytes: BigInt,
      codeBits: BigInt,
      codeBytes: BigInt,
      bypassBytes: BigInt,
      rawBytes: BigInt,
      candidateBytes: BigInt
  )

  private def byteCeiling(bits: BigInt): BigInt = (bits + 7) / 8

  /** BigInt oracle intentionally independent of the production helper. */
  private def oracle(n: Int, b: Int, w: Int): Expected = {
    require(n >= 1 && n <= 64)
    require(b >= 0 && b < n)
    require(w >= 0 && w <= 64)
    val numeric = n - b
    val bitmap = if (b == 0) BigInt(0) else byteCeiling(BigInt(n))
    val codeBits = BigInt(numeric) * w
    val codeBytes = byteCeiling(codeBits)
    val bypassBytes = BigInt(4) * b
    Expected(
      if (b == 0) 1 else 2,
      numeric,
      bitmap,
      codeBits,
      codeBytes,
      bypassBytes,
      BigInt(2) + BigInt(4) * n,
      BigInt(13) + bitmap + codeBytes + bypassBytes
    )
  }

  private def initialize(
      dut: Binary32OddLatticeBlockCostCalculator,
      outputReady: Boolean = true
  ): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.cost.ready.poke(outputReady.B)
  }

  private def pokeDescriptor(
      dut: Binary32OddLatticeBlockCostCalculator,
      n: Int,
      b: Int,
      w: Int,
      frameId: Int = 11,
      blockIndex: Long = 3L,
      lastBlock: Boolean = true,
      available: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success,
      scale: Int = 0,
      base: BigInt = BigInt(-17),
      step: BigInt = BigInt(3)
  ): Unit = {
    dut.io.descriptor.bits.tag.frameId.poke(frameId.U)
    dut.io.descriptor.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.descriptor.bits.tag.itemCount.poke(n.U)
    dut.io.descriptor.bits.tag.lastBlock.poke(lastBlock.B)
    dut.io.descriptor.bits.candidateAvailable.poke(available.B)
    dut.io.descriptor.bits.selectionStatus.poke(status)
    dut.io.descriptor.bits.scale.poke(scale.S(9.W))
    dut.io.descriptor.bits.base.poke(base.S(64.W))
    dut.io.descriptor.bits.step.poke(step.U(64.W))
    dut.io.descriptor.bits.bitWidth.poke(w.U)
    dut.io.descriptor.bits.bypassCount.poke(b.U)
  }

  private def expectTag(
      dut: Binary32OddLatticeBlockCostCalculator,
      n: Int,
      frameId: Int,
      blockIndex: Long,
      lastBlock: Boolean
  ): Unit = {
    dut.io.cost.bits.tag.frameId.expect(frameId.U)
    dut.io.cost.bits.tag.blockIndex.expect(blockIndex.U)
    dut.io.cost.bits.tag.itemCount.expect(n.U)
    dut.io.cost.bits.tag.lastBlock.expect(lastBlock.B)
  }

  private def expectCandidate(
      dut: Binary32OddLatticeBlockCostCalculator,
      n: Int,
      b: Int,
      w: Int,
      frameId: Int = 11,
      blockIndex: Long = 3L,
      lastBlock: Boolean = true
  ): Unit = {
    val e = oracle(n, b, w)
    dut.io.cost.valid.expect(true.B)
    expectTag(dut, n, frameId, blockIndex, lastBlock)
    dut.io.cost.bits.rawCostAvailable.expect(true.B)
    dut.io.cost.bits.candidateOwnerLive.expect(true.B)
    dut.io.cost.bits.candidateCostAvailable.expect(true.B)
    dut.io.cost.bits.selectionStatus.expect(StreamStatus.Success)
    dut.io.cost.bits.bitWidth.expect(w.U)
    dut.io.cost.bits.bypassCount.expect(b.U)
    dut.io.cost.bits.candidateMode.expect(e.mode.U)
    dut.io.cost.bits.numericCount.expect(e.numericCount.U)
    dut.io.cost.bits.bitmapByteCount.expect(e.bitmapBytes.U)
    dut.io.cost.bits.codeBitCount.expect(e.codeBits.U)
    dut.io.cost.bits.codeByteCount.expect(e.codeBytes.U)
    dut.io.cost.bits.bypassByteCount.expect(e.bypassBytes.U)
    dut.io.cost.bits.rawBlockByteCount.expect(e.rawBytes.U)
    dut.io.cost.bits.candidateBlockByteCount.expect(e.candidateBytes.U)
  }

  private def expectSuppressed(
      dut: Binary32OddLatticeBlockCostCalculator,
      n: Int,
      rawAvailable: Boolean,
      status: StreamStatus.Type,
      frameId: Int = 11,
      blockIndex: Long = 3L,
      lastBlock: Boolean = true,
      candidateOwnerLive: Boolean = false,
      scale: Int = 0,
      base: BigInt = BigInt(0),
      step: BigInt = BigInt(0),
      bitWidth: Int = 0,
      bypassCount: Int = 0
  ): Unit = {
    dut.io.cost.valid.expect(true.B)
    expectTag(dut, n, frameId, blockIndex, lastBlock)
    dut.io.cost.bits.rawCostAvailable.expect(rawAvailable.B)
    dut.io.cost.bits.candidateOwnerLive.expect(candidateOwnerLive.B)
    dut.io.cost.bits.candidateCostAvailable.expect(false.B)
    dut.io.cost.bits.selectionStatus.expect(status)
    dut.io.cost.bits.scale.expect(scale.S(9.W))
    dut.io.cost.bits.base.expect(base.S(64.W))
    dut.io.cost.bits.step.expect(step.U)
    dut.io.cost.bits.bitWidth.expect(bitWidth.U)
    dut.io.cost.bits.bypassCount.expect(bypassCount.U)
    dut.io.cost.bits.candidateMode.expect(
      Binary32OddLatticeBlockFormat.RawMode.U)
    dut.io.cost.bits.numericCount.expect(0.U)
    dut.io.cost.bits.bitmapByteCount.expect(0.U)
    dut.io.cost.bits.codeBitCount.expect(0.U)
    dut.io.cost.bits.codeByteCount.expect(0.U)
    dut.io.cost.bits.bypassByteCount.expect(0.U)
    val rawBytes = if (rawAvailable) BigInt(2) + BigInt(4) * n else BigInt(0)
    dut.io.cost.bits.rawBlockByteCount.expect(rawBytes.U)
    dut.io.cost.bits.candidateBlockByteCount.expect(0.U)
  }

  it should "match an independent exhaustive host byte oracle" in {
    for {
      n <- 1 to 64
      b <- 0 until n
      w <- 0 to 64
    } {
      val e = oracle(n, b, w)
      assert(Binary32OddLatticeBlockFormat.rawBlockBytes(n) == e.rawBytes)
      assert(Binary32OddLatticeBlockFormat.candidateMode(n, b) == e.mode)
      assert(Binary32OddLatticeBlockFormat.bitmapBytes(n, b) == e.bitmapBytes)
      assert(
        Binary32OddLatticeBlockFormat.candidateBlockBytes(n, b, w) ==
          e.candidateBytes)
    }

    assert(Binary32OddLatticeBlockFormat.rawBlockBytes(1) == 6L)
    assert(Binary32OddLatticeBlockFormat.rawBlockBytes(64) == 258L)
    assert(
      Binary32OddLatticeBlockFormat.candidateBlockBytes(64, 0, 64) == 525L)
    assert(
      Binary32OddLatticeBlockFormat.candidateBlockBytes(64, 1, 64) == 529L)

    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.rawBlockBytes(0)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.rawBlockBytes(65)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.candidateBlockBytes(8, -1, 1)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.candidateBlockBytes(8, 8, 0)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.candidateBlockBytes(8, 9, 1)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.candidateBlockBytes(8, 0, -1)
    }
    intercept[IllegalArgumentException] {
      Binary32OddLatticeBlockFormat.candidateBlockBytes(8, 0, 65)
    }
  }

  it should "account every legal hardware candidate tuple exactly" in {
    test(new Binary32OddLatticeBlockCostCalculator(64)) { dut =>
      initialize(dut)
      dut.io.descriptor.valid.poke(true.B)
      var index = 0L

      for {
        n <- 1 to 64
        b <- 0 until n
        w <- 0 to 64
      } {
        pokeDescriptor(
          dut,
          n,
          b,
          w,
          frameId = 0xb01,
          blockIndex = index,
          lastBlock = n == 64,
          scale = if ((index & 1L) == 0L) -149 else 127,
          base = BigInt(-7),
          step = BigInt(3)
        )
        dut.io.descriptor.ready.expect(true.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
        expectCandidate(
          dut,
          n,
          b,
          w,
          frameId = 0xb01,
          blockIndex = index,
          lastBlock = n == 64
        )
        index += 1L
      }

      assert(index == 135200L)
      dut.io.descriptor.valid.poke(false.B)
      dut.clock.step()
      dut.io.cost.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "make canonical all-bypass candidates raw-only" in {
    test(new Binary32OddLatticeBlockCostCalculator(64)) { dut =>
      initialize(dut)
      pokeDescriptor(
        dut, 8, 8, 0, scale = 0, base = BigInt(0), step = BigInt(1))
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.error.valid.expect(false.B)
      expectSuppressed(
        dut,
        8,
        rawAvailable = true,
        status = StreamStatus.Success,
        candidateOwnerLive = true,
        scale = 0,
        base = BigInt(0),
        step = BigInt(1),
        bitWidth = 0,
        bypassCount = 8)
    }
  }

  it should "preserve canonical unavailable status and raw availability" in {
    test(new Binary32OddLatticeBlockCostCalculator(64)) { dut =>
      initialize(dut)
      dut.io.descriptor.valid.poke(true.B)

      pokeDescriptor(
        dut,
        7,
        0,
        0,
        available = false,
        status = StreamStatus.CapacityExceeded,
        scale = 0,
        base = BigInt(0),
        step = BigInt(0)
      )
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      expectSuppressed(
        dut, 7, rawAvailable = true, status = StreamStatus.CapacityExceeded)

      pokeDescriptor(
        dut,
        0,
        0,
        0,
        frameId = 12,
        blockIndex = 4,
        lastBlock = false,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 0,
        base = BigInt(0),
        step = BigInt(0)
      )
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      expectSuppressed(
        dut,
        0,
        rawAvailable = false,
        status = StreamStatus.UnsupportedConfig,
        frameId = 12,
        blockIndex = 4,
        lastBlock = false
      )
    }
  }

  it should "reject malformed descriptors and recover immediately" in {
    final case class Bad(
        name: String,
        n: Int = 8,
        b: Int = 2,
        w: Int = 4,
        available: Boolean = true,
        status: StreamStatus.Type = StreamStatus.Success,
        scale: Int = 0,
        base: BigInt = BigInt(-17),
        step: BigInt = BigInt(3)
    )

    val cases = Seq(
      Bad(
        "unavailable-success",
        b = 0,
        w = 0,
        available = false,
        status = StreamStatus.Success,
        scale = 0,
        base = BigInt(0),
        step = BigInt(0)
      ),
      Bad("available-failure", status = StreamStatus.CapacityExceeded),
      Bad(
        "unavailable-scale",
        b = 0,
        w = 0,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 1,
        base = BigInt(0),
        step = BigInt(0)
      ),
      Bad(
        "unavailable-base",
        b = 0,
        w = 0,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 0,
        base = BigInt(1),
        step = BigInt(0)
      ),
      Bad(
        "unavailable-step",
        b = 0,
        w = 0,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 0,
        base = BigInt(0),
        step = BigInt(1)
      ),
      Bad(
        "unavailable-width",
        b = 0,
        w = 1,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 0,
        base = BigInt(0),
        step = BigInt(0)
      ),
      Bad(
        "unavailable-bypass",
        b = 1,
        w = 0,
        available = false,
        status = StreamStatus.UnsupportedConfig,
        scale = 0,
        base = BigInt(0),
        step = BigInt(0)
      ),
      Bad("scale-low", scale = -150),
      Bad("scale-high", scale = 128),
      Bad("zero-step", step = BigInt(0)),
      Bad("even-step", step = BigInt(2)),
      Bad("width-65", w = 65),
      Bad("bypass-over-count", b = 9),
      Bad("zero-count", n = 0, b = 0),
      Bad("count-over-capacity", n = 65, b = 0),
      Bad(
        "noncanonical-all-bypass",
        b = 8,
        w = 0,
        scale = 1,
        base = BigInt(0),
        step = BigInt(1)
      )
    )

    test(new Binary32OddLatticeBlockCostCalculator(64)) { dut =>
      initialize(dut)
      dut.io.descriptor.valid.poke(true.B)

      for ((value, index) <- cases.zipWithIndex) {
        pokeDescriptor(
          dut,
          value.n,
          value.b,
          value.w,
          frameId = 20,
          blockIndex = index,
          lastBlock = false,
          available = value.available,
          status = value.status,
          scale = value.scale,
          base = value.base,
          step = value.step
        )
        withClue(value.name) {
          dut.io.descriptor.ready.expect(true.B)
          dut.clock.step()
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          expectSuppressed(
            dut,
            value.n,
            rawAvailable = value.n >= 1 && value.n <= 64,
            status = StreamStatus.ProtocolViolation,
            frameId = 20,
            blockIndex = index,
            lastBlock = false,
            candidateOwnerLive = value.available,
            scale = if (value.available) value.scale else 0,
            base = if (value.available) value.base else BigInt(0),
            step = if (value.available) value.step else BigInt(0),
            bitWidth = if (value.available) value.w else 0,
            bypassCount = if (value.available) value.b else 0
          )
        }
      }

      pokeDescriptor(
        dut,
        9,
        1,
        7,
        frameId = 21,
        blockIndex = 99,
        scale = -149,
        base = BigInt(-1),
        step = BigInt(1)
      )
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      expectCandidate(
        dut, 9, 1, 7, frameId = 21, blockIndex = 99, lastBlock = true)
    }
  }

  it should "hold a stalled result and replace it without a bubble" in {
    test(new Binary32OddLatticeBlockCostCalculator(64)) { dut =>
      initialize(dut, outputReady = false)
      pokeDescriptor(
        dut,
        5,
        0,
        3,
        frameId = 30,
        blockIndex = 7,
        lastBlock = false
      )
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      expectCandidate(
        dut, 5, 0, 3, frameId = 30, blockIndex = 7, lastBlock = false)

      pokeDescriptor(
        dut,
        64,
        1,
        64,
        frameId = 31,
        blockIndex = 8,
        scale = 127,
        base = BigInt(9),
        step = BigInt(5)
      )
      dut.io.descriptor.valid.poke(true.B)
      for (_ <- 0 until 4) {
        dut.io.descriptor.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        expectCandidate(
          dut, 5, 0, 3, frameId = 30, blockIndex = 7, lastBlock = false)
        dut.clock.step()
      }

      dut.io.cost.ready.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.cost.ready.poke(false.B)
      dut.io.error.valid.expect(false.B)
      expectCandidate(
        dut, 64, 1, 64, frameId = 31, blockIndex = 8, lastBlock = true)

      dut.io.cost.ready.poke(true.B)
      dut.clock.step()
      dut.io.cost.valid.expect(false.B)
    }
  }
}
