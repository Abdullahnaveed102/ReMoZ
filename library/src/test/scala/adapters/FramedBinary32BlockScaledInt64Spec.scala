/*
 * ReMoZ | adapters | FramedBinary32BlockScaledInt64Spec
 *
 * - Use the tag count and minimum exponent for an interior mixed block.
 * - Canonicalize an all-bypass final block with scale zero.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.{
  Binary32BlockScaleDecision,
  Binary32CanonicalDyadicBeat,
  BlockTag,
  StreamStatus
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Connected exact reciprocal used to exercise both block-atomic streams. */
private class Binary32BlockScaledRoundTripHarness(maxBlockSize: Int)
    extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new Binary32CanonicalDyadicBeat(lanes = 1)))
    val decision = Decoupled(new Binary32BlockScaleDecision(maxBlockSize))
    val out = Decoupled(new Binary32CanonicalDyadicBeat(lanes = 1))
  })

  private val scaler = Module(
    new FramedCanonicalDyadicToScaledInt64(maxBlockSize))
  private val unscaler = Module(
    new FramedScaledInt64ToCanonicalDyadic(maxBlockSize))

  scaler.io.cfg <> io.cfg
  scaler.io.in <> io.in
  unscaler.io.descriptor <> scaler.io.decision
  unscaler.io.in <> scaler.io.out
  io.decision <> unscaler.io.decision
  io.out <> unscaler.io.out
}

/** Locks exact scaling, tags, signed boundaries, atomic failure, and stalls. */
class FramedBinary32BlockScaledInt64Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FramedBinary32BlockScaledInt64"

  private final case class Tag(
      frameId: Int,
      blockIndex: Int,
      itemCount: Int,
      lastBlock: Boolean
  )

  private final case class Dyadic(
      coefficient: BigInt,
      exponent: Int,
      bypassBits: BigInt = 0,
      bypass: Boolean = false
  ) {
    if (bypass) require(coefficient == 0 && exponent == 0)
    else Binary32CanonicalDyadic.Value(coefficient, exponent)
  }

  private val NegativeLimit = -(BigInt(1) << 63)

  private def pokeTag(port: DecoupledIO[BlockTag], tag: Tag): Unit = {
    port.bits.frameId.poke(tag.frameId.U)
    port.bits.blockIndex.poke(tag.blockIndex.U)
    port.bits.itemCount.poke(tag.itemCount.U)
    port.bits.lastBlock.poke(tag.lastBlock.B)
  }

  private def expectTag(tag: BlockTag, expected: Tag): Unit = {
    tag.frameId.expect(expected.frameId.U)
    tag.blockIndex.expect(expected.blockIndex.U)
    tag.itemCount.expect(expected.itemCount.U)
    tag.lastBlock.expect(expected.lastBlock.B)
  }

  private def markers(tag: Tag, index: Int): (Boolean, Boolean) = (
    index == 0 && tag.blockIndex == 0,
    index + 1 == tag.itemCount && tag.lastBlock
  )

  private def pokeDyadic(
      port: DecoupledIO[Binary32CanonicalDyadicBeat],
      value: Dyadic,
      start: Boolean,
      end: Boolean
  ): Unit = {
    port.bits.coefficient(0).poke(value.coefficient.S(25.W))
    port.bits.binaryExponent(0).poke(value.exponent.S(9.W))
    port.bits.bypassBits(0).poke(value.bypassBits.U(32.W))
    port.bits.bypassMask.poke((if (value.bypass) 1 else 0).U)
    port.bits.nSamples.poke(1.U)
    port.bits.frameStart.poke(start.B)
    port.bits.frameEnd.poke(end.B)
  }

  private def configureScaler(
      dut: FramedCanonicalDyadicToScaledInt64,
      tag: Tag
  ): Unit = {
    pokeTag(dut.io.cfg, tag)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBlock(
      dut: FramedCanonicalDyadicToScaledInt64,
      tag: Tag,
      values: Seq[Dyadic],
      overrideBeat: Option[(Int, FramedCanonicalDyadicToScaledInt64 => Unit)] = None
  ): Unit = {
    require(values.size == tag.itemCount)
    configureScaler(dut, tag)
    values.zipWithIndex.foreach { case (value, index) =>
      val (start, end) = markers(tag, index)
      pokeDyadic(dut.io.in, value, start, end)
      overrideBeat.collect { case (`index`, mutate) => mutate(dut) }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  private def acceptDecision(
      dut: FramedCanonicalDyadicToScaledInt64,
      tag: Tag,
      candidate: Boolean,
      scale: Int,
      status: StreamStatus.Type
  ): Unit = {
    dut.io.decision.ready.poke(false.B)
    var cycles = 0
    while (!dut.io.decision.valid.peek().litToBoolean && cycles < 10000) {
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 10000)
    for (_ <- 0 until 4) {
      expectTag(dut.io.decision.bits.tag, tag)
      dut.io.decision.bits.candidateAvailable.expect(candidate.B)
      dut.io.decision.bits.selectionStatus.expect(status)
      dut.io.decision.bits.scale.expect((if (candidate) scale else 0).S)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.decision.ready.poke(true.B)
    dut.clock.step()
    dut.io.decision.ready.poke(false.B)
  }

  private def receiveScaled(
      dut: FramedCanonicalDyadicToScaledInt64,
      tag: Tag,
      expected: Seq[(BigInt, BigInt, Boolean)],
      random: Option[Random] = None
  ): Unit = {
    var index = 0
    var cycles = 0
    while (index < expected.size && cycles < 20000) {
      val ready = random.forall(_.nextInt(3) != 0)
      dut.io.out.ready.poke(ready.B)
      if (dut.io.out.valid.peek().litToBoolean) {
        val (scaled, bypassBits, bypass) = expected(index)
        val (start, end) = markers(tag, index)
        dut.io.out.bits.scaledValue.expect(scaled.S(64.W))
        dut.io.out.bits.bypassBits.expect(bypassBits.U(32.W))
        dut.io.out.bits.bypass.expect(bypass.B)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(start.B)
        dut.io.out.bits.frameEnd.expect(end.B)
        if (ready) index += 1
      }
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000 && index == expected.size)
    dut.io.out.ready.poke(false.B)
  }

  it should "use the tag count and minimum exponent for an interior mixed block" in {
    val tag = Tag(19, 3, 5, lastBlock = false)
    val values = Vector(
      Dyadic(3, -1),
      Dyadic(1, 0),
      Dyadic(0, 0, BigInt("7fc12345", 16), bypass = true),
      Dyadic(-5, 2),
      Dyadic(1, -1)
    )
    val expected = Vector(
      (BigInt(3), BigInt(0), false),
      (BigInt(2), BigInt(0), false),
      (BigInt(0), BigInt("7fc12345", 16), true),
      (BigInt(-40), BigInt(0), false),
      (BigInt(1), BigInt(0), false)
    )

    test(new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendBlock(dut, tag, values)
      acceptDecision(dut, tag, candidate = true, -1, StreamStatus.Success)
      receiveScaled(dut, tag, expected, Some(new Random(0x5343414c45L)))
    }
  }

  it should "canonicalize an all-bypass final block with scale zero" in {
    val tag = Tag(7, 0, 4, lastBlock = true)
    val values = Vector(
      Dyadic(0, 0, BigInt("00000000", 16), bypass = true),
      Dyadic(0, 0, BigInt("80000000", 16), bypass = true),
      Dyadic(0, 0, BigInt("7f800000", 16), bypass = true),
      Dyadic(0, 0, BigInt("ffc12345", 16), bypass = true)
    )

    test(new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendBlock(dut, tag, values)
      acceptDecision(dut, tag, candidate = true, 0, StreamStatus.Success)
      receiveScaled(
        dut,
        tag,
        values.map(value => (BigInt(0), value.bypassBits, true))
      )
    }
  }

  it should "accept -2^63 and reject positive or wider signed-64 values atomically" in {
    val cases = Vector(
      Vector(Dyadic(1, 0), Dyadic(-1, 63)) -> Some(
        Vector(BigInt(1), NegativeLimit)),
      Vector(Dyadic(1, 0), Dyadic(1, 62)) -> Some(
        Vector(BigInt(1), BigInt(1) << 62)),
      Vector(Dyadic(1, 0), Dyadic(1, 63)) -> None,
      Vector(Dyadic(1, 0), Dyadic(-1, 64)) -> None,
      Vector(Dyadic(1, 0), Dyadic(0xffffffL, 39)) -> Some(
        Vector(BigInt(1), BigInt(0xffffffL) << 39)),
      Vector(Dyadic(1, 0), Dyadic(0xffffffL, 40)) -> None,
      Vector(Dyadic(1, 0), Dyadic(-0xffffffL, 40)) -> None
    )

    test(new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      cases.zipWithIndex.foreach { case ((values, candidate), caseIndex) =>
        val tag = Tag(100 + caseIndex, 0, values.size, lastBlock = true)
        sendBlock(dut, tag, values)
        candidate match {
          case Some(expectedValues) =>
            acceptDecision(dut, tag, candidate = true, 0, StreamStatus.Success)
            receiveScaled(
              dut,
              tag,
              expectedValues.map(value => (value, BigInt(0), false))
            )
          case None =>
            acceptDecision(
              dut,
              tag,
              candidate = false,
              0,
              StreamStatus.ArithmeticOverflow
            )
            for (_ <- 0 until 6) {
              dut.io.out.valid.expect(false.B)
              dut.clock.step()
            }
        }
      }
    }
  }

  it should "return tagged operational failures with protocol precedence" in {
    val good = Vector(Dyadic(1, 0), Dyadic(3, -1))

    test(new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val malformedTag = Tag(30, 0, 2, lastBlock = true)
      sendBlock(
        dut,
        malformedTag,
        good,
        Some(1 -> { module =>
          module.io.in.bits.coefficient(0).poke(2.S(25.W))
        })
      )
      acceptDecision(
        dut,
        malformedTag,
        candidate = false,
        0,
        StreamStatus.MalformedStream
      )

      val precedenceTag = Tag(31, 0, 2, lastBlock = true)
      sendBlock(
        dut,
        precedenceTag,
        good,
        Some(1 -> { module =>
          module.io.in.bits.nSamples.poke(0.U)
          module.io.in.bits.coefficient(0).poke(2.S(25.W))
        })
      )
      acceptDecision(
        dut,
        precedenceTag,
        candidate = false,
        0,
        StreamStatus.ProtocolViolation
      )

      val markerTag = Tag(32, 4, 2, lastBlock = false)
      sendBlock(
        dut,
        markerTag,
        good,
        Some(0 -> { module =>
          module.io.in.bits.frameStart.poke(true.B)
        })
      )
      acceptDecision(
        dut,
        markerTag,
        candidate = false,
        0,
        StreamStatus.ProtocolViolation
      )
    }
  }

  it should "reject unsupported tag counts before accepting any data" in {
    test(new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 4)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      Seq(
        Tag(40, 0, 0, lastBlock = true),
        Tag(41, 0, 5, lastBlock = true)
      ).foreach { tag =>
        configureScaler(dut, tag)
        dut.io.in.ready.expect(false.B)
        acceptDecision(
          dut,
          tag,
          candidate = false,
          0,
          StreamStatus.UnsupportedConfig
        )
      }
    }
  }

  private def sendRoundTripBlock(
      dut: Binary32BlockScaledRoundTripHarness,
      tag: Tag,
      values: Seq[Dyadic],
      random: Random
  ): Unit = {
    var cfgSent = false
    var sent = 0
    var received = 0
    var holdingCfg = false
    var holdingInput = false
    var acceptedDecision = false
    var cycles = 0
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)

    while (received < values.size && cycles < 50000) {
      if (!cfgSent && !holdingCfg && random.nextInt(3) != 0) holdingCfg = true
      dut.io.cfg.valid.poke(holdingCfg.B)
      pokeTag(dut.io.cfg, tag)
      if (cfgSent && !holdingInput && sent < values.size &&
          random.nextInt(3) != 0) holdingInput = true
      dut.io.in.valid.poke(holdingInput.B)
      if (sent < values.size) {
        val (start, end) = markers(tag, sent)
        pokeDyadic(dut.io.in, values(sent), start, end)
      }

      val decisionReady = random.nextInt(4) != 0
      val outputReady = random.nextInt(4) != 0
      dut.io.decision.ready.poke(decisionReady.B)
      dut.io.out.ready.poke(outputReady.B)

      val cfgFire = holdingCfg && dut.io.cfg.ready.peek().litToBoolean
      val inputFire = holdingInput && dut.io.in.ready.peek().litToBoolean
      if (dut.io.decision.valid.peek().litToBoolean) {
        expectTag(dut.io.decision.bits.tag, tag)
        dut.io.decision.bits.candidateAvailable.expect(true.B)
        dut.io.decision.bits.selectionStatus.expect(StreamStatus.Success)
        if (decisionReady) acceptedDecision = true
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        val expected = values(received)
        val (start, end) = markers(tag, received)
        dut.io.out.bits.coefficient(0).expect(expected.coefficient.S(25.W))
        dut.io.out.bits.binaryExponent(0).expect(expected.exponent.S(9.W))
        dut.io.out.bits.bypassBits(0).expect(expected.bypassBits.U(32.W))
        dut.io.out.bits.bypassMask.expect((if (expected.bypass) 1 else 0).U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(start.B)
        dut.io.out.bits.frameEnd.expect(end.B)
        if (outputReady) received += 1
      }

      dut.clock.step()
      if (cfgFire) {
        cfgSent = true
        holdingCfg = false
      }
      if (inputFire) {
        sent += 1
        holdingInput = false
      }
      cycles += 1
    }
    assert(cycles < 50000)
    assert(cfgSent && sent == values.size && received == values.size)
    assert(acceptedDecision)
  }

  it should "round-trip repeated random blocks and frame positions under stalls" in {
    val random = new Random(0x52544348L)
    val bypassWords = Vector(
      BigInt("00000000", 16),
      BigInt("80000001", 16),
      BigInt("7f800000", 16),
      BigInt("7fc12345", 16)
    )

    test(new Binary32BlockScaledRoundTripHarness(maxBlockSize = 16)) { dut =>
      for (block <- 0 until 24) {
        val count = 1 + random.nextInt(16)
        val baseExponent = -40 + random.nextInt(61)
        val values = Vector.tabulate(count) { _ =>
          if (random.nextInt(5) == 0)
            Dyadic(
              0,
              0,
              bypassWords(random.nextInt(bypassWords.size)),
              bypass = true
            )
          else {
            val magnitude = BigInt(1 + 2 * random.nextInt(1 << 15))
            val coefficient = if (random.nextBoolean()) magnitude else -magnitude
            Dyadic(coefficient, baseExponent + random.nextInt(16))
          }
        }
        val blockIndex = block % 3
        val tag = Tag(
          frameId = 1000 + block,
          blockIndex = blockIndex,
          itemCount = count,
          lastBlock = blockIndex == 2
        )
        sendRoundTripBlock(dut, tag, values, random)
      }
    }
  }

  private def configureUnscaler(
      dut: FramedScaledInt64ToCanonicalDyadic,
      tag: Tag,
      scale: Int,
      available: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success
  ): Unit = {
    dut.io.descriptor.bits.tag.frameId.poke(tag.frameId.U)
    dut.io.descriptor.bits.tag.blockIndex.poke(tag.blockIndex.U)
    dut.io.descriptor.bits.tag.itemCount.poke(tag.itemCount.U)
    dut.io.descriptor.bits.tag.lastBlock.poke(tag.lastBlock.B)
    dut.io.descriptor.bits.candidateAvailable.poke(available.B)
    dut.io.descriptor.bits.selectionStatus.poke(status)
    dut.io.descriptor.bits.scale.poke(scale.S(9.W))
    dut.io.descriptor.valid.poke(true.B)
    dut.io.descriptor.ready.expect(true.B)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  private def pokeScaled(
      dut: FramedScaledInt64ToCanonicalDyadic,
      value: BigInt,
      bypassBits: BigInt,
      bypass: Boolean,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.scaledValue.poke(value.S(64.W))
    dut.io.in.bits.bypassBits.poke(bypassBits.U(32.W))
    dut.io.in.bits.bypass.poke(bypass.B)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
  }

  it should "make reciprocal malformed and unsupported failures tagged and atomic" in {
    test(new FramedScaledInt64ToCanonicalDyadic(maxBlockSize = 4)) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.decision.ready.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val malformedTag = Tag(55, 0, 1, lastBlock = true)
      configureUnscaler(dut, malformedTag, scale = 0)
      pokeScaled(dut, 0, 0, bypass = false, start = true, end = true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.decision.valid.peek().litToBoolean && cycles < 100) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      expectTag(dut.io.decision.bits.tag, malformedTag)
      dut.io.decision.bits.candidateAvailable.expect(false.B)
      dut.io.decision.bits.selectionStatus.expect(StreamStatus.MalformedStream)
      dut.io.decision.bits.scale.expect(0.S)
      dut.io.decision.ready.poke(true.B)
      dut.clock.step()
      dut.io.decision.ready.poke(false.B)

      val unsupportedTag = Tag(56, 0, 5, lastBlock = true)
      configureUnscaler(dut, unsupportedTag, scale = 0)
      dut.io.in.ready.expect(false.B)
      dut.io.decision.valid.expect(true.B)
      expectTag(dut.io.decision.bits.tag, unsupportedTag)
      dut.io.decision.bits.candidateAvailable.expect(false.B)
      dut.io.decision.bits.selectionStatus.expect(StreamStatus.UnsupportedConfig)
      dut.io.decision.bits.scale.expect(0.S)
    }
  }

  it should "round-trip a full 64-sample mixed block under output stalls" in {
    val tag = Tag(900, 0, 64, lastBlock = true)
    val bypassWords = Vector(
      BigInt("00000000", 16),
      BigInt("80000000", 16),
      BigInt("7f800000", 16),
      BigInt("7fc01234", 16)
    )
    val values = Vector.tabulate(64) { index =>
      if (index % 7 == 0)
        Dyadic(
          0,
          0,
          bypassWords((index / 7) % bypassWords.size),
          bypass = true
        )
      else {
        val magnitude = BigInt(1 + 2 * index)
        val coefficient = if (index % 3 == 0) -magnitude else magnitude
        Dyadic(coefficient, -20 + index % 12)
      }
    }

    test(new Binary32BlockScaledRoundTripHarness(maxBlockSize = 64)) { dut =>
      sendRoundTripBlock(dut, tag, values, new Random(0x3634424c4f434bL))
    }
  }

  it should "normalize signed-64 reciprocal extremes exactly under stalls" in {
    val tag = Tag(901, 0, 4, lastBlock = true)
    // The exponent-zero lane fixes the common scale at zero, forcing the
    // reciprocal to observe -2^63 and both largest odd 24-bit magnitudes.
    val values = Vector(
      Dyadic(1, 0),
      Dyadic(-1, 63),
      Dyadic(0xffffffL, 39),
      Dyadic(-0xffffffL, 39)
    )

    test(new Binary32BlockScaledRoundTripHarness(maxBlockSize = 8)) { dut =>
      sendRoundTripBlock(dut, tag, values, new Random(0x5349474e45443634L))
    }
  }

  it should "use synchronous memories and reject invalid elaboration capacities" in {
    val forward = (new ChiselStage).emitChirrtl(
      new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 64))
    val reverse = (new ChiselStage).emitChirrtl(
      new FramedScaledInt64ToCanonicalDyadic(maxBlockSize = 64))
    assert(forward.contains("smem memory"))
    assert(reverse.contains("smem memory"))

    Seq(0, -1, 4097).foreach { capacity =>
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedCanonicalDyadicToScaledInt64(capacity))
      }
      assertThrows[IllegalArgumentException] {
        (new ChiselStage).emitChirrtl(
          new FramedScaledInt64ToCanonicalDyadic(capacity))
      }
    }
  }
}
