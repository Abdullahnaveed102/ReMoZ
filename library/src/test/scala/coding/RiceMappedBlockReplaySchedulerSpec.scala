/*
 * ReMoZ | coding | RiceMappedBlockReplaySchedulerSpec
 *
 * - Analyze once and replay a selected raw block exactly.
 * - Replay every quotient before every remainder for selected Rice.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** End-to-end phase-order, replay, backpressure, and recovery tests. */
class RiceMappedBlockReplaySchedulerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RiceMappedBlockReplayScheduler"

  private final case class ExpectedDecision(
      rawBits: BigInt,
      splitBits: BigInt,
      selectedBits: BigInt,
      raw: Boolean,
      k: Int)

  private final case class RunResult(
      decision: ExpectedDecision,
      formatCount: Int,
      raw: Vector[BigInt],
      quotient: Vector[BigInt],
      remainder: Vector[BigInt],
      readCount: Int,
      completionCount: Int)

  private def initialize(dut: RiceMappedBlockReplayScheduler): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.read.ready.poke(false.B)
    dut.io.readIn.valid.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.formatCfg.ready.poke(false.B)
    dut.io.unaryCfg.ready.poke(false.B)
    dut.io.remainderCfg.ready.poke(false.B)
    dut.io.raw.ready.poke(false.B)
    dut.io.quotient.ready.poke(false.B)
    dut.io.remainder.ready.poke(false.B)
  }

  private def pokeTag(
      dut: RiceMappedBlockReplayScheduler,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean): Unit = {
    dut.io.descriptor.bits.tag.frameId.poke(frameId.U)
    dut.io.descriptor.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.descriptor.bits.tag.itemCount.poke(itemCount.U)
    dut.io.descriptor.bits.tag.lastBlock.poke(lastBlock.B)
  }

  private def sendDescriptor(
      dut: RiceMappedBlockReplayScheduler,
      reference: BigInt,
      mappedCount: Int,
      frameId: Int = 7,
      blockIndex: Long = 3,
      lastBlock: Boolean = true,
      available: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success): Unit = {
    pokeTag(dut, frameId, blockIndex, mappedCount + 1, lastBlock)
    dut.io.descriptor.bits.reference.poke(reference.U)
    dut.io.descriptor.bits.mappedCount.poke(mappedCount.U)
    dut.io.descriptor.bits.artifactAvailable.poke(available.B)
    dut.io.descriptor.bits.selectionStatus.poke(status)
    dut.io.descriptor.valid.poke(true.B)
    dut.io.descriptor.ready.expect(true.B)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  private def oracle(
      values: Vector[BigInt],
      sampleBits: Int = 16,
      maxK: Int = 13,
      optionIdBits: Int = 4): ExpectedDecision = {
    val fixed = optionIdBits + sampleBits
    val raw = BigInt(fixed + values.size * sampleBits)
    val costs = (0 to maxK).map { k =>
      BigInt(fixed) + values.map(value => (value >> k) + 1 + k).sum
    }
    val best = costs.zipWithIndex.minBy { case (cost, k) => (cost, k) }
    val chooseRaw = raw <= best._1
    ExpectedDecision(
      raw,
      best._1,
      if (chooseRaw) raw else best._1,
      chooseRaw,
      if (chooseRaw) 0 else best._2)
  }

  private def run(
      dut: RiceMappedBlockReplayScheduler,
      reference: BigInt,
      values: Vector[BigInt],
      seed: Long): RunResult = {
    require(values.nonEmpty)
    val expected = oracle(
      values, dut.sampleBits, dut.maxK, dut.optionIdBits)
    val random = new Random(seed)
    val frameId = 7
    val blockIndex = 3L
    sendDescriptor(dut, reference, values.size, frameId, blockIndex)

    var pending: Option[Int] = None
    var decisionSeen: Option[ExpectedDecision] = None
    var formatCount = 0
    var unaryConfigCount = 0
    var remainderConfigCount = 0
    var raw = Vector.empty[BigInt]
    var quotient = Vector.empty[BigInt]
    var remainder = Vector.empty[BigInt]
    var readCount = 0
    var completionCount = 0
    var cycles = 0

    var stalledDecision: Option[BigInt] = None
    var stalledFormat: Option[BigInt] = None
    var stalledRaw: Option[BigInt] = None
    var stalledQuotient: Option[BigInt] = None
    var stalledRemainder: Option[BigInt] = None

    while (completionCount == 0 && cycles < 200000) {
      val readReady = random.nextInt(4) != 0
      val responseValid = pending.nonEmpty && random.nextInt(4) != 0
      val decisionReady = random.nextBoolean()
      val formatReady = random.nextBoolean()
      val unaryConfigReady = random.nextBoolean()
      val remainderConfigReady = random.nextBoolean()
      val rawReady = random.nextBoolean()
      val quotientReady = random.nextBoolean()
      val remainderReady = random.nextBoolean()

      dut.io.read.ready.poke(readReady.B)
      dut.io.readIn.valid.poke(responseValid.B)
      pending.foreach { position =>
        dut.io.readIn.bits.tag.frameId.poke(frameId.U)
        dut.io.readIn.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.readIn.bits.tag.itemCount.poke((values.size + 1).U)
        dut.io.readIn.bits.tag.lastBlock.poke(true.B)
        dut.io.readIn.bits.position.poke(position.U)
        dut.io.readIn.bits.mappedValue.poke(values(position).U)
      }
      dut.io.decision.ready.poke(decisionReady.B)
      dut.io.formatCfg.ready.poke(formatReady.B)
      dut.io.unaryCfg.ready.poke(unaryConfigReady.B)
      dut.io.remainderCfg.ready.poke(remainderConfigReady.B)
      dut.io.raw.ready.poke(rawReady.B)
      dut.io.quotient.ready.poke(quotientReady.B)
      dut.io.remainder.ready.poke(remainderReady.B)

      def stable(
          valid: Bool,
          ready: Bool,
          current: BigInt,
          previous: Option[BigInt]): Option[BigInt] = {
        if (valid.peekBoolean() && !ready.peekBoolean()) {
          previous.foreach(old => assert(old == current,
            s"backpressured output changed from $old to $current"))
          Some(current)
        } else None
      }
      stalledDecision = stable(dut.io.decision.valid, dut.io.decision.ready,
        dut.io.decision.bits.selectedBits.peek().litValue, stalledDecision)
      stalledFormat = stable(dut.io.formatCfg.valid, dut.io.formatCfg.ready,
        dut.io.formatCfg.bits.reference.peek().litValue, stalledFormat)
      stalledRaw = stable(dut.io.raw.valid, dut.io.raw.ready,
        dut.io.raw.bits.codes(0).peek().litValue, stalledRaw)
      stalledQuotient = stable(
        dut.io.quotient.valid, dut.io.quotient.ready,
        dut.io.quotient.bits.codes(0).peek().litValue, stalledQuotient)
      stalledRemainder = stable(
        dut.io.remainder.valid, dut.io.remainder.ready,
        dut.io.remainder.bits.codes(0).peek().litValue, stalledRemainder)

      val readFire = dut.io.read.valid.peekBoolean() && readReady
      val readPosition = dut.io.read.bits.position.peek().litValue.toInt
      if (readFire) {
        dut.io.read.bits.tag.frameId.expect(frameId.U)
        dut.io.read.bits.tag.blockIndex.expect(blockIndex.U)
        dut.io.read.bits.tag.itemCount.expect((values.size + 1).U)
        assert(pending.isEmpty, "scheduler issued more than one store request")
      }
      val responseFire = responseValid && dut.io.readIn.ready.peekBoolean()
      val decisionFire = dut.io.decision.valid.peekBoolean() && decisionReady
      val formatFire = dut.io.formatCfg.valid.peekBoolean() && formatReady
      val unaryConfigFire =
        dut.io.unaryCfg.valid.peekBoolean() && unaryConfigReady
      val remainderConfigFire =
        dut.io.remainderCfg.valid.peekBoolean() && remainderConfigReady
      val rawFire = dut.io.raw.valid.peekBoolean() && rawReady
      val quotientFire = dut.io.quotient.valid.peekBoolean() && quotientReady
      val remainderFire = dut.io.remainder.valid.peekBoolean() && remainderReady
      val completion = dut.io.complete.valid.peekBoolean()

      if (decisionFire) {
        decisionSeen = Some(ExpectedDecision(
          dut.io.decision.bits.rawBits.peek().litValue,
          dut.io.decision.bits.bestSplitBits.peek().litValue,
          dut.io.decision.bits.selectedBits.peek().litValue,
          dut.io.decision.bits.selectedRaw.peekBoolean(),
          dut.io.decision.bits.selectedK.peek().litValue.toInt))
        dut.io.decision.bits.sampleCount.expect((values.size + 1).U)
        dut.io.decision.bits.mappedCount.expect(values.size.U)
      }
      if (formatFire) {
        formatCount += 1
        dut.io.formatCfg.bits.frameId.expect(frameId.U)
        dut.io.formatCfg.bits.codeCount.expect(values.size.U)
        dut.io.formatCfg.bits.reference.expect(reference.U)
        dut.io.formatCfg.bits.raw.expect(expected.raw.B)
        dut.io.formatCfg.bits.k.expect(expected.k.U)
      }
      if (unaryConfigFire) {
        unaryConfigCount += 1
        dut.io.unaryCfg.bits.frameId.expect(frameId.U)
        dut.io.unaryCfg.bits.codeCount.expect(values.size.U)
        dut.io.unaryCfg.bits.k.expect(expected.k.U)
      }
      if (remainderConfigFire) {
        remainderConfigCount += 1
        dut.io.remainderCfg.bits.frameId.expect(frameId.U)
        dut.io.remainderCfg.bits.codeCount.expect(values.size.U)
        dut.io.remainderCfg.bits.k.expect(expected.k.U)
      }
      if (rawFire) raw :+= dut.io.raw.bits.codes(0).peek().litValue
      if (quotientFire)
        quotient :+= dut.io.quotient.bits.codes(0).peek().litValue
      if (remainderFire)
        remainder :+= dut.io.remainder.bits.codes(0).peek().litValue
      if (completion) {
        completionCount += 1
        dut.io.complete.bits.frameId.expect(frameId.U)
        dut.io.complete.bits.blockIndex.expect(blockIndex.U)
        dut.io.complete.bits.raw.expect(expected.raw.B)
        dut.io.complete.bits.k.expect(expected.k.U)
      }
      dut.io.error.valid.expect(false.B)
      dut.clock.step()

      if (responseFire) pending = None
      if (readFire) {
        pending = Some(readPosition)
        readCount += 1
      }
      cycles += 1
    }

    assert(cycles < 200000, "Rice replay scheduler timed out")
    assert(pending.isEmpty)
    decisionSeen.foreach(seen => assert(seen == expected))
    assert(decisionSeen.contains(expected))
    val expectedFieldConfigurations = if (expected.raw) 0 else 1
    assert(unaryConfigCount == expectedFieldConfigurations)
    assert(remainderConfigCount == expectedFieldConfigurations)
    RunResult(expected, formatCount, raw, quotient, remainder,
      readCount, completionCount)
  }

  it should "analyze once and replay a selected raw block exactly" in {
    test(new RiceMappedBlockReplayScheduler())
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val values = Vector.fill(17)(BigInt(65535))
      val result = run(dut, reference = 12345, values, seed = 0x1210L)
      assert(result.decision.raw)
      assert(result.formatCount == 1)
      assert(result.raw == values)
      assert(result.quotient.isEmpty)
      assert(result.remainder.isEmpty)
      assert(result.readCount == 2 * values.size)
      assert(result.completionCount == 1)
      dut.io.busy.expect(false.B)
    }
  }

  it should "replay every quotient before every remainder for selected Rice" in {
    test(new RiceMappedBlockReplayScheduler())
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val values = Vector[BigInt](0, 1, 2, 3, 4, 5, 6, 7, 8, 15, 16)
      val result = run(dut, reference = 222, values, seed = 0x5151L)
      assert(!result.decision.raw)
      assert(result.formatCount == 1)
      assert(result.raw.isEmpty)
      assert(result.quotient == values.map(_ >> result.decision.k))
      val mask = (BigInt(1) << result.decision.k) - 1
      assert(result.remainder == values.map(_ & mask))
      assert(result.readCount == 3 * values.size)
      assert(result.completionCount == 1)
      dut.io.busy.expect(false.B)
    }
  }

  it should "exercise the zero-bit remainder replay at k zero" in {
    test(new RiceMappedBlockReplayScheduler())
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val values = Vector.fill(13)(BigInt(0))
      val result = run(dut, reference = 9, values, seed = 0x0000L)
      assert(result.decision == oracle(values))
      assert(result.decision.k == 0)
      assert(result.quotient == values)
      assert(result.remainder == values)
      assert(result.readCount == 3 * values.size)
    }
  }

  it should "reject non-owning and inconsistent descriptors without reads" in {
    test(new RiceMappedBlockReplayScheduler(8, 7, 5)) { dut =>
      initialize(dut)
      sendDescriptor(dut, 3, 2, available = false,
        status = StreamStatus.ProtocolViolation)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.io.read.valid.expect(false.B)

      pokeTag(dut, 9, 1, 7, lastBlock = true)
      dut.io.descriptor.bits.reference.poke(4.U)
      dut.io.descriptor.bits.mappedCount.poke(2.U)
      dut.io.descriptor.bits.artifactAvailable.poke(true.B)
      dut.io.descriptor.bits.selectionStatus.poke(StreamStatus.Success)
      dut.io.descriptor.valid.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
    }
  }

  it should "abort a mismatched addressed response and recover cleanly" in {
    test(new RiceMappedBlockReplayScheduler(8, 7, 5)) { dut =>
      initialize(dut)
      sendDescriptor(dut, 10, 2, frameId = 20, blockIndex = 5)
      dut.io.read.ready.poke(true.B)
      var waited = 0
      while (!dut.io.read.valid.peekBoolean() && waited < 20) {
        dut.clock.step()
        waited += 1
      }
      assert(waited < 20)
      val position = dut.io.read.bits.position.peek().litValue
      dut.clock.step()
      dut.io.read.ready.poke(false.B)

      dut.io.readIn.bits.tag.frameId.poke(21.U)
      dut.io.readIn.bits.tag.blockIndex.poke(5.U)
      dut.io.readIn.bits.tag.itemCount.poke(3.U)
      dut.io.readIn.bits.tag.lastBlock.poke(true.B)
      dut.io.readIn.bits.position.poke(position.U)
      dut.io.readIn.bits.mappedValue.poke(1.U)
      dut.io.readIn.valid.poke(true.B)
      dut.io.readIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.readIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(false.B)

      val recovered = run(dut, 7, Vector(0, 1, 0), seed = 0x777L)
      assert(recovered.completionCount == 1)
    }
  }
}
