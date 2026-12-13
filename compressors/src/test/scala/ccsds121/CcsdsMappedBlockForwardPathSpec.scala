/*
 * ReMoZ | ccsds121 | CcsdsMappedBlockForwardPathSpec
 *
 * - Emit exact raw, k-zero, and nonzero-k blocks and reuse storage.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.coding._
import modularhwcomp.protocol._
import modularhwcomp.storage.MappedBlockArtifactStoreAddressed
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Test-only owner/scheduler/field-codec/formatter integration boundary. */
private class CcsdsMappedBlockForwardHarness(
    sampleBits: Int = 16,
    maxCodes: Int = 63,
    maxK: Int = 13) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val decision = Valid(new RiceRawBlockOptionCostResult(
      sampleBits, maxCodes + 1, maxK, 4))
    val out = Decoupled(new EntropyBitBeat)
    val info = Decoupled(new CcsdsBasicBlockInfo(
      sampleBits, maxCodes, maxK, 16))
    val complete = Valid(new BlockTag)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val owner = Module(
    new MappedBlockArtifactStoreAddressed(sampleBits, maxCodes))
  private val scheduler = Module(
    new RiceMappedBlockReplayScheduler(sampleBits, maxCodes, maxK, 4, 16))
  private val unary = Module(
    new RiceUnaryQuotientEncoder(sampleBits, maxCodes, maxK, 16))
  private val remainder = Module(
    new RiceFixedRemainderEncoder(sampleBits, maxCodes, maxK, 16))
  private val formatter = Module(
    new CcsdsBasicBlockFormatter(sampleBits, maxCodes, maxK, 16))

  owner.io.cfg <> io.cfg
  owner.io.in <> io.in
  scheduler.io.descriptor <> owner.io.descriptor
  owner.io.read <> scheduler.io.read
  scheduler.io.readIn <> owner.io.readOut

  scheduler.io.decision.ready := true.B
  io.decision.valid := scheduler.io.decision.fire
  io.decision.bits := scheduler.io.decision.bits
  formatter.io.cfg <> scheduler.io.formatCfg
  unary.io.cfg <> scheduler.io.unaryCfg
  remainder.io.cfg <> scheduler.io.remainderCfg
  formatter.io.raw <> scheduler.io.raw
  unary.io.in <> scheduler.io.quotient
  remainder.io.in <> scheduler.io.remainder
  formatter.io.unary <> unary.io.out
  formatter.io.remainder <> remainder.io.out
  unary.io.info.ready := true.B
  remainder.io.info.ready := true.B
  io.out <> formatter.io.out
  io.info <> formatter.io.info

  private val tagReg = Reg(new BlockTag)
  private val schedulerDoneReg = RegInit(false.B)
  private val formatterDoneReg = RegInit(false.B)
  when(io.cfg.fire) {
    tagReg := io.cfg.bits
    schedulerDoneReg := false.B
    formatterDoneReg := false.B
  }
  when(scheduler.io.complete.valid) {
    schedulerDoneReg := true.B
  }
  when(io.info.fire) {
    formatterDoneReg := true.B
  }

  private val schedulerDone = schedulerDoneReg || scheduler.io.complete.valid
  private val formatterDone = formatterDoneReg || io.info.fire
  owner.io.release.valid := schedulerDone && formatterDone
  owner.io.release.bits.tag := tagReg
  io.complete.valid := owner.io.release.fire
  io.complete.bits := tagReg

  private val errorSources = Vector(
    owner.io.error,
    scheduler.io.error,
    unary.io.error,
    remainder.io.error,
    formatter.io.error)
  io.error.valid := errorSources.map(_.valid).reduce(_ || _)
  io.error.bits := MuxCase(StreamStatus.InternalError,
    errorSources.map(source => source.valid -> source.bits))
  io.busy := owner.io.busy || scheduler.io.busy ||
    unary.io.info.valid || remainder.io.info.valid || formatter.io.info.valid
}

/** Byte-exact connected forward-path tests against an independent bit oracle. */
class CcsdsMappedBlockForwardPathSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "CCSDS mapped-block connected forward path"

  private def bits(value: BigInt, width: Int): Vector[Int] =
    (width - 1 to 0 by -1).map(index =>
      if (value.testBit(index)) 1 else 0).toVector

  private def choose(values: Vector[BigInt]): (Boolean, Int, BigInt) = {
    val rawCost = BigInt(20 + 16 * values.size)
    val split = (0 to 13).map { k =>
      BigInt(20) + values.map(value => (value >> k) + 1 + k).sum -> k
    }.minBy { case (cost, k) => (cost, k) }
    if (rawCost <= split._1) (true, 0, rawCost)
    else (false, split._2, split._1)
  }

  private def oracle(
      reference: BigInt,
      values: Vector[BigInt]): (Vector[Int], Boolean, Int) = {
    val (raw, k, _) = choose(values)
    val option = if (raw) 15 else k + 1
    val header = bits(option, 4) ++ bits(reference, 16)
    val payload = if (raw) {
      values.flatMap(value => bits(value, 16))
    } else {
      val unary = values.flatMap(value =>
        Vector.fill((value >> k).toInt)(0) :+ 1)
      val fixed = if (k == 0) Vector.empty
      else values.flatMap(value => bits(value & ((BigInt(1) << k) - 1), k))
      unary ++ fixed
    }
    (header ++ payload, raw, k)
  }

  private def initialize(dut: CcsdsMappedBlockForwardHarness): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
  }

  private def runBlock(
      dut: CcsdsMappedBlockForwardHarness,
      frameId: Int,
      blockIndex: Int,
      reference: BigInt,
      values: Vector[BigInt],
      seed: Long): Unit = {
    val (expectedBits, expectedRaw, expectedK) = oracle(reference, values)
    val random = new Random(seed)

    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.blockIndex.poke(blockIndex.U)
    dut.io.cfg.bits.itemCount.poke((values.size + 1).U)
    dut.io.cfg.bits.lastBlock.poke(true.B)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val source = reference +: values
    source.indices.foreach { index =>
      dut.io.in.bits.codes(0).poke(source(index).U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index + 1 == source.size).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)

    var observed = Vector.empty[Int]
    var decisionCount = 0
    var infoCount = 0
    var completionCount = 0
    var cycles = 0
    var stalledBit: Option[(Int, Boolean, Boolean)] = None
    while (completionCount == 0 && cycles < 300000) {
      val outReady = random.nextInt(4) != 0
      val infoReady = random.nextBoolean()
      dut.io.out.ready.poke(outReady.B)
      dut.io.info.ready.poke(infoReady.B)

      if (dut.io.out.valid.peekBoolean() && !outReady) {
        val current = (
          dut.io.out.bits.bit.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peekBoolean(),
          dut.io.out.bits.frameEnd.peekBoolean())
        stalledBit.foreach(previous => assert(previous == current,
          "connected formatter output changed under backpressure"))
        stalledBit = Some(current)
      } else stalledBit = None

      if (dut.io.decision.valid.peekBoolean()) {
        decisionCount += 1
        dut.io.decision.bits.selectedRaw.expect(expectedRaw.B)
        dut.io.decision.bits.selectedK.expect(expectedK.U)
        dut.io.decision.bits.selectedBits.expect(expectedBits.size.U)
      }
      if (dut.io.out.valid.peekBoolean() && outReady) {
        observed :+= dut.io.out.bits.bit.peek().litValue.toInt
        dut.io.out.bits.frameStart.expect((observed.size == 1).B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size == expectedBits.size).B)
      }
      if (dut.io.info.valid.peekBoolean() && infoReady) {
        infoCount += 1
        dut.io.info.bits.frameId.expect(frameId.U)
        dut.io.info.bits.codeCount.expect(values.size.U)
        dut.io.info.bits.raw.expect(expectedRaw.B)
        dut.io.info.bits.k.expect(expectedK.U)
        dut.io.info.bits.validBits.expect(expectedBits.size.U)
      }
      if (dut.io.complete.valid.peekBoolean()) {
        completionCount += 1
        dut.io.complete.bits.frameId.expect(frameId.U)
        dut.io.complete.bits.blockIndex.expect(blockIndex.U)
      }
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }

    assert(cycles < 300000, "connected forward path timed out")
    assert(observed == expectedBits)
    assert(decisionCount == 1)
    assert(infoCount == 1)
    assert(completionCount == 1)
    dut.io.busy.expect(false.B)
  }

  it should "emit exact raw, k-zero, and nonzero-k blocks and reuse storage" in {
    test(new CcsdsMappedBlockForwardHarness())
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      runBlock(dut, 1, 0, 0x1234, Vector.fill(9)(BigInt(65535)), 0x11)
      runBlock(dut, 2, 1, 0x55aa, Vector.fill(15)(BigInt(0)), 0x22)
      runBlock(dut, 3, 2, 0xabcd,
        Vector[BigInt](0, 1, 2, 3, 7, 8, 15, 16, 31, 32), 0x33)
    }
  }
}
