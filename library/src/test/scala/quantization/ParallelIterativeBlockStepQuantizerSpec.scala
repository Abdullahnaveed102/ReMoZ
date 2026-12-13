/*
 * ReMoZ | quantization | ParallelIterativeBlockStepQuantizerSpec
 *
 * - Match rounded indices and hold the reserved result under stalls.
 * - Retain full 32-bit values and configuration across blocks.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.testutil.ReadyValidBlockLifecycleMonitor
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies exact arithmetic, block lifetime, and output reservation. */
class ParallelIterativeBlockStepQuantizerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ParallelIterativeBlockStepQuantizer"

  private def configure(
      dut: ParallelIterativeBlockStepQuantizer,
      frameId: Int,
      step: BigInt
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.quantStep.poke(step.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBlock(
      dut: ParallelIterativeBlockStepQuantizer,
      frameId: Int,
      blockIndex: Int,
      samples: Seq[BigInt],
      minimum: BigInt,
      maximum: BigInt,
      last: Boolean
  ): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(samples.size.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.samples(index).poke(
        (if (index < samples.size) samples(index) else BigInt(0)).U
      )
    }
    dut.io.in.bits.min.poke(minimum.U)
    dut.io.in.bits.max.poke(maximum.U)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForResult(
      dut: ParallelIterativeBlockStepQuantizer,
      limit: Int = 100
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit)
  }

  it should "match rounded indices and hold the reserved result under stalls" in {
    test(new ParallelIterativeBlockStepQuantizer(
      sampleBits = 16, maxBlockSize = 6
    )) { dut =>
      configure(dut, frameId = 21, step = 4)
      sendBlock(dut, 21, 0, Seq[BigInt](10, 11, 12, 17), 10, 17, last = true)
      waitForResult(dut)

      dut.io.out.bits.tag.frameId.expect(21.U)
      dut.io.out.bits.base.expect(10.U)
      dut.io.out.bits.bitWidth.expect(2.U)
      Seq(0, 0, 1, 2, 0, 0).zipWithIndex.foreach {
        case (value, index) => dut.io.out.bits.offsets(index).expect(value.U)
      }
      dut.clock.step(5)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.base.expect(10.U)
      dut.io.out.bits.offsets(3).expect(2.U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "retain full 32-bit values and configuration across blocks" in {
    test(new ParallelIterativeBlockStepQuantizer(
      sampleBits = 32, maxBlockSize = 2
    )) { dut =>
      val maximum = (BigInt(1) << 32) - 1
      configure(dut, frameId = 22, step = 1)

      sendBlock(dut, 22, 0, Seq(BigInt(9), BigInt(9)), 9, 9, last = false)
      waitForResult(dut)
      dut.io.out.bits.bitWidth.expect(0.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(false.B)

      dut.io.out.ready.poke(false.B)
      sendBlock(dut, 22, 1, Seq(BigInt(0), maximum), 0, maximum, last = true)
      waitForResult(dut)
      dut.io.out.bits.bitWidth.expect(32.U)
      dut.io.out.bits.offsets(0).expect(0.U)
      dut.io.out.bits.offsets(1).expect(maximum.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "obey the shared block lifecycle across stalls and reset epochs" in {
    test(new ParallelIterativeBlockStepQuantizer(
      sampleBits = 16, maxBlockSize = 4, parallelLanes = 2
    )) { dut =>
      val lifecycle = new ReadyValidBlockLifecycleMonitor(
        "parallel iterative block-step output", maximumItems = 4)

      def outputPayload: BigInt = {
        val fields = Vector(
          dut.io.out.bits.tag.frameId.peek().litValue,
          dut.io.out.bits.tag.blockIndex.peek().litValue,
          dut.io.out.bits.tag.itemCount.peek().litValue,
          if (dut.io.out.bits.tag.lastBlock.peek().litToBoolean) BigInt(1)
          else BigInt(0),
          dut.io.out.bits.base.peek().litValue,
          dut.io.out.bits.bitWidth.peek().litValue
        ) ++ (0 until 4).map(index =>
          dut.io.out.bits.offsets(index).peek().litValue)
        fields.foldLeft(BigInt(0))((packed, value) =>
          (packed << 64) | value)
      }

      def tick(reset: Boolean = false): Unit = {
        lifecycle.observe(
          valid = dut.io.out.valid.peek().litToBoolean,
          ready = dut.io.out.ready.peek().litToBoolean,
          payload = outputPayload,
          frameId = dut.io.out.bits.tag.frameId.peek().litValue,
          blockIndex = dut.io.out.bits.tag.blockIndex.peek().litValue,
          items = dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
          lastBlock = dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
          reset = reset)
        dut.clock.step()
      }

      def configureFrame(frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.quantStep.poke(4.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        tick()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(blockIndex: Int, last: Boolean, values: Vector[Int]): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) tick()
        dut.io.in.bits.tag.frameId.poke(72.U)
        dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
        dut.io.in.bits.tag.itemCount.poke(values.size.U)
        dut.io.in.bits.tag.lastBlock.poke(last.B)
        values.indices.foreach(index =>
          dut.io.in.bits.samples(index).poke(values(index).U))
        (values.size until 4).foreach(index =>
          dut.io.in.bits.samples(index).poke(0.U))
        dut.io.in.bits.min.poke(values.min.U)
        dut.io.in.bits.max.poke(values.max.U)
        dut.io.in.valid.poke(true.B)
        tick()
        dut.io.in.valid.poke(false.B)
      }

      def awaitOutput(): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 300) {
          tick()
          cycles += 1
        }
        assert(cycles < 300, "monitored block quantizer did not respond")
      }

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      // First reserve a result, then prove reset starts a new monitor epoch.
      configureFrame(71)
      dut.io.in.bits.tag.frameId.poke(71.U)
      dut.io.in.bits.tag.blockIndex.poke(0.U)
      dut.io.in.bits.tag.itemCount.poke(2.U)
      dut.io.in.bits.tag.lastBlock.poke(true.B)
      dut.io.in.bits.samples(0).poke(4.U)
      dut.io.in.bits.samples(1).poke(12.U)
      dut.io.in.bits.samples(2).poke(0.U)
      dut.io.in.bits.samples(3).poke(0.U)
      dut.io.in.bits.min.poke(4.U)
      dut.io.in.bits.max.poke(12.U)
      dut.io.in.valid.poke(true.B)
      tick()
      dut.io.in.valid.poke(false.B)
      awaitOutput()
      tick()
      dut.reset.poke(true.B)
      tick(reset = true)
      dut.reset.poke(false.B)
      tick()

      // A fresh two-block frame must retain its complete record while stalled.
      configureFrame(72)
      send(blockIndex = 0, last = false, Vector(8, 12, 16))
      awaitOutput()
      tick()
      tick()
      dut.io.out.ready.poke(true.B)
      tick()
      dut.io.out.ready.poke(false.B)

      send(blockIndex = 1, last = true, Vector(20, 24))
      awaitOutput()
      tick()
      dut.io.out.ready.poke(true.B)
      tick()
      dut.io.out.ready.poke(false.B)
      tick()

      lifecycle.requireDrained()
      assert(lifecycle.resetCount == 1)
      assert(lifecycle.blockCount == 2)
      assert(lifecycle.frameCount == 1)
      assert(lifecycle.itemCount == 5)
    }
  }

  it should "preserve exact block codes while the radix-8 schedule reduces cycles" in {
    final case class Observation(
        cycles: Int,
        base: BigInt,
        bitWidth: BigInt,
        offsets: Vector[BigInt]
    )

    val values = Vector.tabulate(64) { index =>
      BigInt((index * index * 29 + index * 17 + 5) & 0xffff)
    }

    def observe(quotientBitsPerCycle: Int): Observation = {
      var result: Option[Observation] = None
      test(new ParallelIterativeBlockStepQuantizer(
        sampleBits = 16,
        maxBlockSize = 64,
        parallelLanes = 8,
        dividerQuotientBitsPerCycle = quotientBitsPerCycle
      )) { dut =>
        configure(dut, frameId = 91, step = 7)
        sendBlock(
          dut,
          frameId = 91,
          blockIndex = 0,
          samples = values,
          minimum = values.min,
          maximum = values.max,
          last = true
        )
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000, "grouped-divider quantizer timed out")
        result = Some(Observation(
          cycles,
          dut.io.out.bits.base.peek().litValue,
          dut.io.out.bits.bitWidth.peek().litValue,
          Vector.tabulate(64)(index =>
            dut.io.out.bits.offsets(index).peek().litValue)
        ))
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
      }
      result.getOrElse(fail("quantizer observation was not captured"))
    }

    val scalar = observe(1)
    val grouped = observe(3)
    assert(grouped.base == scalar.base)
    assert(grouped.bitWidth == scalar.bitWidth)
    assert(grouped.offsets == scalar.offsets)
    assert(grouped.cycles < scalar.cycles,
      s"radix-8 did not reduce cycles: ${grouped.cycles} >= ${scalar.cycles}")
    println(
      "STEP3_QUANTIZER_IMPACT" +
        s"|architecture=scalar-qpc1|work_items=64|total_cycles=${scalar.cycles}")
    println(
      "STEP3_QUANTIZER_IMPACT" +
        s"|architecture=radix8-qpc3|work_items=64|total_cycles=${grouped.cycles}")
  }
}
