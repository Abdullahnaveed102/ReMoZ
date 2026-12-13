/*
 * ReMoZ | coding | PositionFlagBitmapCodecSpec
 *
 * - Round-trip all 4096 positions as exactly 512 canonical bytes.
 * - Pack every count from one through 64 under independent stalls.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Connects the maximum-capacity packer and parser without format adapters. */
class PositionFlagBitmapRoundTrip4096Harness extends Module {
  val io = IO(new Bundle {
    val packerCfg = Flipped(Decoupled(new PositionFlagBitmapConfig(4096)))
    val parserCfg = Flipped(Decoupled(new PositionFlagBitmapConfig(4096)))
    val in = Flipped(Decoupled(new PositionFlagBeat))
    val out = Decoupled(new PositionFlagBeat)
    val byteTransfer = Valid(new ByteBeat(1))
    val packerError = Valid(StreamStatus())
    val parserError = Valid(StreamStatus())
    val packerBusy = Output(Bool())
    val parserBusy = Output(Bool())
  })

  private val packer = Module(new PositionFlagBitmapPacker(4096))
  private val parser = Module(new PositionFlagBitmapParser(4096))

  packer.io.cfg <> io.packerCfg
  parser.io.cfg <> io.parserCfg
  packer.io.in <> io.in
  parser.io.in <> packer.io.out
  io.out <> parser.io.out

  io.byteTransfer.valid := packer.io.out.valid && packer.io.out.ready
  io.byteTransfer.bits := packer.io.out.bits
  io.packerError := packer.io.error
  io.parserError := parser.io.error
  io.packerBusy := packer.io.busy
  io.parserBusy := parser.io.busy
}

/**
  * Checks the generic position bitmap against an independent byte model.
  * Every supported 64-position extent is exercised with independent input and
  * output stalls so framing and pending-output stability are covered as well
  * as the bit order.
  */
class PositionFlagBitmapCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PositionFlagBitmapPacker"

  private def flags(count: Int): Vector[Boolean] =
    Vector.tabulate(count)(position =>
      ((position * 17 + count * 3) % 7) < 3)

  private def bytes(source: Seq[Boolean]): Vector[Int] =
    source.grouped(8).map(group =>
      group.zipWithIndex.foldLeft(0) { case (value, (flag, bit)) =>
        if (flag) value | (1 << bit) else value
      }).toVector

  private def configurePacker(
      dut: PositionFlagBitmapPacker,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.positionCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def configureParser(
      dut: PositionFlagBitmapParser,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.positionCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def outputByte(
      dut: PositionFlagBitmapPacker
  ): (BigInt, BigInt, Boolean, Boolean) = (
    dut.io.out.bits.data.peek().litValue,
    dut.io.out.bits.nBytes.peek().litValue,
    dut.io.out.bits.frameStart.peek().litToBoolean,
    dut.io.out.bits.frameEnd.peek().litToBoolean
  )

  it should "round-trip all 4096 positions as exactly 512 canonical bytes" in {
    test(new PositionFlagBitmapRoundTrip4096Harness) { dut =>
      dut.io.packerCfg.valid.poke(false.B)
      dut.io.parserCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def runFrame(
          source: Vector[Boolean],
          seed: Long
      ): (Vector[(Int, Int, Boolean, Boolean)],
          Vector[(Boolean, Boolean, Boolean)]) = {
        dut.io.packerCfg.bits.positionCount.poke(source.size.U)
        dut.io.parserCfg.bits.positionCount.poke(source.size.U)
        dut.io.packerCfg.valid.poke(true.B)
        dut.io.parserCfg.valid.poke(true.B)
        dut.io.packerCfg.ready.expect(true.B)
        dut.io.parserCfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.packerCfg.valid.poke(false.B)
        dut.io.parserCfg.valid.poke(false.B)

        val observedBytes = ArrayBuffer.empty[(Int, Int, Boolean, Boolean)]
        val observedFlags = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
        val random = new Random(seed)
        var sent = 0
        var holdingInput = false
        var heldOutput = Option.empty[(Boolean, Boolean, Boolean)]
        var cycles = 0

        while ((sent < source.size || observedFlags.size < source.size) &&
            cycles < 200000) {
          if (!holdingInput && sent < source.size && random.nextInt(4) != 0)
            holdingInput = true

          dut.io.in.valid.poke(holdingInput.B)
          if (holdingInput) {
            dut.io.in.bits.flag.poke(source(sent).B)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
          }
          val outputReady = random.nextBoolean()
          dut.io.out.ready.poke(outputReady.B)
          dut.io.packerError.valid.expect(false.B)
          dut.io.parserError.valid.expect(false.B)

          val inputFire = holdingInput &&
            dut.io.in.ready.peek().litToBoolean
          val outputValid = dut.io.out.valid.peek().litToBoolean
          val currentOutput = if (outputValid) Some((
            dut.io.out.bits.flag.peek().litToBoolean,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )) else None
          heldOutput.foreach(expectedHeld => assert(
            currentOutput.contains(expectedHeld),
            s"pending round-trip flag changed at cycle=$cycles"
          ))
          if (outputValid && outputReady)
            observedFlags += currentOutput.get
          heldOutput =
            if (outputValid && !outputReady) currentOutput else None

          if (dut.io.byteTransfer.valid.peek().litToBoolean) {
            observedBytes += ((
              dut.io.byteTransfer.bits.data.peek().litValue.toInt,
              dut.io.byteTransfer.bits.nBytes.peek().litValue.toInt,
              dut.io.byteTransfer.bits.frameStart.peek().litToBoolean,
              dut.io.byteTransfer.bits.frameEnd.peek().litToBoolean
            ))
          }

          dut.clock.step()
          if (inputFire) {
            sent += 1
            holdingInput = false
          }
          cycles += 1
        }

        assert(cycles < 200000)
        assert(sent == source.size)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.packerBusy.expect(false.B)
        dut.io.parserBusy.expect(false.B)
        (observedBytes.toVector, observedFlags.toVector)
      }

      val maximumSource = flags(4096)
      val maximumExpectedBytes = bytes(maximumSource)
      val (maximumBytes, maximumFlags) =
        runFrame(maximumSource, seed = 0x4096512L)

      assert(maximumExpectedBytes.size == 512)
      assert(maximumBytes.size == 512)
      assert(maximumBytes.map(_._1) == maximumExpectedBytes)
      assert(maximumBytes.forall(_._2 == 1))
      assert(maximumBytes.zipWithIndex.forall {
        case ((_, _, start, end), index) =>
          start == (index == 0) && end == (index == 511)
      })
      assert(maximumFlags.map(_._1) == maximumSource)
      assert(maximumFlags.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == 4095)
      })

      // A second transaction proves clean reuse without reset and makes the
      // terminal high-padding rule observable (bits 5..7 must remain zero).
      val recoverySource = Vector(true, false, true, true, false)
      val (recoveryBytes, recoveryFlags) =
        runFrame(recoverySource, seed = 0x504144L)
      assert(recoveryBytes == Vector((0x0d, 1, true, true)))
      assert((recoveryBytes.head._1 & 0xe0) == 0)
      assert(recoveryFlags.map(_._1) == recoverySource)
      assert(recoveryFlags.head._2)
      assert(recoveryFlags.last._3)
    }
  }

  it should "pack every count from one through 64 under independent stalls" in {
    test(new PositionFlagBitmapPacker(maxPositions = 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (count <- 1 to 64) {
        val source = flags(count)
        val expected = bytes(source)
        val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        val random = new Random(0x5041434bL + count)
        configurePacker(dut, count)

        var sent = 0
        var holdingInput = false
        var heldOutput = Option.empty[(BigInt, BigInt, Boolean, Boolean)]
        var cycles = 0
        while ((sent < count || observed.size < expected.size) && cycles < 4096) {
          if (!holdingInput && sent < count && random.nextBoolean())
            holdingInput = true

          dut.io.in.valid.poke(holdingInput.B)
          if (holdingInput) {
            dut.io.in.bits.flag.poke(source(sent).B)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == count - 1).B)
          }
          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          dut.io.error.valid.expect(false.B)

          val inFire = holdingInput && dut.io.in.ready.peek().litToBoolean
          val outValid = dut.io.out.valid.peek().litToBoolean
          val current = if (outValid) Some(outputByte(dut)) else None
          heldOutput.foreach(expectedHeld => assert(
            current.contains(expectedHeld),
            s"pending byte changed for count=$count at cycle=$cycles"
          ))
          val outFire = outValid && ready
          if (outFire) {
            val beat = current.get
            assert(beat._2 == 1)
            observed += ((beat._1.toInt, beat._3, beat._4))
          }
          heldOutput = if (outValid && !ready) current else None

          dut.clock.step()
          if (inFire) {
            sent += 1
            holdingInput = false
          }
          cycles += 1
        }

        assert(cycles < 4096, s"packer timed out for count=$count")
        assert(sent == count)
        assert(observed.map(_._1).toVector == expected)
        assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == expected.size - 1)
        })
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.busy.expect(false.B)
      }
    }
  }

  it should "reject bad counts and flag markers, then recover without reset" in {
    test(new PositionFlagBitmapPacker(maxPositions = 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      configurePacker(dut, count = 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)

      configurePacker(dut, count = 2)
      dut.io.in.bits.flag.poke(true.B)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.io.busy.expect(false.B)
      dut.clock.step()

      configurePacker(dut, count = 1)
      dut.io.in.bits.flag.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(1.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
    }
  }

  behavior of "PositionFlagBitmapParser"

  it should "parse every count from one through 64 under independent stalls" in {
    test(new PositionFlagBitmapParser(maxPositions = 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (count <- 1 to 64) {
        val expected = flags(count)
        val source = bytes(expected)
        val observed = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
        val random = new Random(0x50415253L + count)
        configureParser(dut, count)

        var sent = 0
        var holdingInput = false
        var heldOutput = Option.empty[(Boolean, Boolean, Boolean)]
        var cycles = 0
        while ((sent < source.size || observed.size < count) && cycles < 4096) {
          if (!holdingInput && sent < source.size && random.nextBoolean())
            holdingInput = true

          dut.io.in.valid.poke(holdingInput.B)
          if (holdingInput) {
            dut.io.in.bits.data.poke(source(sent).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
          }
          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          dut.io.error.valid.expect(false.B)

          val inFire = holdingInput && dut.io.in.ready.peek().litToBoolean
          val outValid = dut.io.out.valid.peek().litToBoolean
          val current = if (outValid) Some((
            dut.io.out.bits.flag.peek().litToBoolean,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          )) else None
          heldOutput.foreach(expectedHeld => assert(
            current.contains(expectedHeld),
            s"pending flag changed for count=$count at cycle=$cycles"
          ))
          val outFire = outValid && ready
          if (outFire) observed += current.get
          heldOutput = if (outValid && !ready) current else None

          dut.clock.step()
          if (inFire) {
            sent += 1
            holdingInput = false
          }
          cycles += 1
        }

        assert(cycles < 4096, s"parser timed out for count=$count")
        assert(sent == source.size)
        assert(observed.map(_._1).toVector == expected)
        assert(observed.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == count - 1)
        })
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.busy.expect(false.B)
      }
    }
  }

  it should "reject bad counts, byte metadata, markers, and padding, then recover" in {
    test(new PositionFlagBitmapParser(maxPositions = 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def malformed(
          count: Int,
          data: Int,
          nBytes: Int,
          start: Boolean,
          end: Boolean
      ): Unit = {
        configureParser(dut, count)
        dut.io.in.bits.data.poke(data.U)
        dut.io.in.bits.nBytes.poke(nBytes.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.MalformedStream)
        dut.io.out.valid.expect(false.B)
        dut.io.busy.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      configureParser(dut, count = 0)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.busy.expect(false.B)
      dut.clock.step()

      malformed(count = 1, data = 0, nBytes = 0, start = true, end = true)
      malformed(count = 1, data = 0, nBytes = 1, start = false, end = true)
      malformed(count = 5, data = 0x80, nBytes = 1, start = true, end = true)

      configureParser(dut, count = 1)
      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.flag.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
