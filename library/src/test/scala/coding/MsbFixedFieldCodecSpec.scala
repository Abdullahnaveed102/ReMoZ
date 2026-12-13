/*
 * ReMoZ | coding | MsbFixedFieldCodecSpec
 *
 * - Match exact SZx one-bit state-map byte order.
 * - Match exact SZx two-bit leading-map byte order.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Direct reciprocal harness; no format adapter is permitted on the byte edge. */
class MsbFixedFieldRoundTripHarness(
    val fieldWidth: Int,
    val maxFields: Int
) extends Module {
  val io = IO(new Bundle {
    val packerCfg = Flipped(Decoupled(new MsbFixedFieldConfig(maxFields)))
    val parserCfg = Flipped(Decoupled(new MsbFixedFieldConfig(maxFields)))
    val in = Flipped(Decoupled(new MsbFixedFieldBeat(fieldWidth)))
    val out = Decoupled(new MsbFixedFieldBeat(fieldWidth))
    val byteTransfer = Valid(new ByteBeat(1))
    val packerError = Valid(StreamStatus())
    val parserError = Valid(StreamStatus())
  })

  private val packer = Module(new MsbFixedFieldPacker(fieldWidth, maxFields))
  private val parser = Module(new MsbFixedFieldParser(fieldWidth, maxFields))
  packer.io.cfg <> io.packerCfg
  parser.io.cfg <> io.parserCfg
  packer.io.in <> io.in
  parser.io.in <> packer.io.out
  io.out <> parser.io.out
  io.byteTransfer.valid := packer.io.out.valid && packer.io.out.ready
  io.byteTransfer.bits := packer.io.out.bits
  io.packerError := packer.io.error
  io.parserError := parser.io.error
}

/** Exact-order, stall, padding, malformed-input, and capacity tests. */
class MsbFixedFieldCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "MsbFixedFieldPacker and MsbFixedFieldParser"

  private def model(values: Seq[Int], width: Int): Vector[Int] = {
    val perByte = 8 / width
    values.grouped(perByte).map { group =>
      group.zipWithIndex.foldLeft(0) { case (byte, (value, index)) =>
        byte | (value << (8 - width * (index + 1)))
      }
    }.toVector
  }

  private def runRoundTrip(
      width: Int,
      maxFields: Int,
      values: Vector[Int],
      seed: Long
  ): Unit = {
    test(new MsbFixedFieldRoundTripHarness(width, maxFields)) { dut =>
      dut.io.packerCfg.valid.poke(false.B)
      dut.io.parserCfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.packerCfg.bits.fieldCount.poke(values.size.U)
      dut.io.parserCfg.bits.fieldCount.poke(values.size.U)
      dut.io.packerCfg.valid.poke(true.B)
      dut.io.parserCfg.valid.poke(true.B)
      while (!dut.io.packerCfg.ready.peek().litToBoolean ||
          !dut.io.parserCfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.packerCfg.valid.poke(false.B)
      dut.io.parserCfg.valid.poke(false.B)

      val expectedBytes = model(values, width)
      val observedBytes = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val observedValues = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(seed)
      var sent = 0
      var holdingInput = false
      var heldOutput = Option.empty[(Int, Boolean, Boolean)]
      var cycles = 0

      while ((sent < values.size || observedValues.size < values.size) &&
          cycles < 20000) {
        if (!holdingInput && sent < values.size && random.nextInt(4) != 0)
          holdingInput = true
        dut.io.in.valid.poke(holdingInput.B)
        if (holdingInput) {
          dut.io.in.bits.value.poke(values(sent).U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        }

        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.packerError.valid.expect(false.B)
        dut.io.parserError.valid.expect(false.B)

        val inFire =
          holdingInput && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val current = if (outValid) Some((
          dut.io.out.bits.value.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )) else None
        heldOutput.foreach(expected => assert(current.contains(expected)))
        if (outValid && ready) observedValues += current.get
        heldOutput = if (outValid && !ready) current else None

        if (dut.io.byteTransfer.valid.peek().litToBoolean) {
          observedBytes += ((
            dut.io.byteTransfer.bits.data.peek().litValue.toInt,
            dut.io.byteTransfer.bits.frameStart.peek().litToBoolean,
            dut.io.byteTransfer.bits.frameEnd.peek().litToBoolean
          ))
          dut.io.byteTransfer.bits.nBytes.expect(1.U)
        }

        dut.clock.step()
        if (inFire) {
          sent += 1
          holdingInput = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(observedBytes.map(_._1).toVector == expectedBytes)
      assert(observedBytes.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == expectedBytes.size - 1)
      })
      assert(observedValues.map(_._1).toVector == values)
      assert(observedValues.zipWithIndex.forall {
        case ((_, start, end), index) =>
          start == (index == 0) && end == (index == values.size - 1)
      })
    }
  }

  it should "match exact SZx one-bit state-map byte order" in {
    assert(model(Vector(1, 0, 1, 1, 0, 0, 1, 0, 1, 1), 1) ==
      Vector(0xb2, 0xc0))
    runRoundTrip(
      1,
      32,
      Vector(1, 0, 1, 1, 0, 0, 1, 0, 1, 1),
      0x53544154454d4150L
    )
  }

  it should "match exact SZx two-bit leading-map byte order" in {
    assert(model(Vector(0, 1, 2, 3, 1), 2) ==
      Vector(0x1b, 0x40))
    runRoundTrip(
      2,
      128,
      Vector(0, 1, 2, 3, 1),
      0x4c4541444d41504cL
    )
  }

  it should "round-trip maximum SZx profile extents under random stalls" in {
    runRoundTrip(
      1,
      32,
      Vector.tabulate(32)(index => (index * 5 + 1) & 1),
      0x535a5831L
    )
    runRoundTrip(
      2,
      128,
      Vector.tabulate(128)(index => (index * 3 + 2) & 3),
      0x535a5832L
    )
  }

  it should "reject nonzero low padding in a terminal byte" in {
    test(new MsbFixedFieldParser(2, 128)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      dut.io.cfg.bits.fieldCount.poke(5.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.data.poke(0x1b.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      for (_ <- 0 until 4) {
        while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }

      dut.io.in.bits.data.poke(0x41.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject unsupported widths and capacities" in {
    assertThrows[IllegalArgumentException] {
      test(new MsbFixedFieldPacker(3, 16)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new MsbFixedFieldParser(3, 16)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new MsbFixedFieldPacker(1, 0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new MsbFixedFieldParser(2, 4097)) { _ => () }
    }
  }
}
