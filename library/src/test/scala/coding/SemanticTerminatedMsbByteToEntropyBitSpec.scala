/*
 * ReMoZ | coding | SemanticTerminatedMsbByteToEntropyBitSpec
 *
 * - Derive every possible final-bit offset and preserve stalls.
 * - Reject bad padding, early termination, and physical exhaustion.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exhaustive terminal-offset, malformed-frame, stall, and recovery coverage. */
class SemanticTerminatedMsbByteToEntropyBitSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SemanticTerminatedMsbByteToEntropyBit"

  private def initialize(
      dut: SemanticTerminatedMsbByteToEntropyBit): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.logicalEnd.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: SemanticTerminatedMsbByteToEntropyBit,
      frameId: Int,
      byteCount: Int): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.byteCount.poke(byteCount.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  it should "derive every possible final-bit offset and preserve stalls" in {
    test(new SemanticTerminatedMsbByteToEntropyBit(4, 16)) { dut =>
      initialize(dut)
      val random = new Random(0x5EAA71CL)

      for (terminalIndex <- 0 until 8) {
        val logicalBits = 8 + terminalIndex + 1
        val finalByte = 0xE7 & (0xff << (7 - terminalIndex))
        val input = Vector(0xA5, finalByte)
        val output = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
        configure(dut, 100 + terminalIndex, input.size)

        var inputIndex = 0
        var held: Option[(Boolean, Boolean, Boolean)] = None
        var cycles = 0
        while (!dut.io.info.valid.peek().litToBoolean && cycles < 1000) {
          if (inputIndex < input.size) {
            dut.io.in.valid.poke(true.B)
            dut.io.in.bits.data.poke(input(inputIndex).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
            dut.io.in.bits.frameEnd.poke((inputIndex == input.size - 1).B)
          } else {
            dut.io.in.valid.poke(false.B)
          }

          val semanticEnd = output.size == logicalBits - 1
          val ready = random.nextInt(3) != 0
          dut.io.logicalEnd.poke(semanticEnd.B)
          dut.io.out.ready.poke(ready.B)

          if (dut.io.out.valid.peek().litToBoolean) {
            val observed = (
              dut.io.out.bits.bit.peek().litToBoolean,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean)
            held.foreach(previous => assert(observed == previous))
            if (ready) {
              output += observed
              held = None
            } else {
              held = Some(observed)
            }
          } else {
            held = None
          }

          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          dut.clock.step()
          if (inputFire) inputIndex += 1
          assert(!dut.io.error.valid.peek().litToBoolean)
          cycles += 1
        }

        assert(cycles < 1000)
        assert(output.size == logicalBits)
        val expected = input.flatMap(byte =>
          (7 to 0 by -1).map(bit => ((byte >> bit) & 1) != 0))
          .take(logicalBits)
        assert(output.map(_._1).toVector == expected)
        assert(output.zipWithIndex.forall { case ((_, start, end), index) =>
          start == (index == 0) && end == (index == logicalBits - 1)
        })
        dut.io.info.bits.frameId.expect((100 + terminalIndex).U)
        dut.io.info.bits.bitCount.expect(logicalBits.U)
        dut.io.info.bits.byteCount.expect(2.U)
        dut.io.info.ready.poke(true.B)
        dut.clock.step()
        dut.io.info.ready.poke(false.B)
      }
    }
  }

  it should "reject bad padding, early termination, and physical exhaustion" in {
    def runMalformed(
        dut: SemanticTerminatedMsbByteToEntropyBit,
        bytes: Vector[(Int, Boolean, Boolean)],
        logicalEndAt: Option[Int],
        expectedBits: Int): Unit = {
      configure(dut, 7, bytes.size)
      var inputIndex = 0
      var emitted = 0
      var errorSeen = false
      var cycles = 0
      while (!errorSeen && cycles < 200) {
        if (inputIndex < bytes.size) {
          val (data, start, end) = bytes(inputIndex)
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke(data.U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke(start.B)
          dut.io.in.bits.frameEnd.poke(end.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.logicalEnd.poke(logicalEndAt.contains(emitted).B)
        dut.io.out.ready.poke(true.B)
        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        dut.clock.step()
        if (inputFire) inputIndex += 1
        if (outputFire) emitted += 1
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          errorSeen = true
        }
        cycles += 1
      }
      assert(errorSeen)
      assert(emitted == expectedBits)
    }

    test(new SemanticTerminatedMsbByteToEntropyBit(4, 16)) { dut =>
      initialize(dut)
      // Logical bit 10 is withheld because a low padding bit is nonzero.
      runMalformed(
        dut,
        Vector((0xA5, true, false), (0xA1, false, true)),
        Some(10),
        expectedBits = 10)
      // A semantic end in a non-final physical byte is also withheld.
      runMalformed(
        dut,
        Vector((0xE0, true, false), (0x00, false, true)),
        Some(2),
        expectedBits = 2)
      // Without semantic termination, all physical bits precede the fault.
      runMalformed(
        dut,
        Vector((0x5A, true, true)),
        None,
        expectedBits = 8)
    }
  }

  it should "reject malformed commands and byte markers then recover" in {
    test(new SemanticTerminatedMsbByteToEntropyBit(2, 16)) { dut =>
      initialize(dut)

      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.byteCount.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      configure(dut, 2, 1)
      dut.io.in.bits.data.poke(0x80.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      // A clean one-bit frame proves immediate post-error recovery.
      configure(dut, 3, 1)
      dut.io.in.bits.data.poke(0x80.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.logicalEnd.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.bit.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.info.valid.expect(true.B)
      dut.io.info.bits.frameId.expect(3.U)
      dut.io.info.bits.bitCount.expect(1.U)
      dut.io.info.bits.byteCount.expect(1.U)
    }
  }
}
