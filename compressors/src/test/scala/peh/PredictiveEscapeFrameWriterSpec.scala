/*
 * ReMoZ | peh | PredictiveEscapeFrameWriterSpec
 *
 * - Collect mapped atoms into one canonical reusable storage record.
 * - Reject invalid configuration and recover after an atom error.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

private[predictiveescapehuffman] object PredictiveEscapeFrameWriterSpecData {
  final case class Atom(code: Int, side: Option[Int])
}

/** Verifies PEH1 metadata adaptation, ordered storage, stalls, and recovery. */
class PredictiveEscapeFrameWriterSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  import PredictiveEscapeFrameWriterSpecData.Atom

  behavior of "PredictiveEscapeFrameWriter"

  private val atoms = Seq(
    Atom(0, Some(10)),
    Atom(64, None),
    Atom(65, None),
    Atom(63, None),
    Atom(0, Some(20))
  )

  private def initialize(dut: PredictiveEscapeFrameWriter): Unit = {
    dut.io.config.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def sendConfig(
      dut: PredictiveEscapeFrameWriter,
      count: Int,
      errorBound: Int,
      restart: Int,
      frameId: Int = 7
  ): Unit = {
    dut.io.config.valid.poke(true.B)
    dut.io.config.bits.frameId.poke(frameId.U)
    dut.io.config.bits.sampleCount.poke(count.U)
    dut.io.config.bits.errorBound.poke(errorBound.U)
    dut.io.config.bits.restartInterval.poke(restart.U)
    dut.io.config.ready.expect(true.B)
    dut.clock.step()
    dut.io.config.valid.poke(false.B)
  }

  private def sendAtom(
      dut: PredictiveEscapeFrameWriter,
      atom: Atom,
      index: Int,
      count: Int,
      noncanonicalSide: Boolean = false
  ): Unit = {
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.denseData.poke(atom.code.U)
    dut.io.in.bits.needsSide.poke(atom.side.nonEmpty.B)
    dut.io.in.bits.sideData.poke(
      (if (noncanonicalSide) 1 else atom.side.getOrElse(0)).U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index == count - 1).B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "collect mapped atoms into one canonical reusable storage record" in {
    test(new PredictiveEscapeFrameWriter(
      16, signedData = false, maxFrameSamples = 8
    )) { dut =>
      initialize(dut)

      // Stream data is never reserved before its frame command commits.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(0.U)
      dut.io.in.bits.needsSide.poke(true.B)
      dut.io.in.bits.sideData.poke(10.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      sendConfig(dut, atoms.size, errorBound = 2, restart = 4)
      atoms.zipWithIndex.foreach { case (atom, index) =>
        sendAtom(dut, atom, index, atoms.size)
        dut.io.error.valid.expect(false.B)
      }

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 50) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 50)
      for (_ <- 0 until 3) {
        dut.io.out.bits.frameId.expect(7.U)
        dut.io.out.bits.denseCount.expect(atoms.size.U)
        dut.io.out.bits.sideCount.expect(2.U)
        dut.io.out.bits.metadata.expect(
          ((BigInt(4) << 32) | BigInt(2)).U)
        for (index <- atoms.indices) {
          dut.io.out.bits.denseData(index).expect(atoms(index).code.U)
          dut.io.out.bits.denseNeedsSide(index).expect(
            atoms(index).side.nonEmpty.B)
        }
        dut.io.out.bits.denseData(6).expect(0.U)
        dut.io.out.bits.denseNeedsSide(6).expect(false.B)
        dut.io.out.bits.sideData(0).expect(10.U)
        dut.io.out.bits.sideData(1).expect(20.U)
        dut.io.out.bits.sideData(2).expect(0.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject invalid configuration and recover after an atom error" in {
    test(new PredictiveEscapeFrameWriter(
      16, signedData = false, maxFrameSamples = 8
    )) { dut =>
      initialize(dut)

      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(3.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(4.U)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.sampleCount.poke(9.U)
      dut.io.config.bits.restartInterval.poke(1.U)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      sendConfig(dut, 1, errorBound = 1, restart = 1, frameId = 2)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.denseData.poke(64.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      // One cycle performs the local child reset; the next accepts a new frame.
      dut.io.config.ready.expect(false.B)
      dut.clock.step()
      dut.io.config.ready.expect(true.B)
      sendConfig(dut, 1, errorBound = 1, restart = 1, frameId = 3)
      sendAtom(dut, Atom(0, Some(55)), index = 0, count = 1)
      dut.io.out.ready.poke(true.B)
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.out.bits.frameId.expect(3.U)
      dut.io.out.bits.sideData(0).expect(55.U)
    }
  }
}
