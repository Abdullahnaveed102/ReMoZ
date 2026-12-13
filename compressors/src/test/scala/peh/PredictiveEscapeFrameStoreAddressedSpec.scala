/*
 * ReMoZ | peh | PredictiveEscapeFrameStoreAddressedSpec
 *
 * - Preserve PEH1 metadata and mapped atoms without a wide record.
 * - Retain the writer configuration and canonical-atom recovery rules.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

private[predictiveescapehuffman] object
    PredictiveEscapeFrameStoreAddressedSpecData {
  final case class Atom(code: Int, side: Option[Int])
}

/** Locks PEH1 metadata/splitter semantics across the new addressed boundary. */
class PredictiveEscapeFrameStoreAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  import PredictiveEscapeFrameStoreAddressedSpecData.Atom

  behavior of "PredictiveEscapeFrameStoreAddressed"

  private val atoms = Seq(
    Atom(0, Some(10)),
    Atom(64, None),
    Atom(65, None),
    Atom(63, None),
    Atom(0, Some(20))
  )

  private def initialize(dut: PredictiveEscapeFrameStoreAddressed): Unit = {
    dut.io.config.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.denseRead.valid.poke(false.B)
    dut.io.denseOut.ready.poke(false.B)
    dut.io.sideRead.valid.poke(false.B)
    dut.io.sideOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def sendConfig(
      dut: PredictiveEscapeFrameStoreAddressed,
      count: Int,
      errorBound: Int,
      restart: Int,
      frameId: Int
  ): Unit = {
    dut.io.config.bits.frameId.poke(frameId.U)
    dut.io.config.bits.sampleCount.poke(count.U)
    dut.io.config.bits.errorBound.poke(errorBound.U)
    dut.io.config.bits.restartInterval.poke(restart.U)
    dut.io.config.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.config.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.config.valid.poke(false.B)
  }

  private def sendAtom(
      dut: PredictiveEscapeFrameStoreAddressed,
      atom: Atom,
      index: Int,
      count: Int,
      noncanonicalSide: Boolean = false
  ): Unit = {
    dut.io.in.bits.denseData.poke(atom.code.U)
    dut.io.in.bits.needsSide.poke(atom.side.nonEmpty.B)
    dut.io.in.bits.sideData.poke(
      (if (noncanonicalSide) 1 else atom.side.getOrElse(0)).U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index == count - 1).B)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 50) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 50)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def readDense(
      dut: PredictiveEscapeFrameStoreAddressed,
      address: Int,
      atom: Atom,
      count: Int
  ): Unit = {
    dut.io.denseRead.bits.poke(address.U)
    dut.io.denseRead.valid.poke(true.B)
    while (!dut.io.denseRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.denseRead.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.denseOut.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20)
    dut.io.denseOut.bits.data.expect(atom.code.U)
    dut.io.denseOut.bits.needsSide.expect(atom.side.nonEmpty.B)
    dut.io.denseOut.bits.frameStart.expect((address == 0).B)
    dut.io.denseOut.bits.frameEnd.expect((address == count - 1).B)
    dut.clock.step(2)
    dut.io.denseOut.bits.data.expect(atom.code.U)
    dut.io.denseOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.denseOut.ready.poke(false.B)
  }

  private def readSide(
      dut: PredictiveEscapeFrameStoreAddressed,
      address: Int,
      value: Int
  ): Unit = {
    dut.io.sideRead.bits.poke(address.U)
    dut.io.sideRead.valid.poke(true.B)
    while (!dut.io.sideRead.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.sideRead.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.sideOut.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20)
    dut.io.sideOut.bits.data.expect(value.U)
    dut.io.sideOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.sideOut.ready.poke(false.B)
  }

  it should "preserve PEH1 metadata and mapped atoms without a wide record" in {
    test(new PredictiveEscapeFrameStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      sendConfig(
        dut,
        count = atoms.size,
        errorBound = 2,
        restart = 4,
        frameId = 7
      )
      atoms.zipWithIndex.foreach { case (atom, index) =>
        sendAtom(dut, atom, index, atoms.size)
        dut.io.error.valid.expect(false.B)
      }

      var cycles = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 50) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 50)
      dut.io.descriptor.bits.frameId.expect(7.U)
      dut.io.descriptor.bits.denseCount.expect(atoms.size.U)
      dut.io.descriptor.bits.sideCount.expect(2.U)
      dut.io.descriptor.bits.metadata.expect(
        ((BigInt(4) << 32) | BigInt(2)).U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      // Reread out of order to prove storage ownership is not one-shot replay.
      for (address <- Seq(4, 0, 3, 1, 2, 0)) {
        readDense(dut, address, atoms(address), atoms.size)
      }
      readSide(dut, 1, 20)
      readSide(dut, 0, 10)

      dut.io.release.bits.poke(7.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.config.ready.expect(true.B)
    }
  }

  it should "retain the writer configuration and canonical-atom recovery rules" in {
    test(new PredictiveEscapeFrameStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      dut.io.config.bits.frameId.poke(1.U)
      dut.io.config.bits.sampleCount.poke(3.U)
      dut.io.config.bits.errorBound.poke(1.U)
      dut.io.config.bits.restartInterval.poke(4.U)
      dut.io.config.valid.poke(true.B)
      dut.io.config.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      sendConfig(dut, count = 1, errorBound = 1, restart = 1, frameId = 2)
      // The splitter detects the nonzero side field on a dense-only atom.
      dut.io.in.bits.denseData.poke(64.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.valid.expect(false.B)
      dut.io.config.ready.expect(false.B)
      dut.clock.step()
      dut.io.config.ready.expect(true.B)

      sendConfig(dut, count = 1, errorBound = 1, restart = 1, frameId = 3)
      sendAtom(dut, Atom(0, Some(55)), index = 0, count = 1)
      var cycles = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)
      dut.io.descriptor.bits.frameId.expect(3.U)
      dut.io.descriptor.bits.sideCount.expect(1.U)
    }
  }
}
