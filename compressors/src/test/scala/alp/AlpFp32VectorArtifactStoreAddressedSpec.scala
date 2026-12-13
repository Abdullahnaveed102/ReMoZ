/*
 * ReMoZ | alp | AlpFp32VectorArtifactStoreAddressedSpec
 *
 * - Commit atomically, replay exact records, and require tagged release.
 */

package modularhwcomp.families.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorArtifactStoreAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32VectorArtifactStoreAddressed"

  private def configure(
      dut: AlpFp32VectorArtifactStoreAddressed,
      frameId: Int,
      vectorIndex: Int,
      factor: Int = 7,
      exponent: Int = 8
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.vectorIndex.poke(vectorIndex.U)
    dut.io.cfg.bits.selection.schemeRd.poke(false.B)
    dut.io.cfg.bits.selection.factor.poke(factor.U)
    dut.io.cfg.bits.selection.exponent.poke(exponent.U)
    dut.io.cfg.bits.selection.rightBitWidth.poke(0.U)
    dut.io.cfg.bits.selection.leftBitWidth.poke(0.U)
    dut.io.cfg.bits.selection.dictionarySize.poke(0.U)
    dut.io.cfg.bits.selection.sampledValues.poke(32.U)
    dut.io.cfg.bits.selection.isValid.poke(true.B)
    for (index <- 0 until 8) {
      dut.io.cfg.bits.selection.dictionary(index).poke(0.U)
    }
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendRecord(
      dut: AlpFp32VectorArtifactStoreAddressed,
      position: Int,
      encoded: Long,
      exception: Boolean
  ): Unit = {
    dut.io.in.bits.schemeRd.poke(false.B)
    dut.io.in.bits.encodedBits.poke(
      (if (exception) 0L else encoded).U)
    dut.io.in.bits.rightBits.poke(0.U)
    dut.io.in.bits.dictionaryIndex.poke(0.U)
    dut.io.in.bits.needsSide.poke(exception.B)
    dut.io.in.bits.sideBits.poke(
      (if (exception) 0x7fc00000L + position else 0L).U)
    dut.io.in.bits.frameStart.poke((position == 0).B)
    dut.io.in.bits.frameEnd.poke((position == 1023).B)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def readPosition(
      dut: AlpFp32VectorArtifactStoreAddressed,
      frameId: Int,
      vectorIndex: Int,
      position: Int
  )(check: => Unit): Unit = {
    dut.io.read.bits.frameId.poke(frameId.U)
    dut.io.read.bits.vectorIndex.poke(vectorIndex.U)
    dut.io.read.bits.position.poke(position.U)
    dut.io.read.valid.poke(true.B)
    dut.io.read.ready.expect(true.B)
    dut.clock.step()
    dut.io.read.valid.poke(false.B)
    var waited = 0
    while (!dut.io.readOut.valid.peek().litToBoolean) {
      dut.clock.step()
      waited += 1
      assert(waited < 8)
    }
    check
    val held = Vector(
      dut.io.readOut.bits.position.peek().litValue,
      dut.io.readOut.bits.value.schemeRd.peek().litValue,
      dut.io.readOut.bits.value.encodedBits.peek().litValue,
      dut.io.readOut.bits.value.rightBits.peek().litValue,
      dut.io.readOut.bits.value.dictionaryIndex.peek().litValue,
      dut.io.readOut.bits.value.needsSide.peek().litValue,
      dut.io.readOut.bits.value.sideBits.peek().litValue,
      dut.io.readOut.bits.value.frameStart.peek().litValue,
      dut.io.readOut.bits.value.frameEnd.peek().litValue,
      dut.io.readOut.bits.value.isValid.peek().litValue)
    dut.clock.step(3)
    Vector(
      dut.io.readOut.bits.position.peek().litValue,
      dut.io.readOut.bits.value.schemeRd.peek().litValue,
      dut.io.readOut.bits.value.encodedBits.peek().litValue,
      dut.io.readOut.bits.value.rightBits.peek().litValue,
      dut.io.readOut.bits.value.dictionaryIndex.peek().litValue,
      dut.io.readOut.bits.value.needsSide.peek().litValue,
      dut.io.readOut.bits.value.sideBits.peek().litValue,
      dut.io.readOut.bits.value.frameStart.peek().litValue,
      dut.io.readOut.bits.value.frameEnd.peek().litValue,
      dut.io.readOut.bits.value.isValid.peek().litValue) shouldBe held
    dut.io.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.readOut.ready.poke(false.B)
  }

  it should "commit atomically, replay exact records, and require tagged release" in {
    test(new AlpFp32VectorArtifactStoreAddressed)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.read.valid.poke(false.B)
      dut.io.readOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)
      dut.clock.step()

      configure(dut, frameId = 19, vectorIndex = 3)
      var exceptions = 0
      for (position <- 0 until 1024) {
        val exception = position % 257 == 0
        if (exception) exceptions += 1
        val signed = position % 101 - 50
        sendRecord(
          dut,
          position,
          signed.toLong & 0xffffffffL,
          exception)
      }

      var waited = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean) {
        dut.clock.step()
        waited += 1
        assert(waited < 10)
      }
      dut.io.descriptor.bits.frameId.expect(19.U)
      dut.io.descriptor.bits.vectorIndex.expect(3.U)
      dut.io.descriptor.bits.artifactAvailable.expect(true.B)
      dut.io.descriptor.bits.metadata.baseBits.expect(
        ((-50L) & 0xffffffffL).U)
      dut.io.descriptor.bits.metadata.bitWidth.expect(7.U)
      dut.io.descriptor.bits.metadata.exceptionCount.expect(exceptions.U)
      dut.clock.step(3)
      dut.io.descriptor.bits.metadata.exceptionCount.expect(exceptions.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      readPosition(dut, 19, 3, 0) {
        dut.io.readOut.bits.position.expect(0.U)
        dut.io.readOut.bits.value.needsSide.expect(true.B)
        dut.io.readOut.bits.value.sideBits.expect(0x7fc00000L.U)
        dut.io.readOut.bits.value.frameStart.expect(true.B)
      }
      readPosition(dut, 19, 3, 511) {
        dut.io.readOut.bits.position.expect(511.U)
        dut.io.readOut.bits.value.needsSide.expect(false.B)
        dut.io.readOut.bits.value.encodedBits.expect(
          ((511 % 101 - 50).toLong & 0xffffffffL).U)
      }
      readPosition(dut, 19, 3, 1023) {
        dut.io.readOut.bits.position.expect(1023.U)
        dut.io.readOut.bits.value.frameEnd.expect(true.B)
      }

      // A wrong identity is accepted as a terminal command but cannot expose
      // memory or destroy the live artifact.
      dut.io.read.bits.frameId.poke(20.U)
      dut.io.read.bits.vectorIndex.poke(3.U)
      dut.io.read.bits.position.poke(0.U)
      dut.io.read.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.readOut.valid.expect(false.B)
      dut.clock.step()

      dut.io.release.bits.frameId.poke(19.U)
      dut.io.release.bits.vectorIndex.poke(4.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.busy.expect(true.B)
      dut.clock.step()

      dut.io.release.bits.frameId.poke(19.U)
      dut.io.release.bits.vectorIndex.poke(3.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.busy.expect(false.B)

      // Malformed selection publishes one non-owning descriptor and recovers.
      configure(
        dut,
        frameId = 21,
        vectorIndex = 0,
        factor = 1,
        exponent = 0)
      waited = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean) {
        dut.clock.step()
        waited += 1
        assert(waited < 10)
      }
      dut.io.descriptor.bits.artifactAvailable.expect(false.B)
      dut.io.descriptor.bits.metadata.isValid.expect(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
