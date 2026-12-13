/*
 * ReMoZ | sz3 | Sz3NativeRawZstdCodecSpec
 *
 * - Compress through libzstd and reconstruct through the hardware inverse.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ByteBeat, StreamStatus}
import modularhwcomp.testutil.Sz3NativeReference
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Complete selected-profile check with no external Zstandard service. */
class Sz3NativeRawZstdCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete SZ3 codec with native raw-block Zstandard"

  private val MaxSamples = 32
  private val MaxCodeEntries = 4
  private val MaxCodeBits = 3
  private val MaxStagedBytes = 512
  private val ErrorBound = 1
  private val Values = Seq(100000) ++ Seq.fill(MaxSamples - 1)(0)

  private def unsigned(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def driveByte(beat: ByteBeat, bytes: Seq[Int], index: Int): Unit = {
    beat.data.poke(bytes.lift(index).getOrElse(0).U)
    beat.nBytes.poke(1.U)
    beat.frameStart.poke((index == 0).B)
    beat.frameEnd.poke((index == bytes.size - 1).B)
  }

  private def assertWithinBound(expected: Seq[Int], actual: Seq[Int]): Unit = {
    assert(actual.size == expected.size)
    expected.zip(actual).foreach { case (source, reconstructed) =>
      assert(math.abs(source.toLong - reconstructed.toLong) <= ErrorBound)
    }
  }

  it should "compress through libzstd and reconstruct through the hardware inverse" in {
    var file = Seq.empty[Int]
    test(new Sz3NativeRawZstdCompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes,
      useExplicitMemories = false
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(71.U)
      dut.io.cfg.bits.sampleCount.poke(Values.size.U)
      dut.io.cfg.bits.absErrorBound.poke(ErrorBound.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var sourceIndex = 0
      var resultSeen = false
      var cycles = 0
      while (!resultSeen && cycles < 100000) {
        val offer = sourceIndex < Values.size
        dut.io.in.valid.poke(offer.B)
        dut.io.in.bits.samples(0).poke(
          unsigned(Values.lift(sourceIndex).getOrElse(0)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sourceIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((sourceIndex == Values.size - 1).B)
        val inputFire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.frameId.expect(71.U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(Values.size.U)
          dut.io.result.bits.outputBytes(0).expect(observed.size.U)
          resultSeen = true
        }
        dut.clock.step()
        if (inputFire) sourceIndex += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(cycles < 100000 && resultSeen && sourceIndex == Values.size)
      file = observed.toSeq
    }

    val softwareDecoded = Sz3NativeReference.simplifiedDecompress(file)
    assertWithinBound(Values, softwareDecoded)

    test(new Sz3NativeRawZstdDecompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes,
      useExplicitMemories = false
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(72.U)
      dut.io.cfg.bits.fileByteCount.poke(file.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val reconstructed = ArrayBuffer.empty[Int]
      var fileIndex = 0
      var resultSeen = false
      var cycles = 0
      while (!resultSeen && cycles < 100000) {
        val offer = fileIndex < file.size
        dut.io.in.valid.poke(offer.B)
        driveByte(dut.io.in.bits, file, fileIndex)
        val inputFire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          reconstructed += dut.io.out.bits.samples(0).peek().litValue.toInt
        }
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.frameId.expect(72.U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(file.size.U)
          dut.io.result.bits.outputItems(0).expect(reconstructed.size.U)
          resultSeen = true
        }
        dut.clock.step()
        if (inputFire) fileIndex += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(cycles < 100000 && resultSeen && fileIndex == file.size)
      assertWithinBound(Values, reconstructed.toSeq)
      assert(reconstructed.toSeq == softwareDecoded)
    }
  }
}
