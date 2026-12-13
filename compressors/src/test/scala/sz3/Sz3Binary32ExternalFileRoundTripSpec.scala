/*
 * ReMoZ | sz3 | Sz3Binary32ExternalFileRoundTripSpec
 *
 * - Preserve exact FP32 metadata and reconstruct within a runtime bound.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import modularhwcomp.testutil.Sz3NativeReference
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Exercises the complete numeric FP32 SZ3 file boundary around a concrete
  * Zstd service. The test proves that binary32 arithmetic, exact bound metadata,
  * staged Huffman bytes, RFC 8878 payload exchange, the outer file envelope,
  * and reciprocal reconstruction remain one connected transaction.
  */
class Sz3Binary32ExternalFileRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete numeric FP32 SZ3 external-file profile"

  private val MaxSamples = 32
  private val MaxCodeEntries = 16
  private val MaxCodeBits = 16
  private val MaxEntropyBytes = 64
  private val MaxStagedBytes = 1024
  private val MaxCompressedBytes = 1088
  private val ErrorBound = 0.1f
  private val ErrorBoundBits =
    java.lang.Float.floatToRawIntBits(ErrorBound)

  private val SourceWords = Seq(
    0.0f, -0.0f, 1.0f, 1.04f, 1.09f, 1.5f, 2.0f, 2.07f,
    -2.0f, -1.96f, 12.0f, 12.08f, 1000.0f, Float.MinValue,
    Float.PositiveInfinity
  ).map(java.lang.Float.floatToRawIntBits) :+ 0x7fc01234

  private def unsigned(word: Int): BigInt =
    BigInt(word.toLong & 0xffffffffL)

  private def u64(bytes: Seq[Int]): Int = {
    require(bytes.size == 8)
    val value = bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (sum, (byte, index)) =>
        sum | (BigInt(byte & 0xff) << (8 * index))
    }
    require(value.isValidInt)
    value.toInt
  }

  private def little64(value: Int): Seq[Int] =
    (0 until 8).map(index =>
      ((BigInt(value) >> (8 * index)) & 0xff).toInt)

  private def driveByte(
      beat: ByteBeat,
      bytes: Seq[Int],
      index: Int
  ): Unit = {
    beat.data.poke(bytes.lift(index).getOrElse(0).U)
    beat.nBytes.poke(1.U)
    beat.frameStart.poke((index == 0).B)
    beat.frameEnd.poke((index == bytes.size - 1).B)
  }

  private def initializeForward(
      dut: Sz3SampleToExternalFileCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def compress(
      dut: Sz3SampleToExternalFileCompressor,
      frameId: Int
  ): Seq[Int] = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(SourceWords.size.U)
    dut.io.cfg.bits.absErrorBound.poke(unsigned(ErrorBoundBits).U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var sourceIndex = 0
    var requestedBytes = -1
    var stagedDone = false
    var cycles = 0
    val staged = ArrayBuffer.empty[Int]
    while ((!stagedDone || requestedBytes < 0) && cycles < 100000) {
      val offer = sourceIndex < SourceWords.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(unsigned(SourceWords(sourceIndex)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sourceIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((sourceIndex == SourceWords.size - 1).B)
      }
      val sourceFire = offer && dut.io.in.ready.peek().litToBoolean
      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        requestedBytes =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        staged += dut.io.zstdInput.bits.data.peek().litValue.toInt
        stagedDone = dut.io.zstdInput.bits.frameEnd.peek().litToBoolean
      }
      dut.clock.step()
      if (sourceFire) sourceIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 100000)
    assert(sourceIndex == SourceWords.size)
    assert(staged.size == requestedBytes)

    val wrapped = Sz3NativeReference.zstdCompress(staged.toSeq)
    assert(u64(wrapped.take(8)) == staged.size)
    val compressed = wrapped.drop(8)
    assert(compressed.size <= MaxCompressedBytes)

    dut.io.zstdResponse.bits.descriptor.frameId.poke(frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount.poke(staged.size.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(compressed.size.U)
    dut.io.zstdResponse.bits.status.poke(StreamStatus.Success)
    dut.io.zstdResponse.valid.poke(true.B)
    while (!dut.io.zstdResponse.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    var compressedIndex = 0
    var resultSeen = false
    cycles = 0
    val file = ArrayBuffer.empty[Int]
    while (!resultSeen && cycles < 100000) {
      val offer = compressedIndex < compressed.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) driveByte(dut.io.zstdOutput.bits, compressed, compressedIndex)
      val inputFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        file += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(SourceWords.size.U)
        dut.io.result.bits.outputBytes(0).expect(file.size.U)
        resultSeen = true
      }
      dut.clock.step()
      if (inputFire) compressedIndex += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 100000)
    assert(resultSeen)
    assert(compressedIndex == compressed.size)
    file.toSeq
  }

  private def initializeInverse(
      dut: Sz3ExternalFileToSampleDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decompress(
      dut: Sz3ExternalFileToSampleDecompressor,
      frameId: Int,
      file: Seq[Int]
  ): Seq[Int] = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.fileByteCount.poke(file.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var fileIndex = 0
    var stagedBytes = -1
    var compressedBytes = -1
    var cycles = 0
    val compressed = ArrayBuffer.empty[Int]
    while ((fileIndex < file.size || stagedBytes < 0 ||
        compressed.size < compressedBytes) && cycles < 100000) {
      val offer = fileIndex < file.size
      dut.io.in.valid.poke(offer.B)
      if (offer) driveByte(dut.io.in.bits, file, fileIndex)
      val fileFire = offer && dut.io.in.ready.peek().litToBoolean
      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        stagedBytes =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
        compressedBytes =
          dut.io.zstdRequest.bits.compressedByteCount.peek().litValue.toInt
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        compressed += dut.io.zstdInput.bits.data.peek().litValue.toInt
      }
      dut.clock.step()
      if (fileFire) fileIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 100000)
    assert(compressed.size == compressedBytes)

    dut.io.zstdResponse.bits.descriptor.frameId.poke(frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount.poke(stagedBytes.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(compressedBytes.U)
    dut.io.zstdResponse.bits.status.poke(StreamStatus.Success)
    dut.io.zstdResponse.valid.poke(true.B)
    while (!dut.io.zstdResponse.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    val staged = Sz3NativeReference.zstdDecompress(
      little64(stagedBytes) ++ compressed)
    assert(staged.size == stagedBytes)

    var stagedIndex = 0
    var resultSeen = false
    cycles = 0
    val output = ArrayBuffer.empty[Int]
    while (!resultSeen && cycles < 100000) {
      val offer = stagedIndex < staged.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) driveByte(dut.io.zstdOutput.bits, staged, stagedIndex)
      val stagedFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        output += dut.io.out.bits.samples(0).peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.outputItems(0).expect(SourceWords.size.U)
        resultSeen = true
      }
      dut.clock.step()
      if (stagedFire) stagedIndex += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 100000)
    assert(resultSeen)
    assert(stagedIndex == staged.size)
    output.toSeq
  }

  private def assertBounded(actual: Seq[Int]): Unit = {
    assert(actual.size == SourceWords.size)
    SourceWords.zip(actual).foreach { case (sourceWord, resultWord) =>
      val source = java.lang.Float.intBitsToFloat(sourceWord)
      val result = java.lang.Float.intBitsToFloat(resultWord)
      val specialOrZero =
        !java.lang.Float.isFinite(source) || source == 0.0f
      if (specialOrZero) {
        assert(resultWord == sourceWord,
          f"stored pattern changed: 0x$sourceWord%08x -> 0x$resultWord%08x")
      } else {
        val error = math.abs(source.toDouble - result.toDouble)
        assert(error <= ErrorBound.toDouble,
          s"source=$source result=$result error=$error")
      }
    }
  }

  it should "preserve exact FP32 metadata and reconstruct within a runtime bound" in {
    var file: Seq[Int] = Seq.empty
    test(new Sz3SampleToExternalFileCompressor(
      maxSamples = MaxSamples,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      maxStagedBytes = MaxStagedBytes,
      maxCompressedBytes = MaxCompressedBytes,
      useBinary32Arithmetic = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq(
        "--output-split", "0", "--output-split-cfuncs", "0"))
    )) { dut =>
      initializeForward(dut)
      file = compress(dut, frameId = 501)
    }
    assert(file.nonEmpty)

    var output: Seq[Int] = Seq.empty
    test(new Sz3ExternalFileToSampleDecompressor(
      maxSamples = MaxSamples,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      maxEntropyBytes = MaxEntropyBytes,
      maxStagedBytes = MaxStagedBytes,
      maxCompressedBytes = MaxCompressedBytes,
      useBinary32Arithmetic = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq(
        "--output-split", "0", "--output-split-cfuncs", "0"))
    )) { dut =>
      initializeInverse(dut)
      output = decompress(dut, frameId = 502, file)
    }
    assertBounded(output)
  }
}

