/*
 * ReMoZ | sz3 | Sz3ExternalZstdCosimSpec
 *
 * - Cross-decode exact C-reference files and recover after corrupted Zstd.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.Sz3NativeReference
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Cross-validates the complete SZ3 tops against real libzstd and both local
  * C references. This test intentionally exercises the pluggable host-service
  * seam; the selected production tops instead instantiate the pinned AMD
  * hardware Zstd encoder/decoder behind the same reciprocal byte contracts.
  */
class Sz3ExternalZstdCosimSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete SZ3 codec with a concrete Zstd service"

  private val MaxSamples = 32
  private val MaxCodeEntries = 4
  private val MaxCodeBits = 3
  private val MaxEntropyBytes = 16
  private val MaxStagedBytes = 512
  private val MaxCompressedBytes = 512
  private val AbsoluteErrorBound = 1

  // The first value is deliberately unpredictable. Its influence at the
  // coarsest interpolation level also creates a nontrivial three-leaf tree.
  private val SourceValues =
    Seq(100000) ++ Seq.fill(MaxSamples - 1)(0)

  private case class ForwardResult(
      staged: Seq[Int],
      compressed: Seq[Int],
      file: Seq[Int]
  )

  private case class InverseResult(
      status: StreamStatus.Type,
      compressed: Seq[Int],
      values: Seq[Int]
  )

  private def unsigned(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def readU64LittleEndian(bytes: Seq[Int]): Int = {
    require(bytes.size == 8)
    val value = bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (sum, (byte, index)) =>
        sum | (BigInt(byte & 0xff) << (8 * index))
    }
    require(value.isValidInt, s"test payload length is too large: $value")
    value.toInt
  }

  private def payloadOf(file: Seq[Int]): Seq[Int] = {
    require(file.size >= 24)
    val payloadBytes = readU64LittleEndian(file.slice(8, 16))
    require(16 + payloadBytes < file.size)
    file.slice(16, 16 + payloadBytes)
  }

  private def writeU64LittleEndian(value: Int): Seq[Int] =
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
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def runForward(
      dut: Sz3SampleToExternalFileCompressor,
      frameId: Int
  ): ForwardResult = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(SourceValues.size.U)
    dut.io.cfg.bits.absErrorBound.poke(AbsoluteErrorBound.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var sourceIndex = 0
    var requestSeen = false
    var requestedStagedBytes = 0
    var stagedComplete = false
    var cycles = 0
    val staged = ArrayBuffer.empty[Int]
    while ((!stagedComplete || !requestSeen) && cycles < 30000) {
      val offer = sourceIndex < SourceValues.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(
          unsigned(SourceValues(sourceIndex)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sourceIndex == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sourceIndex == SourceValues.size - 1).B)
      }
      val sourceFire =
        offer && dut.io.in.ready.peek().litToBoolean

      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        dut.io.zstdRequest.bits.frameId.expect(frameId.U)
        dut.io.zstdRequest.bits.sampleCount
          .expect(SourceValues.size.U)
        requestedStagedBytes =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
        requestSeen = true
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        staged += dut.io.zstdInput.bits.data.peek().litValue.toInt
        stagedComplete =
          dut.io.zstdInput.bits.frameEnd.peek().litToBoolean
      }
      dut.io.zstdAbort.valid.expect(false.B)
      dut.io.result.valid.expect(false.B)
      dut.clock.step()
      if (sourceFire) sourceIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 30000)
    assert(sourceIndex == SourceValues.size)
    assert(staged.size == requestedStagedBytes)

    val wrapped = Sz3NativeReference.zstdCompress(staged.toSeq)
    assert(readU64LittleEndian(wrapped.take(8)) == staged.size)
    val compressed = wrapped.drop(8)
    assert(compressed.size <= MaxCompressedBytes)
    dut.io.zstdResponse.bits.descriptor.frameId.poke(frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount
      .poke(staged.size.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(compressed.size.U)
    dut.io.zstdResponse.bits.status.poke(StreamStatus.Success)
    dut.io.zstdResponse.valid.poke(true.B)
    while (!dut.io.zstdResponse.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    var compressedIndex = 0
    var resultSeen = false
    cycles = 0
    val file = ArrayBuffer.empty[Int]
    while (!resultSeen && cycles < 10000) {
      val offer = compressedIndex < compressed.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) {
        driveByte(dut.io.zstdOutput.bits, compressed, compressedIndex)
      }
      val compressedFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        file += dut.io.out.bits.data.peek().litValue.toInt
      }
      dut.io.zstdAbort.valid.expect(false.B)
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(SourceValues.size.U)
        dut.io.result.bits.outputBytes(0).expect(file.size.U)
        resultSeen = true
      }
      dut.clock.step()
      if (compressedFire) compressedIndex += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 10000)
    assert(compressedIndex == compressed.size)
    assert(resultSeen)
    ForwardResult(staged.toSeq, compressed, file.toSeq)
  }

  private def initializeInverse(
      dut: Sz3ExternalFileToSampleDecompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.zstdRequest.ready.poke(true.B)
    dut.io.zstdInput.ready.poke(true.B)
    dut.io.zstdResponse.valid.poke(false.B)
    dut.io.zstdOutput.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def runInverse(
      dut: Sz3ExternalFileToSampleDecompressor,
      frameId: Int,
      file: Seq[Int],
      backendStatus: StreamStatus.Type
  ): InverseResult = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.fileByteCount.poke(file.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var fileIndex = 0
    var requestSeen = false
    var requestedStagedBytes = 0
    var requestedCompressedBytes = 0
    var cycles = 0
    val compressed = ArrayBuffer.empty[Int]
    while ((fileIndex < file.size || !requestSeen ||
        compressed.size < requestedCompressedBytes) &&
        cycles < 10000) {
      val offer = fileIndex < file.size
      dut.io.in.valid.poke(offer.B)
      if (offer) driveByte(dut.io.in.bits, file, fileIndex)
      val fileFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (dut.io.zstdRequest.valid.peek().litToBoolean) {
        dut.io.zstdRequest.bits.frameId.expect(frameId.U)
        requestedStagedBytes =
          dut.io.zstdRequest.bits.stagedByteCount.peek().litValue.toInt
        requestedCompressedBytes =
          dut.io.zstdRequest.bits.compressedByteCount.peek().litValue.toInt
        requestSeen = true
      }
      if (dut.io.zstdInput.valid.peek().litToBoolean) {
        compressed += dut.io.zstdInput.bits.data.peek().litValue.toInt
      }
      dut.io.zstdAbort.valid.expect(false.B)
      dut.clock.step()
      if (fileFire) fileIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 10000)
    assert(fileIndex == file.size)
    assert(requestSeen)
    assert(compressed.size == requestedCompressedBytes)

    dut.io.zstdResponse.bits.descriptor.frameId.poke(frameId.U)
    dut.io.zstdResponse.bits.descriptor.stagedByteCount
      .poke(requestedStagedBytes.U)
    dut.io.zstdResponse.bits.descriptor.compressedByteCount
      .poke(requestedCompressedBytes.U)
    dut.io.zstdResponse.bits.status.poke(backendStatus)
    dut.io.zstdResponse.valid.poke(true.B)
    while (!dut.io.zstdResponse.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.zstdResponse.valid.poke(false.B)

    val staged =
      if (backendStatus == StreamStatus.Success) {
        val wrapped =
          writeU64LittleEndian(requestedStagedBytes) ++ compressed
        val decoded = Sz3NativeReference.zstdDecompress(wrapped)
        assert(decoded.size == requestedStagedBytes)
        decoded
      } else {
        Seq.empty
      }

    var stagedIndex = 0
    var resultSeen = false
    cycles = 0
    val values = ArrayBuffer.empty[Int]
    while (!resultSeen && cycles < 20000) {
      val offer = stagedIndex < staged.size
      dut.io.zstdOutput.valid.poke(offer.B)
      if (offer) driveByte(dut.io.zstdOutput.bits, staged, stagedIndex)
      val stagedFire =
        offer && dut.io.zstdOutput.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean) {
        values += dut.io.out.bits.samples(0).peek().litValue.toInt
      }
      dut.io.zstdAbort.valid.expect(false.B)
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(backendStatus)
        dut.io.result.bits.inputItems.expect(file.size.U)
        dut.io.result.bits.outputItems(0).expect(values.size.U)
        resultSeen = true
      }
      dut.clock.step()
      if (stagedFire) stagedIndex += 1
      cycles += 1
    }
    dut.io.zstdOutput.valid.poke(false.B)
    assert(cycles < 20000)
    assert(resultSeen)
    assert(stagedIndex == staged.size)
    InverseResult(backendStatus, compressed.toSeq, values.toSeq)
  }

  private def assertWithinBound(
      expected: Seq[Int],
      actual: Seq[Int]
  ): Unit = {
    assert(actual.size == expected.size)
    expected.zip(actual).foreach {
      case (source, decoded) =>
        val error =
          math.abs(source.toLong - decoded.toLong)
        assert(
          error <= AbsoluteErrorBound,
          s"source=$source decoded=$decoded error=$error")
    }
  }

  it should "cross-decode exact C-reference files and recover after corrupted Zstd" in {
    val simplifiedFile = Sz3NativeReference.simplifiedCompress(
      SourceValues, AbsoluteErrorBound)
    val referencePayload = payloadOf(simplifiedFile)
    val referenceStaged =
      Sz3NativeReference.zstdDecompress(referencePayload)
    val simplifiedDecoded =
      Sz3NativeReference.simplifiedDecompress(simplifiedFile)
    val originalDecoded = Sz3NativeReference.originalDecompress(
      simplifiedFile, SourceValues.size, AbsoluteErrorBound)
    assert(originalDecoded == simplifiedDecoded)
    assertWithinBound(SourceValues, originalDecoded)

    var hardwareForward: ForwardResult = null
    test(new Sz3SampleToExternalFileCompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxStagedBytes,
      MaxCompressedBytes
    )) { dut =>
      initializeForward(dut)
      hardwareForward = runForward(dut, frameId = 90)
    }
    assert(hardwareForward.staged == referenceStaged)
    assert(hardwareForward.compressed == referencePayload.drop(8))
    assert(hardwareForward.file == simplifiedFile)
    assert(
      Sz3NativeReference.simplifiedDecompress(hardwareForward.file) ==
        simplifiedDecoded)
    assert(
      Sz3NativeReference.originalDecompress(
        hardwareForward.file,
        SourceValues.size,
        AbsoluteErrorBound
      ) == originalDecoded)

    // Damage the Zstd frame magic, leaving every SZ3 outer length unchanged.
    val zstdMagicOffset = 16 + 8
    val corruptedFile = simplifiedFile.updated(
      zstdMagicOffset,
      simplifiedFile(zstdMagicOffset) ^ 0x01
    )
    intercept[IllegalStateException] {
      Sz3NativeReference.zstdDecompress(payloadOf(corruptedFile))
    }

    test(new Sz3ExternalFileToSampleDecompressor(
      MaxSamples,
      MaxCodeEntries,
      MaxCodeBits,
      MaxEntropyBytes,
      MaxStagedBytes,
      MaxCompressedBytes
    )) { dut =>
      initializeInverse(dut)

      val originalResult = runInverse(
        dut,
        frameId = 91,
        simplifiedFile,
        StreamStatus.Success
      )
      assert(originalResult.compressed == referencePayload.drop(8))
      assert(originalResult.values == originalDecoded)

      val rejected = runInverse(
        dut,
        frameId = 92,
        corruptedFile,
        StreamStatus.MalformedStream
      )
      assert(rejected.compressed == payloadOf(corruptedFile).drop(8))
      assert(rejected.values.isEmpty)

      val recovered = runInverse(
        dut,
        frameId = 93,
        hardwareForward.file,
        StreamStatus.Success
      )
      assert(recovered.values == originalDecoded)
    }
  }
}
