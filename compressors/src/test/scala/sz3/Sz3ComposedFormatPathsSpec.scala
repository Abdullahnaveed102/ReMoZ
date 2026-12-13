/*
 * ReMoZ | sz3 | Sz3ComposedFormatPathsSpec
 *
 * - Compose exact tree serialization with staged assembly and parsing.
 * - Compose the opaque Zstd wrapper, file envelope, and saved config.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** End-to-end format-boundary tests with Zstd kept deliberately opaque. */
class Sz3ComposedFormatPathsSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the composed SZ3 format paths"

  private val alpha = BigInt("3ff0000000000000", 16)
  private val beta = BigInt("4000000000000000", 16)
  private val errorBound = BigInt("3f50624dd2f1a9fc", 16)
  private val unpredictable = Seq(0x78, 0x56, 0x34, 0x12)
  private val entropy = Seq(0xb2, 0xc0)
  private val treeBytes =
    le(32768, 4) ++ Seq(0, 0, 0, 1) ++
      Seq(0, 0, 128, 0) ++ Seq(0) ++
      Seq(0) ++ Seq(0) ++ le(0, 4) ++ Seq(1)
  private val staged =
    le(2, 8) ++ le(4, 4) ++ le(0, 4) ++ le(0, 4) ++
      le(8, 8) ++ le(alpha, 8) ++ le(beta, 8) ++ Seq(2) ++
      le(errorBound, 8) ++ le(32768, 4) ++ le(1, 8) ++
      unpredictable ++ treeBytes ++ le(2, 8) ++
      le(entropy.size, 8) ++ entropy

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def driveByte(bits: ByteBeat, data: Seq[Int], index: Int): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  private def pokeStagedDescriptor(
      descriptor: Sz3StagedPayloadDescriptor,
      frameId: Int
  ): Unit = {
    descriptor.frameId.poke(frameId.U)
    descriptor.sampleCount.poke(2.U)
    descriptor.blockSize.poke(4.U)
    descriptor.interpolationId.poke(0.U)
    descriptor.traversalDirection.poke(0.U)
    descriptor.anchorStride.poke(8.U)
    descriptor.ebAlphaBits.poke(alpha.U)
    descriptor.ebBetaBits.poke(beta.U)
    descriptor.errorBoundBits.poke(errorBound.U)
    descriptor.quantizerRadius.poke(32768.U)
    descriptor.unpredictableCount.poke(1.U)
    descriptor.treeByteCount.poke(treeBytes.size.U)
    descriptor.entropyByteCount.poke(entropy.size.U)
  }

  private def pokeTree(
      tree: Sz3HuffmanTreeMetadata,
      frameId: Int
  ): Unit = {
    tree.frameId.poke(frameId.U)
    tree.symbolCount.poke(2.U)
    tree.symbolOffset.poke(32768.U)
    tree.nodeCount.poke(1.U)
    tree.halfStateNum.poke(32768.U)
    for (index <- tree.left.indices) {
      tree.left(index).poke(0.U)
      tree.right(index).poke(0.U)
      tree.values(index).poke(0.U)
      tree.terminal(index).poke((index == 0).B)
    }
  }

  private def pokeSavedConfig(
      config: Sz3SavedConfig1D,
      frameId: Int
  ): Unit = {
    config.frameId.poke(frameId.U)
    config.sampleCount.poke(2.U)
    config.compressionAlgorithm.poke(2.U)
    config.errorBoundMode.poke(0.U)
    config.absoluteErrorBoundBits.poke(errorBound.U)
    config.lorenzo.poke(true.B)
    config.lorenzo2.poke(false.B)
    config.regression.poke(true.B)
    config.regression2.poke(false.B)
    config.openmp.poke(false.B)
    config.dataType.poke(0.U)
    config.quantbinCount.poke(65536.U)
    config.blockSize.poke(128.U)
    config.predictionDimension.poke(1.U)
  }

  it should "compose exact tree serialization with staged assembly and parsing" in {
    test(new Sz3PreZstdPayloadWriter(8, 4, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      pokeStagedDescriptor(dut.io.cfg.bits, 21)
      pokeTree(dut.io.tree.bits, 21)
      dut.io.cfg.valid.poke(true.B)
      dut.io.tree.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.tree.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)

      var unpredIndex = 0
      var entropyIndex = 0
      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < staged.size && cycles < 1000) {
        dut.io.unpredictable.valid.poke(
          (unpredIndex < unpredictable.size).B
        )
        driveByte(dut.io.unpredictable.bits,
          unpredictable, unpredIndex)
        dut.io.entropy.valid.poke((entropyIndex < entropy.size).B)
        driveByte(dut.io.entropy.bits, entropy, entropyIndex)
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        val unpredFire =
          unpredIndex < unpredictable.size &&
            dut.io.unpredictable.ready.peek().litToBoolean
        val entropyFire =
          entropyIndex < entropy.size &&
            dut.io.entropy.ready.peek().litToBoolean
        dut.clock.step()
        if (unpredFire) unpredIndex += 1
        if (entropyFire) entropyIndex += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.toSeq == staged)
    }

    // Exercise the optional queue here; lower-level reader tests retain direct
    // handoff coverage, so both architectures are checked against exact bytes.
    test(new Sz3PreZstdPayloadReader(
      8,
      4,
      64,
      256,
      useRegisteredTreeByteHandoff = true,
      useSynchronousPayloadStorage = true,
      useIncrementalTreeValidation = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.entropy.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(21.U)
      dut.io.cfg.bits.stagedByteCount.poke(staged.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      while (send < staged.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, staged, send)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      var sawDescriptor = false
      var sawTree = false
      val unpredObserved = ArrayBuffer.empty[Int]
      val entropyObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawDescriptor || !sawTree ||
          unpredObserved.size < unpredictable.size ||
          entropyObserved.size < entropy.size) && cycles < 1000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.descriptor.bits.frameId.expect(21.U)
          dut.io.descriptor.bits.treeByteCount.expect(treeBytes.size.U)
          sawDescriptor = true
        }
        if (dut.io.unpredictable.valid.peek().litToBoolean) {
          unpredObserved +=
            dut.io.unpredictable.bits.data.peek().litValue.toInt
        }
        if (dut.io.tree.valid.peek().litToBoolean) {
          dut.io.tree.bits.frameId.expect(21.U)
          dut.io.tree.bits.nodeCount.expect(1.U)
          dut.io.tree.bits.terminal(0).expect(true.B)
          sawTree = true
        }
        if (dut.io.entropy.valid.peek().litToBoolean) {
          entropyObserved +=
            dut.io.entropy.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      assert(sawDescriptor && sawTree)
      assert(unpredObserved.toSeq == unpredictable)
      assert(entropyObserved.toSeq == entropy)
    }
  }

  it should "compose the opaque Zstd wrapper, file envelope, and saved config" in {
    val compressed = Seq(0x28, 0xb5, 0x2f, 0xfd)
    val savedConfig =
      Seq(33, 1, 2, 2) ++ le(2, 8) ++
        Seq(2, 0) ++ le(errorBound, 8) ++
        Seq(0xa0, 0) ++ le(65536, 4) ++ le(128, 4) ++ Seq(1)
    val payload = le(staged.size, 8) ++ compressed
    val file =
      le(Sz3LocalContainerConstants.Magic, 4) ++
        le(Sz3LocalContainerConstants.Version, 4) ++
        le(payload.size, 8) ++ payload ++ savedConfig

    test(new Sz3ExternalFileWriter(1024, 512, 64)) { dut =>
      dut.io.zstd.valid.poke(false.B)
      dut.io.savedConfig.valid.poke(false.B)
      dut.io.compressed.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      dut.io.zstd.bits.frameId.poke(31.U)
      dut.io.zstd.bits.stagedByteCount.poke(staged.size.U)
      dut.io.zstd.bits.compressedByteCount.poke(compressed.size.U)
      pokeSavedConfig(dut.io.savedConfig.bits, 31)
      dut.io.zstd.valid.poke(true.B)
      dut.io.savedConfig.valid.poke(true.B)
      dut.io.zstd.ready.expect(true.B)
      dut.io.savedConfig.ready.expect(true.B)
      dut.clock.step()
      dut.io.zstd.valid.poke(false.B)
      dut.io.savedConfig.valid.poke(false.B)

      var send = 0
      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < file.size && cycles < 1000) {
        dut.io.compressed.valid.poke((send < compressed.size).B)
        driveByte(dut.io.compressed.bits, compressed, send)
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        val fire =
          send < compressed.size &&
            dut.io.compressed.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.toSeq == file)
    }

    test(new Sz3ExternalFileReader(1024, 512, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.zstd.ready.poke(true.B)
      dut.io.compressed.ready.poke(true.B)
      dut.io.savedConfig.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(31.U)
      dut.io.cfg.bits.fileByteCount.poke(file.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      var sawZstd = false
      var sawConfig = false
      val compressedObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawZstd || !sawConfig ||
          compressedObserved.size < compressed.size) && cycles < 1000) {
        dut.io.in.valid.poke((send < file.size).B)
        driveByte(dut.io.in.bits, file, send)
        dut.io.error.valid.expect(false.B)
        if (dut.io.zstd.valid.peek().litToBoolean) {
          dut.io.zstd.bits.frameId.expect(31.U)
          dut.io.zstd.bits.stagedByteCount.expect(staged.size.U)
          dut.io.zstd.bits.compressedByteCount.expect(compressed.size.U)
          sawZstd = true
        }
        if (dut.io.compressed.valid.peek().litToBoolean) {
          compressedObserved +=
            dut.io.compressed.bits.data.peek().litValue.toInt
        }
        if (dut.io.savedConfig.valid.peek().litToBoolean) {
          dut.io.savedConfig.bits.frameId.expect(31.U)
          dut.io.savedConfig.bits.sampleCount.expect(2.U)
          dut.io.savedConfig.bits.absoluteErrorBoundBits.expect(
            errorBound.U
          )
          sawConfig = true
        }
        val fire =
          send < file.size && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(sawZstd && sawConfig)
      assert(compressedObserved.toSeq == compressed)
    }
  }
}
