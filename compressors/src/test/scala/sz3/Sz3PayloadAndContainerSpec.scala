/*
 * ReMoZ | sz3 | Sz3PayloadAndContainerSpec
 *
 * - Assemble staged metadata and sections in local reference order.
 * - Round-trip the explicit external-Zstd wrapper boundary.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Golden-byte and inverse checks for staged, Zstd, and outer-file framing. */
class Sz3PayloadAndContainerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SZ3 payload and external container boundaries"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  it should "assemble staged metadata and sections in local reference order" in {
    test(new Sz3StagedPayloadAssembler(8, 64, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.tree.valid.poke(false.B)
      dut.io.entropy.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      val alpha = BigInt("3ff0000000000000", 16)
      val beta = BigInt("4000000000000000", 16)
      val errorBound = BigInt("3f50624dd2f1a9fc", 16)
      dut.io.cfg.bits.frameId.poke(2.U)
      dut.io.cfg.bits.sampleCount.poke(2.U)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.bits.interpolationId.poke(1.U)
      dut.io.cfg.bits.traversalDirection.poke(3.U)
      dut.io.cfg.bits.anchorStride.poke(8.U)
      dut.io.cfg.bits.ebAlphaBits.poke(alpha.U)
      dut.io.cfg.bits.ebBetaBits.poke(beta.U)
      dut.io.cfg.bits.errorBoundBits.poke(errorBound.U)
      dut.io.cfg.bits.quantizerRadius.poke(32768.U)
      dut.io.cfg.bits.unpredictableCount.poke(1.U)
      dut.io.cfg.bits.treeByteCount.poke(3.U)
      dut.io.cfg.bits.entropyByteCount.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val unpredictable = Seq(0x78, 0x56, 0x34, 0x12)
      val tree = Seq(0xaa, 0xbb, 0xcc)
      val entropy = Seq(0xb2, 0xc0)
      val expected =
        le(2, 8) ++ le(4, 4) ++ le(1, 4) ++ le(3, 4) ++
          le(8, 8) ++ le(alpha, 8) ++ le(beta, 8) ++ Seq(2) ++
          le(errorBound, 8) ++ le(32768, 4) ++ le(1, 8) ++
          unpredictable ++ tree ++ le(2, 8) ++ le(2, 8) ++ entropy

      var unpredIndex = 0
      var treeIndex = 0
      var entropyIndex = 0
      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000) {
        def drive(
            valid: Bool,
            bits: modularhwcomp.protocol.ByteBeat,
            data: Seq[Int],
            index: Int
        ): Unit = {
          valid.poke((index < data.size).B)
          bits.data.poke(data.lift(index).getOrElse(0).U)
          bits.nBytes.poke(1.U)
          bits.frameStart.poke((index == 0).B)
          bits.frameEnd.poke((index == data.size - 1).B)
        }
        drive(dut.io.unpredictable.valid,
          dut.io.unpredictable.bits, unpredictable, unpredIndex)
        drive(dut.io.tree.valid, dut.io.tree.bits, tree, treeIndex)
        drive(dut.io.entropy.valid,
          dut.io.entropy.bits, entropy, entropyIndex)
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == expected.size - 1).B
          )
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        val unpredFire =
          unpredIndex < unpredictable.size &&
            dut.io.unpredictable.ready.peek().litToBoolean
        val treeFire =
          treeIndex < tree.size &&
            dut.io.tree.ready.peek().litToBoolean
        val entropyFire =
          entropyIndex < entropy.size &&
            dut.io.entropy.ready.peek().litToBoolean
        dut.clock.step()
        if (unpredFire) unpredIndex += 1
        if (treeFire) treeIndex += 1
        if (entropyFire) entropyIndex += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.toSeq == expected)
    }
  }

  it should "round-trip the explicit external-Zstd wrapper boundary" in {
    val compressed = Seq(0x28, 0xb5, 0x2f, 0xfd)
    val wrapped = le(77, 8) ++ compressed

    test(new Sz3ExternalZstdWrapperWriter(256, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.compressed.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(5.U)
      dut.io.cfg.bits.stagedByteCount.poke(77.U)
      dut.io.cfg.bits.compressedByteCount.poke(compressed.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val observed = ArrayBuffer.empty[Int]
      var send = 0
      while (observed.size < wrapped.size) {
        dut.io.compressed.valid.poke((send < compressed.size).B)
        dut.io.compressed.bits.data.poke(
          compressed.lift(send).getOrElse(0).U
        )
        dut.io.compressed.bits.nBytes.poke(1.U)
        dut.io.compressed.bits.frameStart.poke((send == 0).B)
        dut.io.compressed.bits.frameEnd.poke(
          (send == compressed.size - 1).B
        )
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        val fire =
          send < compressed.size &&
            dut.io.compressed.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      assert(observed.toSeq == wrapped)
    }

    test(new Sz3ExternalZstdWrapperReader(256, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.compressed.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(5.U)
      dut.io.cfg.bits.wrappedByteCount.poke(wrapped.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var send = 0
      var sawDescriptor = false
      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawDescriptor || observed.size < compressed.size) &&
          cycles < 200) {
        dut.io.in.valid.poke((send < wrapped.size).B)
        dut.io.in.bits.data.poke(wrapped.lift(send).getOrElse(0).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke((send == wrapped.size - 1).B)
        dut.io.error.valid.expect(false.B)
        if (dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.descriptor.bits.stagedByteCount.expect(77.U)
          dut.io.descriptor.bits.compressedByteCount.expect(
            compressed.size.U
          )
          sawDescriptor = true
        }
        if (dut.io.compressed.valid.peek().litToBoolean) {
          observed +=
            dut.io.compressed.bits.data.peek().litValue.toInt
        }
        val fire =
          send < wrapped.size && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      assert(sawDescriptor)
      assert(observed.toSeq == compressed)
    }
  }

  it should "round-trip the outer SZ3 file envelope and config tail" in {
    val payload = Seq(1, 2, 3, 4)
    val savedConfig = Seq(0xa0, 0xa1)
    val header =
      le(Sz3LocalContainerConstants.Magic, 4) ++
        le(Sz3LocalContainerConstants.Version, 4) ++
        le(payload.size, 8)
    val file = header ++ payload ++ savedConfig

    test(new Sz3FileEnvelopeWriter(64, 16)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.payload.valid.poke(false.B)
      dut.io.savedConfig.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(6.U)
      dut.io.cfg.bits.payloadByteCount.poke(payload.size.U)
      dut.io.cfg.bits.configByteCount.poke(savedConfig.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var payloadIndex = 0
      var configIndex = 0
      val observed = ArrayBuffer.empty[Int]
      while (observed.size < file.size) {
        def drive(
            valid: Bool,
            bits: modularhwcomp.protocol.ByteBeat,
            data: Seq[Int],
            index: Int
        ): Unit = {
          valid.poke((index < data.size).B)
          bits.data.poke(data.lift(index).getOrElse(0).U)
          bits.nBytes.poke(1.U)
          bits.frameStart.poke((index == 0).B)
          bits.frameEnd.poke((index == data.size - 1).B)
        }
        drive(dut.io.payload.valid, dut.io.payload.bits,
          payload, payloadIndex)
        drive(dut.io.savedConfig.valid, dut.io.savedConfig.bits,
          savedConfig, configIndex)
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        val payloadFire =
          payloadIndex < payload.size &&
            dut.io.payload.ready.peek().litToBoolean
        val configFire =
          configIndex < savedConfig.size &&
            dut.io.savedConfig.ready.peek().litToBoolean
        dut.clock.step()
        if (payloadFire) payloadIndex += 1
        if (configFire) configIndex += 1
      }
      assert(observed.toSeq == file)
    }

    test(new Sz3FileEnvelopeReader(64, 16)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.payload.ready.poke(true.B)
      dut.io.savedConfig.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(6.U)
      dut.io.cfg.bits.fileByteCount.poke(file.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      var send = 0
      var sawDescriptor = false
      val payloadObserved = ArrayBuffer.empty[Int]
      val configObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawDescriptor ||
          payloadObserved.size < payload.size ||
          configObserved.size < savedConfig.size) && cycles < 300) {
        dut.io.in.valid.poke((send < file.size).B)
        dut.io.in.bits.data.poke(file.lift(send).getOrElse(0).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke((send == file.size - 1).B)
        dut.io.error.valid.expect(false.B)
        if (dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.descriptor.bits.payloadByteCount.expect(payload.size.U)
          dut.io.descriptor.bits.configByteCount.expect(savedConfig.size.U)
          sawDescriptor = true
        }
        if (dut.io.payload.valid.peek().litToBoolean) {
          payloadObserved +=
            dut.io.payload.bits.data.peek().litValue.toInt
        }
        if (dut.io.savedConfig.valid.peek().litToBoolean) {
          configObserved +=
            dut.io.savedConfig.bits.data.peek().litValue.toInt
        }
        val fire =
          send < file.size && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      assert(sawDescriptor)
      assert(payloadObserved.toSeq == payload)
      assert(configObserved.toSeq == savedConfig)
    }
  }
}
