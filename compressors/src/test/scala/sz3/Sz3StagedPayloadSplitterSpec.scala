/*
 * ReMoZ | sz3 | Sz3StagedPayloadSplitterSpec
 *
 * - Recover all three local sections and their exact descriptor.
 * - Reject a mismatched q_size and accept a later valid frame.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Inverse, malformed-length, and recovery checks for the staged splitter. */
class Sz3StagedPayloadSplitterSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3StagedPayloadSplitter"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def staged(qSize: Int = 2): (Seq[Int], Seq[Int], Seq[Int], Seq[Int]) = {
    val alpha = BigInt("3ff0000000000000", 16)
    val beta = BigInt("4000000000000000", 16)
    val errorBound = BigInt("3f50624dd2f1a9fc", 16)
    val unpredictable = Seq(0x78, 0x56, 0x34, 0x12)
    val tree =
      le(32768, 4) ++ Seq(0, 0, 0, 1) ++
        Seq(0, 0, 128, 0) ++ Seq(0) ++
        Seq(0) ++ Seq(0) ++ le(0, 4) ++ Seq(1)
    val entropy = Seq(0xb2, 0xc0)
    val bytes =
      le(2, 8) ++ le(4, 4) ++ le(0, 4) ++ le(0, 4) ++
        le(8, 8) ++ le(alpha, 8) ++ le(beta, 8) ++ Seq(2) ++
        le(errorBound, 8) ++ le(32768, 4) ++ le(1, 8) ++
        unpredictable ++ tree ++ le(qSize, 8) ++
        le(entropy.size, 8) ++ entropy
    (bytes, unpredictable, tree, entropy)
  }

  private def driveByte(
      bits: ByteBeat,
      data: Seq[Int],
      index: Int
  ): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  it should "recover all three local sections and their exact descriptor" in {
    val (bytes, unpredictable, tree, entropy) = staged()
    test(new Sz3StagedPayloadSplitter(
      8, 64, 64, 256,
      useRegisteredCollectionDecode = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.entropy.ready.poke(true.B)

      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.stagedByteCount.poke(bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      while (send < bytes.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, bytes, send)
        dut.io.error.valid.expect(false.B)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      var sawDescriptor = false
      val unpredObserved = ArrayBuffer.empty[Int]
      val treeObserved = ArrayBuffer.empty[Int]
      val entropyObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawDescriptor ||
          unpredObserved.size < unpredictable.size ||
          treeObserved.size < tree.size ||
          entropyObserved.size < entropy.size) && cycles < 500) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.descriptor.bits.frameId.expect(7.U)
          dut.io.descriptor.bits.sampleCount.expect(2.U)
          dut.io.descriptor.bits.blockSize.expect(4.U)
          dut.io.descriptor.bits.interpolationId.expect(0.U)
          dut.io.descriptor.bits.traversalDirection.expect(0.U)
          dut.io.descriptor.bits.anchorStride.expect(8.U)
          dut.io.descriptor.bits.unpredictableCount.expect(1.U)
          dut.io.descriptor.bits.treeByteCount.expect(tree.size.U)
          dut.io.descriptor.bits.entropyByteCount.expect(entropy.size.U)
          sawDescriptor = true
        }
        if (dut.io.unpredictable.valid.peek().litToBoolean) {
          dut.io.unpredictable.bits.frameStart.expect(
            unpredObserved.isEmpty.B
          )
          dut.io.unpredictable.bits.frameEnd.expect(
            (unpredObserved.size == unpredictable.size - 1).B
          )
          unpredObserved +=
            dut.io.unpredictable.bits.data.peek().litValue.toInt
        }
        if (dut.io.tree.valid.peek().litToBoolean) {
          treeObserved += dut.io.tree.bits.data.peek().litValue.toInt
        }
        if (dut.io.entropy.valid.peek().litToBoolean) {
          entropyObserved +=
            dut.io.entropy.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 500)
      assert(sawDescriptor)
      assert(unpredObserved.toSeq == unpredictable)
      assert(treeObserved.toSeq == tree)
      assert(entropyObserved.toSeq == entropy)
    }
  }

  it should "reject a mismatched q_size and accept a later valid frame" in {
    val (malformed, _, _, _) = staged(qSize = 3)
    val (valid, _, tree, entropy) = staged()
    test(new Sz3StagedPayloadSplitter(
      8, 64, 64, 256,
      useRegisteredCollectionDecode = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.tree.ready.poke(true.B)
      dut.io.entropy.ready.poke(true.B)

      def configure(data: Seq[Int], frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.stagedByteCount.poke(data.size.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      configure(malformed, 1)
      var send = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 300) {
        dut.io.in.valid.poke((send < malformed.size).B)
        driveByte(dut.io.in.bits, malformed, send)
        val fire =
          send < malformed.size &&
            dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        sawError = dut.io.error.valid.peek().litToBoolean
        cycles += 1
      }
      assert(sawError)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      configure(valid, 2)
      send = 0
      while (send < valid.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, valid, send)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      var sawDescriptor = false
      var treeBytes = 0
      var entropyBytes = 0
      cycles = 0
      while ((!sawDescriptor || treeBytes < tree.size ||
          entropyBytes < entropy.size) && cycles < 500) {
        if (dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.descriptor.bits.frameId.expect(2.U)
          sawDescriptor = true
        }
        if (dut.io.tree.valid.peek().litToBoolean) treeBytes += 1
        if (dut.io.entropy.valid.peek().litToBoolean) entropyBytes += 1
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500)
      assert(sawDescriptor)
    }
  }

  it should "replay synchronous storage under independent output stalls" in {
    val (bytes, unpredictable, tree, entropy) = staged()
    test(new Sz3StagedPayloadSplitter(
      8,
      64,
      64,
      256,
      useSynchronousPayloadStorage = true
    )) { dut =>
      val random = new Random(0x53594e43)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.ready.poke(false.B)
      dut.io.unpredictable.ready.poke(false.B)
      dut.io.tree.ready.poke(false.B)
      dut.io.entropy.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(19.U)
      dut.io.cfg.bits.stagedByteCount.poke(bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var send = 0
      while (send < bytes.size) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, bytes, send)
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (fire) send += 1
      }
      dut.io.in.valid.poke(false.B)

      var sawDescriptor = false
      val unpredObserved = ArrayBuffer.empty[Int]
      val treeObserved = ArrayBuffer.empty[Int]
      val entropyObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((!sawDescriptor ||
          unpredObserved.size < unpredictable.size ||
          treeObserved.size < tree.size ||
          entropyObserved.size < entropy.size) && cycles < 1000) {
        val descriptorReady = random.nextBoolean()
        val unpredReady = random.nextInt(4) != 0
        val treeReady = random.nextInt(4) != 0
        val entropyReady = random.nextInt(4) != 0
        dut.io.descriptor.ready.poke(descriptorReady.B)
        dut.io.unpredictable.ready.poke(unpredReady.B)
        dut.io.tree.ready.poke(treeReady.B)
        dut.io.entropy.ready.poke(entropyReady.B)
        dut.io.error.valid.expect(false.B)

        if (dut.io.descriptor.valid.peek().litToBoolean &&
            descriptorReady) {
          dut.io.descriptor.bits.frameId.expect(19.U)
          dut.io.descriptor.bits.sampleCount.expect(2.U)
          sawDescriptor = true
        }
        if (dut.io.unpredictable.valid.peek().litToBoolean &&
            unpredReady) {
          unpredObserved +=
            dut.io.unpredictable.bits.data.peek().litValue.toInt
        }
        if (dut.io.tree.valid.peek().litToBoolean && treeReady) {
          treeObserved +=
            dut.io.tree.bits.data.peek().litValue.toInt
        }
        if (dut.io.entropy.valid.peek().litToBoolean && entropyReady) {
          entropyObserved +=
            dut.io.entropy.bits.data.peek().litValue.toInt
        }

        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 1000)
      assert(sawDescriptor)
      assert(unpredObserved.toSeq == unpredictable)
      assert(treeObserved.toSeq == tree)
      assert(entropyObserved.toSeq == entropy)
    }
  }

}
