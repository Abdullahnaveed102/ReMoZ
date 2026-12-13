/*
 * ReMoZ | sz3 | Sz3StagedPayloadSplitterPipelinedSpec
 *
 * - Accept one byte per cycle and replay the exact staged sections.
 * - Reject a bad trailer and recover for the next frame.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ByteBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Exactness and sustained-input checks for the overlapped SZ3 collection
  * candidate. The legacy registered collector remains covered separately.
  */
class Sz3StagedPayloadSplitterPipelinedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3StagedPayloadSplitter pipelined collection"

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private def staged(qSize: Int = 2):
      (Seq[Int], Seq[Int], Seq[Int], Seq[Int]) = {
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
    bits.data.poke(data(index).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  private def initialize(dut: Sz3StagedPayloadSplitter): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.unpredictable.ready.poke(true.B)
    dut.io.tree.ready.poke(true.B)
    dut.io.entropy.ready.poke(true.B)
  }

  private def configure(
      dut: Sz3StagedPayloadSplitter,
      bytes: Seq[Int],
      frameId: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.stagedByteCount.poke(bytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendConsecutively(
      dut: Sz3StagedPayloadSplitter,
      bytes: Seq[Int]
  ): Unit = {
    for (index <- bytes.indices) {
      dut.io.in.valid.poke(true.B)
      driveByte(dut.io.in.bits, bytes, index)
      dut.io.in.ready.expect(true.B,
        s"collector stalled at valid byte $index")
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.in.valid.poke(false.B)
  }

  it should "accept one byte per cycle and replay the exact staged sections" in {
    val (bytes, unpredictable, tree, entropy) = staged()
    test(new Sz3StagedPayloadSplitter(
      8, 64, 64, 256,
      useSynchronousPayloadStorage = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true
    )) { dut =>
      initialize(dut)
      configure(dut, bytes, 23)
      sendConsecutively(dut, bytes)

      // The last byte still occupies the validation/commit stage.
      dut.io.descriptor.valid.expect(false.B)
      dut.clock.step()
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.frameId.expect(23.U)
      dut.io.descriptor.bits.sampleCount.expect(2.U)
      dut.io.descriptor.bits.blockSize.expect(4.U)
      dut.io.descriptor.bits.anchorStride.expect(8.U)
      dut.io.descriptor.bits.unpredictableCount.expect(1.U)
      dut.io.descriptor.bits.treeByteCount.expect(tree.size.U)
      dut.io.descriptor.bits.entropyByteCount.expect(entropy.size.U)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()

      val unpredObserved = ArrayBuffer.empty[Int]
      val treeObserved = ArrayBuffer.empty[Int]
      val entropyObserved = ArrayBuffer.empty[Int]
      var cycles = 0
      while ((unpredObserved.size < unpredictable.size ||
          treeObserved.size < tree.size ||
          entropyObserved.size < entropy.size) && cycles < 300) {
        if (dut.io.unpredictable.valid.peek().litToBoolean) {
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
      assert(cycles < 300)
      assert(unpredObserved.toSeq == unpredictable)
      assert(treeObserved.toSeq == tree)
      assert(entropyObserved.toSeq == entropy)
    }
  }

  it should "reject a bad trailer and recover for the next frame" in {
    val (malformed, _, _, _) = staged(qSize = 3)
    val (valid, _, _, _) = staged()
    test(new Sz3StagedPayloadSplitter(
      8, 64, 64, 256,
      useSynchronousPayloadStorage = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true
    )) { dut =>
      initialize(dut)
      configure(dut, malformed, 31)

      var send = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 300) {
        if (send < malformed.size) {
          dut.io.in.valid.poke(true.B)
          driveByte(dut.io.in.bits, malformed, send)
          if (dut.io.in.ready.peek().litToBoolean) send += 1
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.clock.step()
        sawError = dut.io.error.valid.peek().litToBoolean
        cycles += 1
      }
      assert(sawError)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      configure(dut, valid, 32)
      sendConsecutively(dut, valid)
      dut.clock.step()
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.frameId.expect(32.U)
    }
  }
}
