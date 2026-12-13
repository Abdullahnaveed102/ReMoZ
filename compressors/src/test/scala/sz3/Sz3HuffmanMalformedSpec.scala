/*
 * ReMoZ | sz3 | Sz3HuffmanMalformedSpec
 *
 * - Reject a non-binary terminal byte before releasing metadata.
 * - Incrementally reject duplicate leaf symbols.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Independent negative checks for topology and terminal encoding. */
class Sz3HuffmanMalformedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SZ3 Huffman format validation"

  private val validBytes = Seq(
    0x0a, 0, 0, 0,
    0, 0, 0, 3,
    0, 0, 0, 1,
    0,
    1, 0, 0,
    2, 0, 0,
    0, 0, 0, 0,
    0, 0, 0, 0,
    1, 0, 0, 0,
    0, 1, 1
  )

  it should "reject a non-binary terminal byte before releasing metadata" in {
    test(new Sz3HuffmanTreeParser(64, 2)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val malformed = validBytes.updated(validBytes.size - 1, 2)
      malformed.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.data.poke(value.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == malformed.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "incrementally reject duplicate leaf symbols" in {
    test(new Sz3HuffmanTreeParser(
      64, 2, useIncrementalValidation = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(3.U)
      dut.io.cfg.bits.symbolCount.poke(8.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val malformed = validBytes.updated(27, 0)
      malformed.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.data.poke(value.U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == malformed.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "reject duplicate children and unreachable preorder nodes" in {
    test(new Sz3HuffmanTreeSerializer(64, 2)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.frameId.poke(2.U)
      dut.io.in.bits.symbolCount.poke(8.U)
      dut.io.in.bits.symbolOffset.poke(10.U)
      dut.io.in.bits.nodeCount.poke(3.U)
      dut.io.in.bits.halfStateNum.poke(1.U)
      for (index <- 0 until 3) {
        dut.io.in.bits.left(index).poke(
          (if (index == 0) 1 else 0).U
        )
        dut.io.in.bits.right(index).poke(
          (if (index == 0) 1 else 0).U
        )
        dut.io.in.bits.values(index).poke(
          (if (index == 2) 1 else 0).U
        )
        dut.io.in.bits.terminal(index).poke((index != 0).B)
      }
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }
}
