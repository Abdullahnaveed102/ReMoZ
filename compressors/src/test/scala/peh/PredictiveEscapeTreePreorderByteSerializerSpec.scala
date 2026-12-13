/*
 * ReMoZ | peh | PredictiveEscapeTreePreorderByteSerializerSpec
 *
 * - Emit exact PEH1 preorder bytes under arbitrary stalls.
 * - Reject an early internal-node end marker and recover.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class PredictiveEscapeTreePreorderByteSerializerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private case class Node(
      terminal: Boolean,
      symbol: Int = 0,
      left: Int = 0,
      right: Int = 0
  )

  behavior of "PredictiveEscapeTreePreorderByteSerializer"

  it should "emit exact PEH1 preorder bytes under arbitrary stalls" in {
    test(new PredictiveEscapeTreePreorderByteSerializer(8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val preorder = Vector(
        (4, Node(terminal = false, left = 3, right = 2)),
        (3, Node(terminal = false, left = 0, right = 1)),
        (0, Node(terminal = true, symbol = 1)),
        (1, Node(terminal = true, symbol = 2)),
        (2, Node(terminal = true, symbol = 3))
      )
      val expected = Vector(0, 0, 1, 1, 1, 2, 1, 3)
      val random = new Random(0x7e31)
      var inputIndex = 0
      var observed = Vector.empty[(Int, Boolean, Boolean)]
      var cycles = 0

      while (observed.length < expected.length && cycles < 500) {
        val drive = inputIndex < preorder.length && random.nextBoolean()
        dut.io.in.valid.poke(drive.B)
        if (inputIndex < preorder.length) {
          val (source, node) = preorder(inputIndex)
          dut.io.in.bits.visitIndex.poke(inputIndex.U)
          dut.io.in.bits.sourceIndex.poke(source.U)
          dut.io.in.bits.node.terminal.poke(node.terminal.B)
          dut.io.in.bits.node.symbol.poke(node.symbol.U)
          dut.io.in.bits.node.leftValid.poke((!node.terminal).B)
          dut.io.in.bits.node.leftIndex.poke(node.left.U)
          dut.io.in.bits.node.rightValid.poke((!node.terminal).B)
          dut.io.in.bits.node.rightIndex.poke(node.right.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == preorder.length).B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val output = if (outputFire) {
          Some((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (inputFire) inputIndex += 1
        output.foreach(value => observed :+= value)
        cycles += 1
      }

      inputIndex shouldBe preorder.length
      observed.map(_._1) shouldBe expected
      observed.map(_._2) shouldBe
        Vector(true, false, false, false, false, false, false, false)
      observed.map(_._3) shouldBe
        Vector(false, false, false, false, false, false, false, true)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject an early internal-node end marker and recover" in {
    test(new PredictiveEscapeTreePreorderByteSerializer(4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      def driveNode(
          visit: Int,
          terminal: Boolean,
          symbol: Int,
          start: Boolean,
          end: Boolean
      ): Unit = {
        dut.io.in.bits.visitIndex.poke(visit.U)
        dut.io.in.bits.sourceIndex.poke(0.U)
        dut.io.in.bits.node.terminal.poke(terminal.B)
        dut.io.in.bits.node.symbol.poke(symbol.U)
        dut.io.in.bits.node.leftValid.poke((!terminal).B)
        dut.io.in.bits.node.leftIndex.poke(0.U)
        dut.io.in.bits.node.rightValid.poke((!terminal).B)
        dut.io.in.bits.node.rightIndex.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      driveNode(0, terminal = false, 0, start = true, end = true)
      dut.io.error.valid.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()

      driveNode(0, terminal = true, 5, start = true, end = true)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(1.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.data.expect(5.U)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
