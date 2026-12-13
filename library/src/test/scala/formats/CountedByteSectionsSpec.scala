/*
 * ReMoZ | formats | CountedByteSectionsSpec
 *
 * - Skip empty sections and restamp one global frame under stalls.
 * - Abort a local section with a misplaced marker.
 */

package modularhwcomp.formats

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class CountedByteSectionsSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val transactions = Vector(
    Vector(Vector(1), Vector(2), Vector(3)),
    Vector(Vector.empty[Int], Vector(10, 11), Vector(12)),
    Vector(Vector(20, 21), Vector.empty[Int], Vector(22, 23)),
    Vector(Vector(30), Vector(31, 32), Vector.empty[Int]))

  behavior of "CountedByteSectionConcatenator"

  it should "skip empty sections and restamp one global frame under stalls" in {
    test(new CountedByteSectionConcatenator(3, 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.foreach(_.valid.poke(false.B))
      dut.io.out.ready.poke(false.B)
      val random = new Random(0x434f4e43)

      transactions.zipWithIndex.foreach { case (sections, transaction) =>
        dut.io.cfg.bits.frameId.poke((transaction + 1).U)
        sections.zipWithIndex.foreach { case (bytes, index) =>
          dut.io.cfg.bits.sectionByteCounts(index).poke(bytes.size.U)
        }
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val positions = Array.fill(3)(0)
        val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        var completeSeen = false
        var cycles = 0
        while (dut.io.busy.peekBoolean() && cycles < 500) {
          sections.indices.foreach { index =>
            val active = positions(index) < sections(index).size
            dut.io.in(index).valid.poke(active.B)
            if (active) {
              dut.io.in(index).bits.data
                .poke(sections(index)(positions(index)).U)
              dut.io.in(index).bits.nBytes.poke(1.U)
              dut.io.in(index).bits.frameStart
                .poke((positions(index) == 0).B)
              dut.io.in(index).bits.frameEnd
                .poke((positions(index) + 1 == sections(index).size).B)
            }
          }
          val ready = random.nextBoolean()
          dut.io.out.ready.poke(ready.B)
          val fires = sections.indices.map(index =>
            dut.io.in(index).valid.peekBoolean() &&
              dut.io.in(index).ready.peekBoolean())
          if (dut.io.out.valid.peekBoolean() && ready) {
            observed += ((
              dut.io.out.bits.data.peekInt().toInt,
              dut.io.out.bits.frameStart.peekBoolean(),
              dut.io.out.bits.frameEnd.peekBoolean()))
          }
          if (dut.io.complete.valid.peekBoolean()) {
            dut.io.complete.bits.expect((transaction + 1).U)
            completeSeen = true
          }
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          fires.zipWithIndex.foreach { case (fire, index) =>
            if (fire) positions(index) += 1
          }
          cycles += 1
        }
        val expected = sections.flatten
        assert(positions.toVector == sections.map(_.size))
        assert(observed.map(_._1).toVector == expected)
        assert(observed.map(_._2).toVector ==
          expected.indices.map(_ == 0).toVector)
        assert(observed.map(_._3).toVector ==
          expected.indices.map(_ == expected.size - 1).toVector)
        assert(completeSeen)
      }
    }
  }

  it should "abort a local section with a misplaced marker" in {
    test(new CountedByteSectionConcatenator(3, 8)) { dut =>
      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.sectionByteCounts(0).poke(1.U)
      dut.io.cfg.bits.sectionByteCounts(1).poke(0.U)
      dut.io.cfg.bits.sectionByteCounts(2).poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.foreach(_.valid.poke(false.B))
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in(0).bits.data.poke(5.U)
      dut.io.in(0).bits.nBytes.poke(1.U)
      dut.io.in(0).bits.frameStart.poke(false.B)
      dut.io.in(0).bits.frameEnd.poke(true.B)
      dut.io.in(0).valid.poke(true.B)
      dut.io.in(0).ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  behavior of "CountedByteSectionSplitter"

  it should "recover every configured local frame under independent stalls" in {
    test(new CountedByteSectionSplitter(3, 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.foreach(_.ready.poke(false.B))
      val random = new Random(0x53504c54)

      transactions.zipWithIndex.foreach { case (sections, transaction) =>
        dut.io.cfg.bits.frameId.poke((transaction + 11).U)
        sections.zipWithIndex.foreach { case (bytes, index) =>
          dut.io.cfg.bits.sectionByteCounts(index).poke(bytes.size.U)
        }
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val input = sections.flatten
        var inputIndex = 0
        val observed = Array.fill(3)(
          ArrayBuffer.empty[(Int, Boolean, Boolean)])
        var completeSeen = false
        var cycles = 0
        while (dut.io.busy.peekBoolean() && cycles < 500) {
          dut.io.in.valid.poke((inputIndex < input.size).B)
          if (inputIndex < input.size) {
            dut.io.in.bits.data.poke(input(inputIndex).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
            dut.io.in.bits.frameEnd.poke((inputIndex + 1 == input.size).B)
          }
          val ready = sections.indices.map(_ => random.nextBoolean())
          ready.zipWithIndex.foreach { case (value, index) =>
            dut.io.out(index).ready.poke(value.B)
          }
          val inputFire = dut.io.in.valid.peekBoolean() &&
            dut.io.in.ready.peekBoolean()
          sections.indices.foreach { index =>
            if (ready(index) && dut.io.out(index).valid.peekBoolean()) {
              observed(index) += ((
                dut.io.out(index).bits.data.peekInt().toInt,
                dut.io.out(index).bits.frameStart.peekBoolean(),
                dut.io.out(index).bits.frameEnd.peekBoolean()))
            }
          }
          if (dut.io.complete.valid.peekBoolean()) {
            dut.io.complete.bits.expect((transaction + 11).U)
            completeSeen = true
          }
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          if (inputFire) inputIndex += 1
          cycles += 1
        }
        assert(inputIndex == input.size)
        sections.indices.foreach { index =>
          assert(observed(index).map(_._1).toVector == sections(index))
          assert(observed(index).map(_._2).toVector ==
            sections(index).indices.map(_ == 0).toVector)
          assert(observed(index).map(_._3).toVector ==
            sections(index).indices
              .map(_ == sections(index).size - 1).toVector)
        }
        assert(completeSeen)
      }
    }
  }
}
