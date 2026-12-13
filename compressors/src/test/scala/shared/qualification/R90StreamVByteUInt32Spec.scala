/*
 * ReMoZ | shared / qualification | R90StreamVByteUInt32Spec
 *
 * - Qualify both independent-oracle directions at4096values including partialgroups and
 *   reset.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.streamvbyte._
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.StreamVByteGolden
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeByteBeat}
import scala.collection.mutable.ArrayBuffer

class R90StreamVByteUInt32Spec extends R90SampleByteDriver {
  behavior of "R90 StreamVByte UInt32 exact production gates"
  it should "qualify both independent-oracle directions at4096values including partialgroups and reset" in {
    val counts = Seq(0, 1, 3, 4, 5, 4096)
    val edges = Vector[BigInt](0, 255, 256, 65535, 65536, 16777215, 16777216,
      BigInt("ffffffff", 16), BigInt("80000000", 16), BigInt("7fffffff", 16))
    val sources = counts.map(n => Vector.tabulate(n)(i => edges(i % edges.size)))
    val models = sources.map(StreamVByteGolden.file(_, 32))
    test(new StreamVByteSimpleIntCompressor(32, 4096, 4,
      useSynchronousGroupStorage = true, useExplicitBlockRamGroupStorage = true))
      .withAnnotations(annotations) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.result.ready.poke(false.B)
        def group(v: Seq[BigInt], start: Boolean, end: Boolean): Unit = {
          (0 until 4).foreach(l => dut.io.in.bits.samples(l).poke(v.lift(l).getOrElse(BigInt(0)).U))
          dut.io.in.bits.nSamples.poke(v.size.U)
          dut.io.in.bits.frameStart.poke(start.B); dut.io.in.bits.frameEnd.poke(end.B)
        }
        def configure(n: Int): Unit = pokeCommand(dut.io.cfg.bits, 941, n, n, 32, signed = false)
        // Abort after accepting one full group into the production BRAM graph.
        command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure(8))
        group(edges.take(4), true, false); dut.io.in.valid.poke(true.B)
        var wait = 0; while (!dut.io.in.ready.peekBoolean() && wait < 10000) { dut.clock.step(); wait += 1 }
        assert(wait < 10000); dut.clock.step(); dut.io.in.valid.poke(false.B); reset(dut.clock, dut.reset)
        dut.io.out.valid.expect(false.B); dut.io.result.valid.expect(false.B)
        sources.zip(models).foreach { case (source, expected) =>
          command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure(source.size))
          val groups = source.grouped(4).toVector
          var i = 0; var c = 0; var holding = false; var held: Option[Seq[BigInt]] = None
          val output = ArrayBuffer.empty[Int]; var ended = false
          while (!dut.io.result.valid.peekBoolean() && c < 1000000) {
            if (!holding && i < groups.size && c % 5 != 0) holding = true
            dut.io.in.valid.poke(holding.B)
            if (i < groups.size) group(groups(i), i == 0, i + 1 == groups.size)
            val fire = holding && dut.io.in.ready.peekBoolean()
            val ready = c % 7 > 1; dut.io.out.ready.poke(ready.B)
            held.foreach(v => { dut.io.out.valid.expect(true.B); assert(byteSnapshot(dut.io.out.bits) == v) })
            if (dut.io.out.valid.peekBoolean()) {
              if (ready) {
                assert(!ended); dut.io.out.bits.frameStart.expect(output.isEmpty.B)
                val data = dut.io.out.bits.data.peek().litValue
                val n = dut.io.out.bits.nBytes.peek().litValue.toInt
                assert(n >= 1 && n <= 4)
                (0 until n).foreach(l => output += ((data >> (8 * l)) & 255).toInt)
                ended = dut.io.out.bits.frameEnd.peekBoolean(); held = None
              } else held = Some(byteSnapshot(dut.io.out.bits))
            }
            dut.clock.step(); if (fire) { i += 1; holding = false }; c += 1
          }
          assert(c < 1000000 && i == groups.size && ended && output.toVector == expected)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(source.size.U)
          dut.io.result.bits.outputBytes(0).expect(expected.size.U)
          val hold = resultSnapshot(dut.io.result.bits); dut.clock.step(8); dut.io.result.valid.expect(true.B)
          assert(resultSnapshot(dut.io.result.bits) == hold)
          dut.io.in.valid.poke(false.B); dut.io.result.ready.poke(true.B); dut.clock.step(); dut.io.result.ready.poke(false.B)
        }
      }
    test(new StreamVByteSimpleIntDecompressor(32, 4096, 4,
      useSynchronousKeyStorage = true, useExplicitBlockRamKeyStorage = true))
      .withAnnotations(annotations) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.result.ready.poke(false.B)
        def configure(bytes: Int, n: Int): Unit = pokeCommand(dut.io.cfg.bits, 941, bytes, n, 32, signed = false)
        command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure(models.last.size, 4096))
        pokeByteBeat(dut.io.in.bits, BigInt("49425653", 16), 4, true, false); dut.io.in.valid.poke(true.B)
        var wait = 0; while (!dut.io.in.ready.peekBoolean() && wait < 10000) { dut.clock.step(); wait += 1 }
        assert(wait < 10000); dut.clock.step(); dut.io.in.valid.poke(false.B); reset(dut.clock, dut.reset)
        dut.io.out.valid.expect(false.B); dut.io.result.valid.expect(false.B)
        models.zip(sources).foreach { case (bytes, expected) =>
          command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure(bytes.size, expected.size))
          val beats = bytes.grouped(4).toVector
          var i = 0; var c = 0; var holding = false; var held: Option[Seq[BigInt]] = None
          val output = ArrayBuffer.empty[BigInt]
          def snapshot(): Seq[BigInt] = (0 until 4).map(l => dut.io.out.bits.samples(l).peek().litValue) ++
            Seq(dut.io.out.bits.nSamples.peek().litValue, dut.io.out.bits.frameStart.peek().litValue, dut.io.out.bits.frameEnd.peek().litValue)
          while (!dut.io.result.valid.peekBoolean() && c < 1000000) {
            if (!holding && i < beats.size && c % 5 != 0) holding = true
            dut.io.in.valid.poke(holding.B)
            if (i < beats.size) {
              val b = beats(i); val data = b.zipWithIndex.foldLeft(BigInt(0)) { case (p, (v, l)) => p | (BigInt(v) << (8 * l)) }
              pokeByteBeat(dut.io.in.bits, data, b.size, i == 0, i + 1 == beats.size)
            }
            val fire = holding && dut.io.in.ready.peekBoolean()
            val ready = c % 7 > 1; dut.io.out.ready.poke(ready.B)
            held.foreach(v => { dut.io.out.valid.expect(true.B); assert(snapshot() == v) })
            if (dut.io.out.valid.peekBoolean()) {
              if (ready) {
                val n = dut.io.out.bits.nSamples.peek().litValue.toInt
                assert(n >= 1 && n <= 4)
                dut.io.out.bits.frameStart.expect(output.isEmpty.B)
                dut.io.out.bits.frameEnd.expect((output.size + n == expected.size).B)
                (0 until n).foreach(l => output += dut.io.out.bits.samples(l).peek().litValue)
                held = None
              } else held = Some(snapshot())
            }
            dut.clock.step(); if (fire) { i += 1; holding = false }; c += 1
          }
          assert(c < 1000000 && i == beats.size && output.toVector == expected)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.outputItems(0).expect(expected.size.U)
          val hold = resultSnapshot(dut.io.result.bits); dut.clock.step(8); dut.io.result.valid.expect(true.B)
          assert(resultSnapshot(dut.io.result.bits) == hold)
          dut.io.in.valid.poke(false.B); dut.io.result.ready.poke(true.B); dut.clock.step(); dut.io.result.ready.poke(false.B)
        }
      }
    R90Evidence.qualify("streamvbyte", "uint32", getClass.getName,
      Seq("StreamVByteGolden independent control/data layout and complete file encoder"), counts,
      Seq("Exact4096value BRAM graphs; independent encoder byte oracle and inverse model bytes; all four width classes; empty and partialgroup boundaries; stalls/result holds/inflightreset/repeated frames"))
  }
}
