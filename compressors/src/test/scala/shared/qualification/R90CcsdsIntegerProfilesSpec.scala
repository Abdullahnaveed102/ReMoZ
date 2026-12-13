/*
 * ReMoZ | shared / qualification | R90CcsdsIntegerProfilesSpec
 *
 * Exercise CCSDS 121 with a restart interval of one block.
 * - Check both directions against an independent model under stalls and resets.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.ccsds121._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeSampleBeat, pokeByteBeat}
import scala.collection.mutable.ArrayBuffer

/** Independent Basic RSI=1 oracle at the actual max64blocks/4096samples. */
class R90CcsdsIntegerProfilesSpec extends R90SampleByteDriver {
  behavior of "R90 CCSDS121 maximal multiblock gates"
  private def encode(source: Vector[BigInt], bits: Int): (Vector[Int], Int) = {
    val maximum = (BigInt(1) << bits) - 1
    val encoded = ArrayBuffer.empty[Int]
    def append(word: BigInt, width: Int): Unit =
      (width - 1 to 0 by -1).foreach(i => encoded += ((word >> i) & 1).toInt)
    source.grouped(64).foreach { block =>
      require(block.size == 64)
      val codes = block.sliding(2).map { pair =>
        val prediction = pair.head; val error = pair(1) - prediction
        val theta = prediction.min(maximum - prediction)
        if (error >= 0 && error <= theta) error * 2
        else if (error < 0 && -error <= theta) -error * 2 - 1
        else theta + error.abs
      }.toVector
      val rawCost = BigInt(4 + bits + codes.size * bits)
      val (splitCost, k) = (0 to math.min(13, bits - 1)).map { candidate =>
        (BigInt(4 + bits) + codes.map(v => (v >> candidate) + 1 + candidate).sum, candidate)
      }.minBy(identity)
      val raw = rawCost <= splitCost
      append(if (raw) 15 else k + 1, 4); append(block.head, bits)
      if (raw) codes.foreach(append(_, bits))
      else {
        codes.foreach { code => encoded ++= Vector.fill((code >> k).toInt)(0); encoded += 1 }
        if (k > 0) codes.foreach(v => append(v & ((BigInt(1) << k) - 1), k))
      }
    }
    val valid = encoded.size
    encoded ++= Vector.fill((-valid) & 7)(0)
    (encoded.grouped(8).map(_.foldLeft(0)((v, b) => (v << 1) | b)).toVector, valid)
  }
  private def infoSnapshot(info: modularhwcomp.protocol.CcsdsBasicSequenceInfo): Seq[BigInt] =
    Seq(info.frameId.peek().litValue, info.blockCount.peek().litValue,
      info.bitCount.peek().litValue, info.byteCount.peek().litValue)

  for (bits <- Seq(8, 32)) {
    it should s"qualify uint$bits exact oracle encoder and inverse for64blocks under stalls/reset" in {
      val maximum = (BigInt(1) << bits) - 1
      val sources = Seq(128, 4096).map { count => Vector.tabulate(count) { i =>
        if (i < 64) maximum / 3
        else if ((i & 1) == 0) BigInt(0) else maximum
      }}
      val models = sources.map(encode(_, bits))
      test(new Ccsds121IntegerCompressor(bits)).withAnnotations(annotations) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.info.ready.poke(false.B)
        sources.zip(models).zipWithIndex.foreach { case ((source, (expected, validBits)), frame) =>
          def configure(): Unit = { dut.io.cfg.bits.frameId.poke(921.U); dut.io.cfg.bits.blockCount.poke((source.size / 64).U) }
          if (frame == 0) {
            command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure())
            pokeSampleBeat(dut.io.in.bits, source.head, true, false); dut.io.in.valid.poke(true.B)
            var c = 0; while (!dut.io.in.ready.peekBoolean() && c < 10000) { dut.clock.step(); c += 1 }
            assert(c < 10000); dut.clock.step(); dut.io.in.valid.poke(false.B); reset(dut.clock, dut.reset)
            dut.io.out.valid.expect(false.B); dut.io.info.valid.expect(false.B)
          }
          command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure())
          var i = 0; var c = 0; var holding = false; var held: Option[Seq[BigInt]] = None
          val output = ArrayBuffer.empty[Int]; var ended = false
          // Info reports completed bit packing and may precede acceptance of
          // the final output byte. Both independently decoupled lanes drain.
          while ((!dut.io.info.valid.peekBoolean() || !ended) && c < 1000000) {
            if (!holding && i < source.size && c % 5 != 0) holding = true
            dut.io.in.valid.poke(holding.B)
            if (i < source.size) pokeSampleBeat(dut.io.in.bits, source(i), i == 0, i + 1 == source.size)
            val fire = holding && dut.io.in.ready.peekBoolean()
            val ready = c % 7 > 1; dut.io.out.ready.poke(ready.B)
            held.foreach(v => { dut.io.out.valid.expect(true.B); assert(byteSnapshot(dut.io.out.bits) == v) })
            if (dut.io.out.valid.peekBoolean()) {
              if (ready) {
                assert(!ended); dut.io.out.bits.nBytes.expect(1.U)
                dut.io.out.bits.frameStart.expect(output.isEmpty.B)
                output += dut.io.out.bits.data.peek().litValue.toInt
                ended = dut.io.out.bits.frameEnd.peekBoolean(); held = None
              } else held = Some(byteSnapshot(dut.io.out.bits))
            }
            dut.io.error.valid.expect(false.B)
            dut.clock.step(); if (fire) { i += 1; holding = false }; c += 1
          }
          assert(c < 1000000 && i == source.size && ended && output.toVector == expected)
          dut.io.info.bits.bitCount.expect(validBits.U); dut.io.info.bits.byteCount.expect(expected.size.U)
          dut.io.info.bits.blockCount.expect((source.size / 64).U)
          val hold = infoSnapshot(dut.io.info.bits); dut.clock.step(8); dut.io.info.valid.expect(true.B)
          assert(infoSnapshot(dut.io.info.bits) == hold)
          dut.io.in.valid.poke(false.B); dut.io.info.ready.poke(true.B); dut.clock.step(); dut.io.info.ready.poke(false.B)
        }
      }
      test(new Ccsds121IntegerDecompressor(bits)).withAnnotations(annotations) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.io.info.ready.poke(false.B)
        models.zip(sources).zipWithIndex.foreach { case (((bytes, validBits), expected), frame) =>
          def configure(): Unit = {
            dut.io.cfg.bits.frameId.poke(921.U); dut.io.cfg.bits.blockCount.poke((expected.size / 64).U)
            dut.io.cfg.bits.byteCount.poke(bytes.size.U)
          }
          if (frame == 0) {
            command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure())
            pokeByteBeat(dut.io.in.bits, bytes.head, 1, true, false); dut.io.in.valid.poke(true.B)
            var c = 0; while (!dut.io.in.ready.peekBoolean() && c < 10000) { dut.clock.step(); c += 1 }
            assert(c < 10000); dut.clock.step(); dut.io.in.valid.poke(false.B); reset(dut.clock, dut.reset)
            dut.io.out.valid.expect(false.B); dut.io.info.valid.expect(false.B)
          }
          command(dut.clock, dut.io.cfg.valid, dut.io.cfg.ready, () => configure())
          var i = 0; var c = 0; var holding = false; var held: Option[Seq[BigInt]] = None
          val output = ArrayBuffer.empty[BigInt]
          while ((!dut.io.info.valid.peekBoolean() || output.size < expected.size) && c < 1000000) {
            if (!holding && i < bytes.size && c % 5 != 0) holding = true
            dut.io.in.valid.poke(holding.B)
            if (i < bytes.size) pokeByteBeat(dut.io.in.bits, bytes(i), 1, i == 0, i + 1 == bytes.size)
            val fire = holding && dut.io.in.ready.peekBoolean()
            val ready = c % 7 > 1; dut.io.out.ready.poke(ready.B)
            held.foreach(v => { dut.io.out.valid.expect(true.B); assert(sampleSnapshot(dut.io.out.bits) == v) })
            if (dut.io.out.valid.peekBoolean()) {
              if (ready) {
                dut.io.out.bits.nSamples.expect(1.U)
                dut.io.out.bits.frameStart.expect(output.isEmpty.B)
                dut.io.out.bits.frameEnd.expect((output.size + 1 == expected.size).B)
                output += dut.io.out.bits.samples(0).peek().litValue; held = None
              } else held = Some(sampleSnapshot(dut.io.out.bits))
            }
            dut.io.error.valid.expect(false.B)
            dut.clock.step(); if (fire) { i += 1; holding = false }; c += 1
          }
          assert(c < 1000000 && i == bytes.size && output.toVector == expected)
          dut.io.info.bits.bitCount.expect(validBits.U); dut.io.info.bits.byteCount.expect(bytes.size.U)
          val hold = infoSnapshot(dut.io.info.bits); dut.clock.step(8); dut.io.info.valid.expect(true.B)
          assert(infoSnapshot(dut.io.info.bits) == hold)
          dut.io.in.valid.poke(false.B); dut.io.info.ready.poke(true.B); dut.clock.step(); dut.io.info.ready.poke(false.B)
        }
      }
      R90Evidence.qualify("ccsds121", s"uint$bits", getClass.getName,
        Seq("Independent Basic RSI1 host prediction/mapping/raw/Rice MSB-first oracle"), sources.map(_.size),
        Seq("Exact64block/4096sample current production capacity; raw and splitk0 blocks; byte-exact encoder and independent inverse; frame markers; stalls;8cycle infoholds; inflight reset; repeated frames"))
    }
  }
}
