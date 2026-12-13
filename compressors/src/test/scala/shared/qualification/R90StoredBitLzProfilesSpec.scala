/*
 * ReMoZ | shared / qualification | R90StoredBitLzProfilesSpec
 *
 * Check typed LZ4 and Snappy paths with a 4,096-byte capacity.
 * - Compare stored bits before encoding and after reconstruction.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import modularhwcomp.pipelines.lz4._
import modularhwcomp.pipelines.snappy._
import modularhwcomp.protocol._
import modularhwcomp.testutil.{Lz4Golden, SnappyGolden}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeByteBeat}
import scala.collection.mutable.ArrayBuffer

/** Exact typed production byte codecs. 4096 bytes, not 4096 FP32 samples. */
class R90StoredBitLzProfilesSpec extends R90SampleByteDriver {
  behavior of "R90 exact stored-bit production LZ gates"
  private val datatypes = Seq("uint8", "sint8", "uint16", "sint16", "uint32", "sint32",
    "ieee_binary16", "bfloat16", "ieee_binary32")
  private def patterns(dtype: String): Vector[BigInt] = dtype match {
    case "ieee_binary16" => Vector("0000", "8000", "0001", "03ff", "0400", "3c00", "7bff", "7c00", "fc00", "7e00", "7c01", "fe55", "7fff").map(BigInt(_, 16))
    case "bfloat16" => Vector("0000", "8000", "0001", "007f", "0080", "3f80", "7f7f", "7f80", "ff80", "7fc0", "7f81", "ffc5", "7fff").map(BigInt(_, 16))
    case "ieee_binary32" => Vector("00000000", "80000000", "00000001", "007fffff", "00800000", "3f800000", "7f7fffff", "7f800000", "ff800000", "7fc00000", "7f800001", "ffc12345", "7fffffff").map(BigInt(_, 16))
    case _ =>
      val bits = R90DatatypeProfiles.format(dtype).storageBits
      Vector(BigInt(0), BigInt(1), (BigInt(1) << (bits - 1)) - 1,
        BigInt(1) << (bits - 1), (BigInt(1) << bits) - 2, (BigInt(1) << bits) - 1)
  }
  private def source(dtype: String, bytes: Int): Vector[Int] = {
    val bits = R90DatatypeProfiles.format(dtype).storageBits
    val p = patterns(dtype)
    Vector.tabulate(bytes / (bits / 8))(i => p(i % p.size)).flatMap(
      word => Vector.tabulate(bits / 8)(lane => ((word >> (8 * lane)) & 255).toInt))
  }
  private def little(value: Int, bytes: Int): Vector[Int] =
    Vector.tabulate(bytes)(i => ((BigInt(value) >> (8 * i)) & 255).toInt)
  private def readLittle(bytes: Seq[Int]): Int = bytes.zipWithIndex.foldLeft(BigInt(0)) {
    case (v, (b, lane)) => v | (BigInt(b) << (8 * lane)) }.toInt
  private def snappyWrap(bits: Int, sourceBytes: Int, payload: Seq[Int]): Vector[Int] =
    Vector('S', 'N', 'I', '1').map(_.toInt) ++ Vector(bits, 0, 0, 0) ++
      little(sourceBytes, 8) ++ little(payload.size, 8) ++ payload

  private def runBytes(clock: Clock, rst: Reset, cfg: DecoupledIO[FrameCommand],
      in: DecoupledIO[ByteBeat], out: DecoupledIO[ByteBeat], result: DecoupledIO[FrameResult],
      bits: Int, input: Vector[Int], sourceBytes: Int, abortFirst: Boolean): Vector[Int] = {
    clock.setTimeout(0)
    cfg.valid.poke(false.B); in.valid.poke(false.B); out.ready.poke(false.B); result.ready.poke(false.B)
    def configure(): Unit = pokeCommand(cfg.bits, 930, input.size, sourceBytes, bits, signed = false)
    val beats = input.grouped(in.bits.data.getWidth / 8).toVector
    def poke(index: Int, noEnd: Boolean = false): Unit = {
      val b = beats(index)
      val word = b.zipWithIndex.foldLeft(BigInt(0)) { case (p, (v, lane)) => p | (BigInt(v) << (8 * lane)) }
      pokeByteBeat(in.bits, word, b.size, index == 0, !noEnd && index + 1 == beats.size)
    }
    if (abortFirst) {
      command(clock, cfg.valid, cfg.ready, () => configure())
      poke(0, true); in.valid.poke(true.B)
      var c = 0
      while (!in.ready.peekBoolean() && c < 10000) { clock.step(); c += 1 }
      assert(c < 10000); clock.step(); in.valid.poke(false.B)
      reset(clock, rst); out.valid.expect(false.B); result.valid.expect(false.B)
    }
    command(clock, cfg.valid, cfg.ready, () => configure())
    var i = 0; var c = 0; var holding = false
    var held: Option[Seq[BigInt]] = None
    val observed = ArrayBuffer.empty[Int]
    var ended = false
    while (!result.valid.peekBoolean() && c < 1000000) {
      if (!holding && i < beats.size && c % 5 != 0) holding = true
      in.valid.poke(holding.B); if (i < beats.size) poke(i)
      val fire = holding && in.ready.peekBoolean()
      val ready = c % 7 > 1; out.ready.poke(ready.B)
      held.foreach(v => { out.valid.expect(true.B); assert(byteSnapshot(out.bits) == v, "LZ byte output changed under stall") })
      if (out.valid.peekBoolean()) {
        if (ready) {
          assert(!ended, "byte after frameEnd")
          out.bits.frameStart.expect(observed.isEmpty.B)
          val word = out.bits.data.peek().litValue
          val n = out.bits.nBytes.peek().litValue.toInt
          assert(n >= 1 && n <= out.bits.data.getWidth / 8)
          (0 until n).foreach(lane => observed += ((word >> (8 * lane)) & 255).toInt)
          ended = out.bits.frameEnd.peekBoolean(); held = None
        } else held = Some(byteSnapshot(out.bits))
      }
      clock.step(); if (fire) { i += 1; holding = false }; c += 1
    }
    assert(c < 1000000 && i == beats.size && ended, "LZ timeout/input count/framing mismatch")
    result.bits.status.expect(StreamStatus.Success)
    result.bits.outputBytes(0).expect(observed.size.U)
    val r = resultSnapshot(result.bits)
    clock.step(8); result.valid.expect(true.B); assert(resultSnapshot(result.bits) == r)
    in.valid.poke(false.B); result.ready.poke(true.B); clock.step(); result.ready.poke(false.B)
    observed.toVector
  }

  for (codec <- Seq("lz4", "snappy"); dtype <- datatypes) {
    it should s"qualify $codec $dtype exact encoder and inverse with 4096 BYTE capacity" in {
      val bits = R90DatatypeProfiles.format(dtype).storageBits
      val sources = Seq(source(dtype, 64), source(dtype, 4096))
      def checkEncoded(encoded: Vector[Int], original: Vector[Int]): Unit = {
        assert(encoded.take(4) == (if (codec == "lz4") Vector('L', '4', 'I', '1') else Vector('S', 'N', 'I', '1')).map(_.toInt))
        assert(encoded.slice(4, 8) == Vector(bits, 0, 0, 0))
        assert(readLittle(encoded.slice(8, 16)) == original.size)
        assert(readLittle(encoded.slice(16, 24)) == encoded.size - 24)
        val decoded = if (codec == "lz4") Lz4Golden.decodeBlock(encoded.drop(24), original.size)
          else SnappyGolden.decodeRaw(encoded.drop(24))
        assert(decoded == original, "independent software inverse rejects encoder stored bits")
        if (original.size == 4096) assert(encoded.size < original.size, "repeated IEEE/integer patterns did not exercise LZ matching")
      }
      if (codec == "lz4") test(R90DatatypeProfiles.module(codec, dtype, "encoder").asInstanceOf[Lz4SimpleIntCompressor])
        .withAnnotations(annotations) { dut =>
          sources.zipWithIndex.foreach { case (s, i) => checkEncoded(runBytes(dut.clock, dut.reset,
            dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, s, s.size, i == 0), s) }
        }
      else test(R90DatatypeProfiles.module(codec, dtype, "encoder").asInstanceOf[SnappySimpleIntCompressor])
        .withAnnotations(annotations) { dut =>
          sources.zipWithIndex.foreach { case (s, i) => checkEncoded(runBytes(dut.clock, dut.reset,
            dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, s, s.size, i == 0), s) }
        }
      // Independent inverse streams include maximal literal runs and an
      // overlapping offset=4 copy, separate from this DUT encoder's choices.
      val overlap = Vector(0x80, 0xff, 0x00, 0x7f)
      val matchSource = Vector.fill(128)(overlap).flatten
      val inverseSources = sources :+ matchSource
      val inverseBytes = inverseSources.zipWithIndex.map { case (s, i) =>
        if (codec == "lz4") {
          val seqs = if (i == 2) Seq(Lz4Golden.Sequence(overlap, 4, 504), Lz4Golden.Sequence(overlap))
            else Seq(Lz4Golden.Sequence(s))
          Lz4Golden.wrap(bits, s.size, Lz4Golden.encodeBlock(seqs))
        } else {
          val records = if (i == 2) Seq(SnappyGolden.Literal(overlap)) ++
            Seq.fill(7)(SnappyGolden.Copy(2, 4, 64)) ++ Seq(SnappyGolden.Copy(2, 4, 60))
            else Seq(SnappyGolden.Literal(s))
          snappyWrap(bits, s.size, SnappyGolden.encodeRaw(records))
        }
      }
      if (codec == "lz4") test(R90DatatypeProfiles.module(codec, dtype, "decoder").asInstanceOf[Lz4SimpleIntDecompressor])
        .withAnnotations(annotations) { dut =>
          inverseBytes.zip(inverseSources).zipWithIndex.foreach { case ((b, s), i) =>
            assert(runBytes(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result,
              bits, b, s.size, i == 0) == s)
          }
        }
      else test(R90DatatypeProfiles.module(codec, dtype, "decoder").asInstanceOf[SnappySimpleIntDecompressor])
        .withAnnotations(annotations) { dut =>
          inverseBytes.zip(inverseSources).zipWithIndex.foreach { case ((b, s), i) =>
            assert(runBytes(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result,
              bits, b, s.size, i == 0) == s)
          }
        }
      R90Evidence.qualify(codec, dtype, getClass.getName,
        Seq(if (codec == "lz4") "Lz4Golden independent raw-block encoder/decoder" else "SnappyGolden independent raw-block encoder/decoder"),
        inverseSources.map(_.size / (bits / 8)),
        Seq("4096 BYTE frame capacity; typed stored-bit sourceFormat exact binding; ByteBeat transport commands count bytes and are unsigned",
          "Independent decoder validates DUT encoded payload; DUT inverse consumes independently generated literal and overlapping-match streams",
          "Includes signed extrema and IEEE +/-zero, subnormals, normal limits, +/-infinity, quiet/signaling/payload NaNs; stalls,8cycle result hold,inflight reset,repeated frames; no floating arithmetic claim"))
    }
  }
}
