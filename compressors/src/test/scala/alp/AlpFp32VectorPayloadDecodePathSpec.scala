/*
 * ReMoZ | alp | AlpFp32VectorPayloadDecodePathSpec
 *
 * - Decode exact decimal and ALP-RD vector bytes under stalls.
 * - Reject a duplicate ALP-RD exception position.
 */

package modularhwcomp.formats.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

private object AlpFp32VectorPayloadDecodePathSpecData {
  final case class Record(
      encoded: Long = 0L,
      right: Long = 0L,
      index: Int = 0,
      exception: Boolean = false,
      side: Long = 0L)
}

class AlpFp32VectorPayloadDecodePathSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  import AlpFp32VectorPayloadDecodePathSpecData.Record

  behavior of "AlpFp32VectorPayloadDecodePath"

  private def packLsb(values: Vector[Long], width: Int): Vector[Int] = {
    if (width == 0) return Vector.empty
    val mask = (1L << width) - 1L
    val out = Vector.newBuilder[Int]
    var buffer = 0L
    var bits = 0
    values.foreach { value =>
      buffer |= (value & mask) << bits
      bits += width
      while (bits >= 8) {
        out += (buffer & 0xffL).toInt
        buffer >>>= 8
        bits -= 8
      }
    }
    if (bits != 0) out += (buffer & 0xffL).toInt
    out.result()
  }

  private def decimalRecords: Vector[Record] =
    Vector.tabulate(1024) { position =>
      val exception = position % 257 == 0
      val signed = position % 11 - 5
      Record(
        encoded = if (exception) 0L else signed.toLong & 0xffffffffL,
        exception = exception,
        side = if (exception) 0x7fc00000L + position else 0L)
    }

  private def decimalBytes(records: Vector[Record]): Vector[Int] = {
    val deltas = records.map { record =>
      val normalized = if (record.exception) -4 else record.encoded.toInt
      (normalized + 5).toLong
    }
    val sides = records.zipWithIndex.flatMap {
      case (record, position) if record.exception =>
        Vector(
          position & 0xff,
          (position >> 8) & 0xff,
          (record.side & 0xff).toInt,
          ((record.side >> 8) & 0xff).toInt,
          ((record.side >> 16) & 0xff).toInt,
          ((record.side >> 24) & 0xff).toInt)
      case _ => Vector.empty
    }
    Vector(7, 8, 4, 0, 0xfb, 0xff, 0xff, 0xff, 4, 0) ++
      packLsb(deltas, 4) ++ sides
  }

  private def rdRecords: Vector[Record] =
    Vector.tabulate(1024) { position =>
      val exception = position % 257 == 0
      Record(
        right = (position * 17L) & ((1L << 23) - 1L),
        index = if (exception) 2 else position & 1,
        exception = exception,
        side = if (exception) 124L else 0L)
    }

  private def rdBytes(records: Vector[Record]): Vector[Int] = {
    val sides = records.zipWithIndex.flatMap {
      case (record, position) if record.exception =>
        Vector(
          position & 0xff,
          (position >> 8) & 0xff,
          (record.side & 0xff).toInt,
          ((record.side >> 8) & 0xff).toInt)
      case _ => Vector.empty
    }
    Vector(4, 0) ++
      packLsb(records.map(_.right), 23) ++
      packLsb(records.map(_.index.toLong), 1) ++ sides
  }

  private def pokeConfig(
      dut: AlpFp32VectorPayloadDecodePath,
      schemeRd: Boolean): Unit = {
    dut.io.cfg.bits.frameId.poke(27.U)
    dut.io.cfg.bits.vectorIndex.poke((if (schemeRd) 2 else 1).U)
    dut.io.cfg.bits.schemeRd.poke(schemeRd.B)
    dut.io.cfg.bits.rightBitWidth.poke((if (schemeRd) 23 else 0).U)
    dut.io.cfg.bits.leftBitWidth.poke((if (schemeRd) 1 else 0).U)
    dut.io.cfg.bits.dictionarySize.poke((if (schemeRd) 2 else 0).U)
    for (index <- 0 until 8) {
      val value =
        if (schemeRd && index == 0) 126
        else if (schemeRd && index == 1) 125
        else 0
      dut.io.cfg.bits.dictionary(index).poke(value.U)
    }
    dut.io.cfg.bits.isValid.poke(true.B)
    dut.io.cfg.bits.inputFrameStart.poke(true.B)
    dut.io.cfg.bits.inputFrameEnd.poke(true.B)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBytes(
      dut: AlpFp32VectorPayloadDecodePath,
      bytes: Vector[Int]): Unit = {
    var index = 0
    var cycle = 0
    while (index < bytes.size) {
      val offer = cycle % 7 != 3
      dut.io.in.valid.poke(offer.B)
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      val take = offer && dut.io.in.ready.peek().litToBoolean
      dut.clock.step()
      if (take) index += 1
      cycle += 1
      assert(cycle < 100000)
    }
    dut.io.in.valid.poke(false.B)
  }

  private def runCase(
      dut: AlpFp32VectorPayloadDecodePath,
      schemeRd: Boolean,
      records: Vector[Record],
      bytes: Vector[Int]): Unit = {
    pokeConfig(dut, schemeRd)
    sendBytes(dut, bytes)

    var position = 0
    var cycle = 0
    while (position < 1024) {
      val ready = cycle % 11 != 4
      dut.io.out.ready.poke(ready.B)
      val take = ready && dut.io.out.valid.peek().litToBoolean
      if (take) {
        val record = records(position)
        dut.io.out.bits.schemeRd.expect(schemeRd.B)
        dut.io.out.bits.encodedBits.expect(
          (if (schemeRd || record.exception) 0L else record.encoded).U)
        dut.io.out.bits.rightBits.expect(
          (if (schemeRd) record.right else 0L).U)
        dut.io.out.bits.dictionaryIndex.expect(
          (if (schemeRd) record.index else 0).U)
        dut.io.out.bits.needsSide.expect(record.exception.B)
        dut.io.out.bits.sideBits.expect(
          (if (record.exception) record.side else 0L).U)
        dut.io.out.bits.frameStart.expect((position == 0).B)
        dut.io.out.bits.frameEnd.expect((position == 1023).B)
        dut.io.out.bits.isValid.expect(true.B)
      }
      dut.clock.step()
      if (take) position += 1
      cycle += 1
      assert(cycle < 100000)
    }

    while (!dut.io.result.valid.peek().litToBoolean) {
      dut.clock.step()
      cycle += 1
      assert(cycle < 100100)
    }
    dut.io.result.bits.frameId.expect(27.U)
    dut.io.result.bits.vectorIndex.expect((if (schemeRd) 2 else 1).U)
    dut.io.result.bits.byteCount.expect(bytes.size.U)
    dut.io.result.bits.committed.expect(true.B)
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  it should "decode exact decimal and ALP-RD vector bytes under stalls" in {
    test(new AlpFp32VectorPayloadDecodePath)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val decimal = decimalRecords
      runCase(dut, schemeRd = false, decimal, decimalBytes(decimal))
      val rd = rdRecords
      runCase(dut, schemeRd = true, rd, rdBytes(rd))
    }
  }

  it should "reject a duplicate ALP-RD exception position" in {
    test(new AlpFp32VectorPayloadDecodePath)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val records = rdRecords
      val valid = rdBytes(records)
      val sideStart = 2 + (1024 * 23 + 7) / 8 + (1024 + 7) / 8
      val corrupt = valid.updated(sideStart + 4, valid(sideStart))
        .updated(sideStart + 5, valid(sideStart + 1))
      pokeConfig(dut, schemeRd = true)

      var index = 0
      var cycle = 0
      while (!dut.io.result.valid.peek().litToBoolean) {
        dut.io.in.valid.poke((index < corrupt.size).B)
        if (index < corrupt.size) {
          dut.io.in.bits.data.poke(corrupt(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == corrupt.size - 1).B)
        }
        val take = index < corrupt.size &&
          dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (take) index += 1
        cycle += 1
        assert(cycle < 100000)
      }
      dut.io.result.bits.committed.expect(false.B)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.out.valid.expect(false.B)
    }
  }
}
