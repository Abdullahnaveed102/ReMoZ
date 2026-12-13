/*
 * ReMoZ | alp | AlpFp32VectorPayloadSerializerAddressedSpec
 *
 * - Match decimal and ALP-RD project vector bytes under stalls.
 */

package modularhwcomp.formats.alp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.families.alp.AlpFp32SelectedValue
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AlpFp32VectorPayloadSerializerAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {
  behavior of "AlpFp32VectorPayloadSerializerAddressed"

  private final case class Record(
      encoded: Long = 0L,
      right: Long = 0L,
      index: Int = 0,
      exception: Boolean = false,
      side: Long = 0L)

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
        encoded = if (exception) 0L
          else signed.toLong & 0xffffffffL,
        exception = exception,
        side = if (exception) 0x7fc00000L + position else 0L)
    }

  private def decimalExpected(records: Vector[Record]): Vector[Int] = {
    val header =
      Vector(7, 8, 4, 0, 0xfb, 0xff, 0xff, 0xff, 4, 0)
    val deltas = records.map { record =>
      val signed =
        if (record.exception) -4
        else record.encoded.toInt
      (signed + 5).toLong
    }
    val side = records.zipWithIndex.flatMap {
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
    header ++ packLsb(deltas, 4) ++ side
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

  private def rdExpected(records: Vector[Record]): Vector[Int] = {
    val side = records.zipWithIndex.flatMap {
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
      packLsb(records.map(_.index.toLong), 1) ++
      side
  }

  private def pokeRecord(
      target: AlpFp32SelectedValue,
      record: Record,
      position: Int,
      schemeRd: Boolean): Unit = {
    target.schemeRd.poke(schemeRd.B)
    target.encodedBits.poke(record.encoded.U)
    target.rightBits.poke(record.right.U)
    target.dictionaryIndex.poke(record.index.U)
    target.needsSide.poke(record.exception.B)
    target.sideBits.poke(record.side.U)
    target.frameStart.poke((position == 0).B)
    target.frameEnd.poke((position == 1023).B)
    target.isValid.poke(true.B)
  }

  private def issueCommand(
      dut: AlpFp32VectorPayloadSerializerAddressed,
      schemeRd: Boolean): Unit = {
    dut.io.command.bits.frameId.poke(27.U)
    dut.io.command.bits.vectorIndex.poke((if (schemeRd) 2 else 1).U)
    dut.io.command.bits.artifactAvailable.poke(true.B)
    val meta = dut.io.command.bits.metadata
    meta.schemeRd.poke(schemeRd.B)
    meta.factor.poke((if (schemeRd) 0 else 7).U)
    meta.exponent.poke((if (schemeRd) 0 else 8).U)
    meta.rightBitWidth.poke((if (schemeRd) 23 else 0).U)
    meta.leftBitWidth.poke((if (schemeRd) 1 else 0).U)
    meta.dictionarySize.poke((if (schemeRd) 2 else 0).U)
    for (index <- 0 until 8) {
      val value =
        if (schemeRd && index == 0) 126
        else if (schemeRd && index == 1) 125
        else 0
      meta.dictionary(index).poke(value.U)
    }
    meta.replacementBits.poke(
      (if (schemeRd) 0L else ((-4L) & 0xffffffffL)).U)
    meta.baseBits.poke(
      (if (schemeRd) 0L else ((-5L) & 0xffffffffL)).U)
    meta.bitWidth.poke((if (schemeRd) 0 else 4).U)
    meta.exceptionCount.poke(4.U)
    meta.sampleCount.poke(1024.U)
    meta.isValid.poke(true.B)
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)
  }

  private def runCase(
      dut: AlpFp32VectorPayloadSerializerAddressed,
      schemeRd: Boolean,
      records: Vector[Record],
      expected: Vector[Int]): Unit = {
    issueCommand(dut, schemeRd)
    var pendingResponse: Option[Int] = None
    val observed = Vector.newBuilder[Int]
    var observedCount = 0
    var cycle = 0

    while (!dut.io.result.valid.peek().litToBoolean) {
      pendingResponse match {
        case Some(position) =>
          pokeRecord(
            dut.io.readOut.bits.value,
            records(position),
            position,
            schemeRd)
          dut.io.readOut.bits.position.poke(position.U)
          dut.io.readOut.valid.poke(true.B)
        case None =>
          dut.io.readOut.valid.poke(false.B)
      }

      val outputReady = cycle % 7 != 2
      dut.io.out.ready.poke(outputReady.B)
      val takeOutput =
        outputReady && dut.io.out.valid.peek().litToBoolean
      if (takeOutput) {
        val byte = dut.io.out.bits.data.peek().litValue.toInt
        observed += byte
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((observedCount == 0).B)
        dut.io.out.bits.frameEnd.expect(
          (observedCount == expected.size - 1).B)
        observedCount += 1
      }

      val takeResponse =
        pendingResponse.nonEmpty &&
          dut.io.readOut.ready.peek().litToBoolean
      val takeRequest =
        dut.io.read.valid.peek().litToBoolean &&
          dut.io.read.ready.peek().litToBoolean
      val requestedPosition =
        if (takeRequest)
          Some(dut.io.read.bits.position.peek().litValue.toInt)
        else None
      if (takeRequest) {
        dut.io.read.bits.frameId.expect(27.U)
        dut.io.read.bits.vectorIndex.expect(
          (if (schemeRd) 2 else 1).U)
      }

      dut.clock.step()
      if (takeResponse) pendingResponse = None
      requestedPosition.foreach { position =>
        pendingResponse shouldBe None
        pendingResponse = Some(position)
      }

      cycle += 1
      assert(cycle < 100000)
    }

    pendingResponse shouldBe None
    observed.result() shouldBe expected
    dut.io.result.bits.frameId.expect(27.U)
    dut.io.result.bits.vectorIndex.expect(
      (if (schemeRd) 2 else 1).U)
    dut.io.result.bits.byteCount.expect(expected.size.U)
    dut.io.result.bits.committed.expect(true.B)
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.out.valid.expect(false.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    dut.io.command.ready.expect(true.B)
  }

  it should "match decimal and ALP-RD project vector bytes under stalls" in {
    test(new AlpFp32VectorPayloadSerializerAddressed)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.command.valid.poke(false.B)
      dut.io.read.ready.poke(true.B)
      dut.io.readOut.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val decimalInput = decimalRecords
      runCase(
        dut,
        schemeRd = false,
        decimalInput,
        decimalExpected(decimalInput))

      val rdInput = rdRecords
      runCase(
        dut,
        schemeRd = true,
        rdInput,
        rdExpected(rdInput))
    }
  }
}
