/*
 * ReMoZ | lz4 | Lz4SourceFormatBindingSpec
 *
 * - Reject a compressor command that disagrees with its bound width.
 * - Reject a decompressor command that disagrees with its bound width.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import modularhwcomp.testutil.{Lz4Golden, ProtocolTestUtils}
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Focused checks for the optional scalar-format binding on the complete LZ4
  * byte pipelines. Unbound instances deliberately retain their legacy command
  * behavior.
  */
class Lz4SourceFormatBindingSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4 source-format binding"

  private def sendCommand(
      bits: FrameCommand,
      valid: Bool,
      ready: Bool,
      clock: Clock,
      frameId: Int,
      inputItems: Int,
      sourceItems: Int,
      elementBits: Int
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      bits, frameId, inputItems, sourceItems, elementBits)
    valid.poke(true.B)
    var cycles = 0
    while (!ready.peek().litToBoolean && cycles < 20) {
      clock.step()
      cycles += 1
    }
    assert(ready.peek().litToBoolean, "configuration did not become ready")
    clock.step()
    valid.poke(false.B)
  }

  private def expectStatus(
      result: FrameResult,
      valid: Bool,
      clock: Clock,
      expected: StreamStatus.Type
  ): Unit = {
    var cycles = 0
    while (!valid.peek().litToBoolean && cycles < 20) {
      clock.step()
      cycles += 1
    }
    assert(valid.peek().litToBoolean, "terminal result was not produced")
    result.status.expect(expected)
  }

  it should "reject a compressor command that disagrees with its bound width" in {
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      tableEntries = 32,
      outBytes = 4,
      sourceFormat = Some(ScalarFormat.binary16)
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      sendCommand(
        dut.io.cfg.bits,
        dut.io.cfg.valid,
        dut.io.cfg.ready,
        dut.clock,
        frameId = 101,
        inputItems = 0,
        sourceItems = 0,
        elementBits = 8
      )
      expectStatus(
        dut.io.result.bits,
        dut.io.result.valid,
        dut.clock,
        StreamStatus.UnsupportedConfig
      )
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "reject a decompressor command that disagrees with its bound width" in {
    test(new Lz4SimpleIntDecompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      inBytes = 4,
      sourceFormat = Some(ScalarFormat.binary16)
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      sendCommand(
        dut.io.cfg.bits,
        dut.io.cfg.valid,
        dut.io.cfg.ready,
        dut.clock,
        frameId = 102,
        inputItems = 25,
        sourceItems = 0,
        elementBits = 8
      )
      expectStatus(
        dut.io.result.bits,
        dut.io.result.valid,
        dut.clock,
        StreamStatus.UnsupportedConfig
      )
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "preserve the unbound compressor byte-domain behavior" in {
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      tableEntries = 32,
      outBytes = 4
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      sendCommand(
        dut.io.cfg.bits,
        dut.io.cfg.valid,
        dut.io.cfg.ready,
        dut.clock,
        frameId = 103,
        inputItems = 0,
        sourceItems = 0,
        elementBits = 8
      )

      val output = ArrayBuffer.empty[Int]
      var done = false
      var cycles = 0
      while (!done && cycles < 2000) {
        if (dut.io.out.valid.peek().litToBoolean) {
          val data = dut.io.out.bits.data.peek().litValue
          val count = dut.io.out.bits.nBytes.peek().litValue.toInt
          (0 until count).foreach { lane =>
            output += ((data >> (8 * lane)) & 0xff).toInt
          }
        }
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.status.expect(StreamStatus.Success)
          done = true
        }
        if (!done) dut.clock.step()
        cycles += 1
      }

      assert(done, "unbound byte-domain compressor did not complete")
      val expected = Lz4Golden.wrap(
        8,
        0,
        Lz4Golden.encodeBlock(Seq(Sequence(Vector.empty)))
      )
      assert(output.toVector == expected)
    }
  }

  it should "preserve the unbound decompressor byte-domain behavior" in {
    test(new Lz4SimpleIntDecompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      inBytes = 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true
    )) { dut =>
      val source = Vector(0x5a)
      val file = Lz4Golden.wrap(
        8,
        source.size,
        Lz4Golden.encodeBlock(Seq(Sequence(source)))
      )

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      sendCommand(
        dut.io.cfg.bits,
        dut.io.cfg.valid,
        dut.io.cfg.ready,
        dut.clock,
        frameId = 104,
        inputItems = file.size,
        sourceItems = source.size,
        elementBits = 8
      )

      val output = ArrayBuffer.empty[Int]
      var sent = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 2000) {
        val offer = sent < file.size
        val count = if (offer) math.min(4, file.size - sent) else 0
        val data = (0 until count).foldLeft(BigInt(0)) {
          case (value, lane) =>
            value | (BigInt(file(sent + lane)) << (8 * lane))
        }

        dut.io.in.valid.poke(offer.B)
        if (offer) {
          ProtocolTestUtils.pokeByteBeat(
            dut.io.in.bits,
            data,
            count,
            start = sent == 0,
            end = sent + count == file.size
          )
        }

        val inputFire = offer && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          output += dut.io.out.bits.data.peek().litValue.toInt
        }
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.status.expect(StreamStatus.Success)
          done = true
        }
        if (!done) {
          dut.clock.step()
          if (inputFire) sent += count
        }
        cycles += 1
      }

      assert(done, "unbound byte-domain decompressor did not complete")
      assert(sent == file.size)
      assert(output.toVector == source)
    }
  }

  it should "reject unsupported bound storage widths during elaboration" in {
    val unsupportedFormat = ScalarFormat.Opaque(24, "test.unsupported-width")
    val compressorFailure = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new Lz4SimpleIntCompressor(
        maxFrameBytes = 64,
        tokenLiteralBytes = 8,
        tableEntries = 32,
        outBytes = 4,
        sourceFormat = Some(unsupportedFormat)
      ))
    }
    assert(compressorFailure.getMessage.contains(
      "supports 8, 16, 32, or 64 stored bits"))

    val decompressorFailure = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new Lz4SimpleIntDecompressor(
        maxFrameBytes = 64,
        tokenLiteralBytes = 8,
        inBytes = 4,
        sourceFormat = Some(unsupportedFormat)
      ))
    }
    assert(decompressorFailure.getMessage.contains(
      "supports 8, 16, 32, or 64 stored bits"))
  }
}
