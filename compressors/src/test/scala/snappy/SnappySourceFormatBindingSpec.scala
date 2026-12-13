/*
 * ReMoZ | snappy | SnappySourceFormatBindingSpec
 *
 * - Reject a compressor command with the wrong stored width.
 * - Reject an inverse command with the wrong stored width.
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

class SnappySourceFormatBindingSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Snappy source-format bindings"

  it should "reject a compressor command with the wrong stored width" in {
    test(new SnappySimpleIntCompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      tableEntries = 16,
      outBytes = 4,
      sourceFormat = Some(ScalarFormat.binary16))) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.result.ready.poke(false.B)

        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits,
          frameId = 301,
          inputItems = 4,
          sourceItems = 4,
          elementBits = 32)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
        dut.io.in.ready.expect(false.B)
      }
  }

  it should "reject an inverse command with the wrong stored width" in {
    test(new SnappySimpleIntDecompressor(
      maxFrameBytes = 64,
      tokenLiteralBytes = 8,
      inBytes = 4,
      sourceFormat = Some(ScalarFormat.binary16))) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.result.ready.poke(false.B)

        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits,
          frameId = 302,
          inputItems = 25,
          sourceItems = 4,
          elementBits = 32)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
        dut.io.in.ready.expect(false.B)
      }
  }
}
