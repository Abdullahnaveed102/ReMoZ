/*
 * ReMoZ | shared / common | SelectedProfileParameterBoundarySpec
 *
 * - Reject a non-4096 ALP FP32 frame command.
 * - Reject block size zero at the selected UInt16 BDP1 top.
 */

package modularhwcomp.pipelines

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import modularhwcomp.families.hpez.HpezFp32PredictiveFrontEnd16x16
import modularhwcomp.pipelines.alp.AlpFp32FrameCompressor4096
import modularhwcomp.pipelines.blockdeltapack.BlockDeltaPackCompressor
import modularhwcomp.pipelines.ccsds121.Ccsds121IntegerCompressor
import modularhwcomp.pipelines.quantizedsparsemap.QuantizedSparseMapSimpleIntCompressor
import modularhwcomp.pipelines.sparsemap.SparseMapSimpleIntCompressor
import modularhwcomp.pipelines.sperr.SperrFp32PweCompressor256
import modularhwcomp.pipelines.szp.SzpFp32Compressor
import modularhwcomp.pipelines.zfp.ZfpSimpleIntCompressor
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Selected-profile rejection checks for the publication correctness matrix.
  *
  * These tests deliberately stay at each advertised profile boundary. They do
  * not infer support from a lower-level primitive: every runtime configuration
  * is presented to the complete compressor top, except CCSDS-121's datatype
  * width, which is an elaboration-time parameter of that complete top.
  */
class SelectedProfileParameterBoundarySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "selected compressor profile parameter boundaries"

  private def expectUnsupported(result: modularhwcomp.protocol.FrameResult): Unit = {
    result.status.expect(StreamStatus.UnsupportedConfig)
    result.inputItems.expect(0.U)
    result.outputItems(0).expect(0.U)
    result.outputBytes(0).expect(0.U)
    result.blockCount.expect(0.U)
  }

  it should "reject a non-4096 ALP FP32 frame command" in {
    test(new AlpFp32FrameCompressor4096) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 201, 4095, 4095,
        elementBits = 32, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject block size zero at the selected UInt16 BDP1 top" in {
    test(new BlockDeltaPackCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 202, 4, 4,
        elementBits = 16, signed = false)
      dut.io.cfg.bits.blockSize.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject a nonstandard CCSDS-121 integer width at elaboration" in {
    assertThrows[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new Ccsds121IntegerCompressor(24))
    }
  }

  it should "reject a non-positive HPEZ level bound before accepting samples" in {
    test(new HpezFp32PredictiveFrontEnd16x16) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.config.bits.frameId.poke(203.U)
      val valid = BigInt(java.lang.Double.doubleToRawLongBits(0.001))
      dut.io.config.bits.levelErrorBoundBits.zipWithIndex.foreach {
        case (bound, index) => bound.poke((if (index == 2) BigInt(0) else valid).U)
      }
      dut.io.config.valid.poke(true.B)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.in.ready.expect(false.B)
    }
  }

  it should "reject zero error bound at the selected UInt16 QSM1 top" in {
    test(new QuantizedSparseMapSimpleIntCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4,
      parallelLanes = 8)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 204, 4, 4,
        elementBits = 16, signed = false)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.bits.errorBound.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject zero PWE at the selected SPERR FP32 top" in {
    test(new SperrFp32PweCompressor256) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(205.U)
      dut.io.cfg.bits.pweBits.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject block size zero at the selected UInt16 SPM1 top" in {
    test(new SparseMapSimpleIntCompressor(
      sampleBits = 16, maxBlockSize = 64, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 206, 4, 4,
        elementBits = 16, signed = false)
      dut.io.cfg.bits.blockSize.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject zero absolute error bound at the selected SZp FP32 top" in {
    test(new SzpFp32Compressor(
      maxFrameSamples = 4096, outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits.frame, 207, 4, 4,
        elementBits = 32, signed = false)
      dut.io.cfg.bits.errorBoundBits.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }

  it should "reject an unsigned command at the selected reversible zfp top" in {
    test(new ZfpSimpleIntCompressor(outBytes = 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 208, 4, 4,
        elementBits = 32, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      expectUnsupported(dut.io.result.bits)
    }
  }
}
