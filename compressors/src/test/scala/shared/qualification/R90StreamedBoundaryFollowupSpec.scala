/*
 * ReMoZ | shared / qualification | R90StreamedBoundaryFollowupSpec
 *
 * Exercise empty, partial and complete block boundaries.
 * - Use sample counts of 0, 1, 63, 64 and 65.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.blockdeltapack._
import modularhwcomp.pipelines.sparsemap._
import modularhwcomp.pipelines.quantizedsparsemap._
import modularhwcomp.pipelines.szx._
import modularhwcomp.testutil._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand

/** Additive boundary evidence, not a replacement for published routed tops. */
class R90StreamedBoundaryFollowupSpec extends R90SampleByteDriver {
  behavior of "R90 streamed empty and block-boundary follow-up"
  for (codec <- Seq("bdp", "spm", "qsm", "zxi1"); dtype <-
      (if (codec == "qsm" || codec == "zxi1") Seq("uint8", "uint32") else integers)) {
    it should s"check $codec $dtype counts0/1/63/64/65 on unchanged production graphs" in {
      val bits = R90DatatypeProfiles.format(dtype).storageBits
      val signed = dtype.startsWith("sint")
      val counts = Seq(0, 1, 63, 64, 65)
      val maximum = (BigInt(1) << bits) - 1
      val inputs = counts.map(n => Vector.tabulate(n)(i =>
        if (i % 3 == 0) maximum else if (i % 3 == 1) BigInt(0) else BigInt(1)))
      val bytes = inputs.map { v => codec match {
        case "bdp" => BlockDeltaPackGolden.header(bits, 64, v.size, signed) ++
          v.grouped(64).flatMap { block =>
            if (block.size == 1) Seq(1, 0) ++ (0 until bits / 8).map(
              lane => ((block.head >> (8 * lane)) & 255).toInt)
            else BlockDeltaPackGolden.block(block, bits, signed)
          }
        case "spm" => SparseMapGolden.compress(v, bits, 64, signed)
        case "qsm" => QuantizedSparseMapGolden.compress(v, bits, 64, 1)
        case _ => SzxSimpleIntGolden.compress(v, bits, 64, BigInt(1))
      }}
      val decoded = inputs.map(v => if (codec == "qsm")
        QuantizedSparseMapGolden.reconstructAdaptive(v, bits, 64, 1) else v)
      codec match {
        case "bdp" => test(new BlockDeltaPackCompressor(bits, 64, 4, signed))
          .withAnnotations(annotations) { dut =>
            inputs.zip(bytes).foreach { case (v, b) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed)
                  dut.io.cfg.bits.blockSize.poke(64.U) }, v, b, false)
            }
          }
        case "spm" => test(new SparseMapSimpleIntCompressor(bits, 64, 4))
          .withAnnotations(annotations) { dut =>
            inputs.zip(bytes).foreach { case (v, b) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed)
                  dut.io.cfg.bits.blockSize.poke(64.U) }, v, b, false)
            }
          }
        case "qsm" => test(new QuantizedSparseMapSimpleIntCompressor(bits, 64, 4, 8))
          .withAnnotations(annotations) { dut =>
            inputs.zip(bytes).foreach { case (v, b) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, false)
                  dut.io.cfg.bits.blockSize.poke(64.U); dut.io.cfg.bits.errorBound.poke(1.U) }, v, b, false)
            }
          }
        case _ => test(new SzxSimpleIntCompressor(bits, 64, 4, dividerEnableEarlyExit = true))
          .withAnnotations(annotations) { dut =>
            inputs.zip(bytes).foreach { case (v, b) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, false)
                  dut.io.cfg.bits.blockSize.poke(64.U); dut.io.cfg.bits.quantStep.poke(1.U) }, v, b, false)
            }
          }
      }
      codec match {
        case "bdp" => test(new BlockDeltaPackDecompressor(bits, 64, 4, signed))
          .withAnnotations(annotations) { dut =>
            bytes.zip(decoded).foreach { case (b, v) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, signed, b, v, false)
            }
          }
        case "spm" => test(new SparseMapSimpleIntDecompressor(bits, 64, 4))
          .withAnnotations(annotations) { dut =>
            bytes.zip(decoded).foreach { case (b, v) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, signed, b, v, false)
            }
          }
        case "qsm" => test(new QuantizedSparseMapSimpleIntDecompressor(bits, 64, 4, 4))
          .withAnnotations(annotations) { dut =>
            bytes.zip(decoded).foreach { case (b, v) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, false, b, v, false)
            }
          }
        case _ => test(new SzxSimpleIntDecompressor(bits, 64, 4))
          .withAnnotations(annotations) { dut =>
            bytes.zip(decoded).foreach { case (b, v) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, false, b, v, false)
            }
          }
      }
      R90Evidence.write(R90Evidence.campaign.resolve(s"functional/${codec}_$dtype/boundary_followup.json"),
        s"""{"schema":"r90_additive_functional_followup_v1","status":"PASS","codec_id":"$codec","datatype":"$dtype","test":"${getClass.getName}","source_epoch":"${R90Evidence.sourceEpoch}","tested_counts":[0,1,63,64,65],"encoder_block_counts":[0,1,1,1,2],"oracle":"Independent byte models and inverse input bytes","quant_step":${if (codec == "zxi1") 1 else 0},"error_bound":${if (codec == "qsm") 1 else 0},"notes":"Encoder frameStart/frameEnd/nBytes and result block counts; inverse frame markers and exact samples; stalls and held results; repeated empty/singleton/block-boundary frames. Existing PASS receipts/RTL are unchanged."}""" + "\n")
    }
  }
}
