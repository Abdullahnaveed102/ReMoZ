/*
 * ReMoZ | shared / qualification | R90ZxiLosslessFollowupSpec
 *
 * Check the lossless ZXI1 profile.
 * - Set the runtime quantization step to one and compare reconstructed values.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.szx._
import modularhwcomp.testutil.SzxSimpleIntGolden
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand

/** Additive evidence: ZXI1's runtime step-one publication profile is lossless.
  * Initial R90 bounded-step receipts and their routed RTL remain immutable.
  */
class R90ZxiLosslessFollowupSpec extends R90SampleByteDriver {
  behavior of "R90 ZXI1 exact step-one follow-up"
  for (dtype <- Seq("uint8", "uint32")) {
    it should s"prove $dtype lossless step1 and bounded step3 on the same production graph" in {
      val bits = R90DatatypeProfiles.format(dtype).storageBits
      val inputs = Seq(values(bits, 65), values(bits, 4096))
      for (step <- Seq(BigInt(1), BigInt(3))) {
        val bytes = inputs.map(v => SzxSimpleIntGolden.compress(v, bits, 64, step))
        val expected = inputs.map(v => SzxSimpleIntGolden.reconstruct(v, bits, 64, step))
        if (step == 1) assert(expected == inputs)
        test(new SzxSimpleIntCompressor(bits, 64, 4, dividerEnableEarlyExit = true))
          .withAnnotations(annotations) { dut =>
            inputs.zip(bytes).zipWithIndex.foreach { case ((v, b), i) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed = false)
                  dut.io.cfg.bits.blockSize.poke(64.U); dut.io.cfg.bits.quantStep.poke(step.U) }, v, b, i == 0)
            }
          }
        test(new SzxSimpleIntDecompressor(bits, 64, 4)).withAnnotations(annotations) { dut =>
          bytes.zip(expected).zipWithIndex.foreach { case ((b, v), i) =>
            runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
              dut.io.result, bits, signed = false, b, v, i == 0)
          }
        }
      }
      R90Evidence.write(R90Evidence.campaign.resolve(s"functional/zxi1_$dtype/lossless_followup.json"),
        s"""{"schema":"r90_additive_functional_followup_v1","status":"PASS","codec_id":"zxi1","datatype":"$dtype","test":"${getClass.getName}","source_epoch":"${R90Evidence.sourceEpoch}","quant_steps":[1,3],"tested_counts":[65,4096],"lossless_execution":true,"oracle":"SzxSimpleIntGolden byte encoder and independent inverse","notes":"Exact unchanged production64block tops; framing/counts/stalls/result holds/inflightreset; original PASS receipt and RTL are not overwritten"}""" + "\n")
    }
  }
}
