/*
 * ReMoZ | shared / qualification | R90HuffmanIntegerProfilesSpec
 *
 * Test BOH and PEH on frames of 4,096 integer samples.
 * - Compare complete encoded bytes and reconstructed samples with the reference.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.blockoffsethuffman._
import modularhwcomp.pipelines.predictiveescapehuffman._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import scala.sys.process._

/** Production-depth complete byte-oracle tests for all ten additional profiles. */
class R90HuffmanIntegerProfilesSpec extends R90SampleByteDriver {
  behavior of "R90 production-depth Huffman independent-oracle gates"

  private def oracle(codec: String, bits: Int, signed: Boolean, samples: Vector[BigInt]): (Vector[Int], Vector[BigInt]) = {
    val lines = Process(Seq("python3", "../evaluation/scripts/r90_profile_oracles.py",
      codec, bits.toString, (if (signed) "1" else "0"), samples.mkString(","))).!!.trim.split("\n")
    require(lines.length == 2)
    (lines(0).split(",").map(_.toInt).toVector,
      lines(1).split(",").map(BigInt(_)).toVector)
  }

  for (codec <- Seq("boh", "peh"); dtype <- integers) {
    it should s"qualify $codec $dtype complete encoder and inverse at 4096 samples" in {
      val bits = R90DatatypeProfiles.format(dtype).storageBits
      val signed = dtype.startsWith("sint")
      val mask = (BigInt(1) << bits) - 1
      val sign = BigInt(1) << (bits - 1)
      val compressed = Vector.tabulate(4096) { i =>
        if (codec == "boh") (if (signed) sign else mask - 15) + (i % 2)
        else ((if (signed) sign else BigInt(0)) + (i % 61)) & mask
      }
      val extreme = Vector.tabulate(129) { i =>
        val edge = Vector(BigInt(0), mask, sign, sign - 1, BigInt(1), mask - 1)
        if (i < edge.size) edge(i) else (BigInt(i) * 197 + 101) & mask
      }
      val sources = Seq(extreme, compressed)
      val independent = sources.map(s => oracle(codec, bits, signed, s))
      if (codec == "boh") {
        test(R90DatatypeProfiles.module(codec, dtype, "encoder").asInstanceOf[BlockOffsetHuffmanCompressor])
          .withAnnotations(annotations) { dut =>
            sources.zip(independent).zipWithIndex.foreach { case ((v, (bytes, _)), i) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.blockSize.poke(64.U) },
                v, bytes, i == 0)
            }
          }
        test(R90DatatypeProfiles.module(codec, dtype, "decoder").asInstanceOf[BlockOffsetHuffmanDecompressor])
          .withAnnotations(annotations) { dut =>
            independent.zipWithIndex.foreach { case ((bytes, decoded), i) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, signed, bytes, decoded, i == 0, 901)
            }
          }
      } else {
        test(R90DatatypeProfiles.module(codec, dtype, "encoder").asInstanceOf[PredictiveEscapeHuffmanCompressorAddressed])
          .withAnnotations(annotations) { dut =>
            sources.zip(independent).zipWithIndex.foreach { case ((v, (bytes, _)), i) =>
              runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready,
                dut.io.in, dut.io.out, dut.io.result,
                () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.errorBound.poke(1.U); dut.io.cfg.bits.restartInterval.poke(64.U) },
                v, bytes, i == 0, expectedBlocks = 0)
            }
          }
        test(R90DatatypeProfiles.module(codec, dtype, "decoder").asInstanceOf[PredictiveEscapeHuffmanDecompressorAddressed])
          .withAnnotations(annotations) { dut =>
            independent.zipWithIndex.foreach { case ((bytes, decoded), i) =>
              runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out,
                dut.io.result, bits, signed, bytes, decoded, i == 0, 901)
            }
          }
      }
      R90Evidence.qualify(codec, dtype, getClass.getName,
        Seq(s"evaluation/scripts/${if (codec == "boh") "block_offset_huffman" else "predictive_escape_huffman"}_reference.py"),
        sources.map(_.size), Seq("Exact production4096sample graphs; independent encoder and inverse byte oracle; raw/compressed decisions; signed numeric extremes; source/output/result stalls; midframe reset; repeated frames"))
    }
  }
}
