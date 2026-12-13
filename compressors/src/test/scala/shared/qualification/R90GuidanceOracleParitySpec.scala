/*
 * ReMoZ | shared / qualification | R90GuidanceOracleParitySpec
 *
 * Check the byte counts used to rank compressor profiles.
 * - Compare complete encodings with independent Scala models.
 * - Exercise 1, 64, 65 and 4,096 samples, including extreme values.
 */

package modularhwcomp.pipelines.qualification

import java.security.MessageDigest
import modularhwcomp.testutil._
import org.scalatest.flatspec.AnyFlatSpec
import scala.sys.process._

/** Pure software differential checks against the independent Scala byte models
  * already used to qualify the actual hardware. No RTL/physical tool is run.
  */
class R90GuidanceOracleParitySpec extends AnyFlatSpec {
  behavior of "R90 guidance exact-width independent oracle parity"
  private val python = """import json,sys
sys.path.insert(0,'..')
from evaluation.guidance.r90_measurements import measure
codec,datatype,raw=sys.argv[1:]
result=measure({'codec_id':codec,'hardware_datatype':datatype,'tested_single_frame_capacity':4096},bytes.fromhex(raw),datatype)
print(str(result['compressed_bytes'])+','+result['encoded_sha256'][0]+','+str(result['guaranteed_max_absolute_error']))
"""
  private def digest(bytes: Seq[Int]): String = MessageDigest.getInstance("SHA-256")
    .digest(bytes.map(_.toByte).toArray).map(b => f"${b & 255}%02x").mkString
  for (codec <- Seq("spm", "bdp", "qsm", "zxi1"); datatype <-
      (if (codec == "qsm" || codec == "zxi1") Seq("uint8", "uint32")
       else Seq("uint8", "sint8", "sint16", "uint32", "sint32"))) {
    it should s"match $codec $datatype complete bytes at1/64/65/4096 including extrema" in {
      val bits = if (datatype.endsWith("8")) 8 else if (datatype.endsWith("16")) 16 else 32
      val signed = datatype.startsWith("sint")
      val maximum = (BigInt(1) << bits) - 1
      val edges = Vector(BigInt(0), maximum, BigInt(1), maximum - 1,
                         BigInt(1) << (bits - 1), (BigInt(1) << (bits - 1)) - 1)
      for (count <- Seq(1, 64, 65, 4096)) {
        val values = Vector.tabulate(count)(i => if (i % 64 < 24) BigInt(0) else edges(i % edges.size))
        val expected: Seq[Int] = codec match {
          case "spm" => SparseMapGolden.compress(values, bits, 64, signed)
          case "bdp" => BlockDeltaPackGolden.header(bits, 64, count, signed) ++
            values.grouped(64).flatMap { block =>
              if (block.size == 1) Seq(1, 0) ++ (0 until bits / 8).map(
                lane => ((block.head >> (8 * lane)) & 255).toInt)
              else BlockDeltaPackGolden.block(block, bits, signed)
            }
          case "qsm" => QuantizedSparseMapGolden.compress(values, bits, 64, 1)
          case _ => SzxSimpleIntGolden.compress(values, bits, 64, BigInt(1))
        }
        val raw = values.flatMap(v => (0 until bits / 8).map(l => ((v >> (8 * l)) & 255).toInt))
        val hex = raw.map(v => f"$v%02x").mkString
        val output = Seq("python3", "-c", python, codec, datatype, hex).!!.trim.split(",")
        assert(output.length == 3)
        assert(output(0).toInt == expected.size, s"$codec $datatype count$count frame size differs")
        assert(output(1) == digest(expected), s"$codec $datatype count$count complete frame bytes differ")
        assert(output(2).toInt == (if (codec == "qsm") 1 else 0))
      }
    }
  }
}
