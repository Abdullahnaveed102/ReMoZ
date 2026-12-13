/*
 * ReMoZ | shared / qualification | R90Evidence
 *
 * Campaign-only evidence; never overwrites older qualification artifacts.
 * - Methods: write, sourceEpoch, qualify.
 */

package modularhwcomp.pipelines.qualification

import chisel3.stage.ChiselStage
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.security.MessageDigest
import scala.jdk.CollectionConverters._

/** Campaign-only evidence; never overwrites older qualification artifacts. */
object R90Evidence {
  val root: Path = Paths.get("..").toAbsolutePath.normalize()
  val campaign: Path = root.resolve("evaluation/results/r90_datatype_expansion_20261008")
  private def quote(value: String): String = "\"" + value.replace("\\", "\\\\")
    .replace("\"", "\\\"").replace("\n", "\\n") + "\""
  private def sha(bytes: Array[Byte]): String = MessageDigest.getInstance("SHA-256")
    .digest(bytes).map(b => f"${b & 255}%02x").mkString
  private def rel(path: Path): String = root.relativize(path.toAbsolutePath.normalize()).toString
  def write(path: Path, contents: String): Unit = {
    Files.createDirectories(path.getParent)
    val tmp = path.resolveSibling(path.getFileName.toString + ".tmp")
    Files.write(tmp, contents.getBytes(UTF_8))
    Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
  }
  def sourceEpoch: String = {
    val tree = Files.walk(root.resolve("hardware_modules_scala/src/main"))
    val paths = try tree.iterator().asScala.filter(p => Files.isRegularFile(p) &&
      p.toString.endsWith(".scala")).toVector.sortBy(_.toString) finally tree.close()
    sha((paths.map(p => rel(p) + ":" + sha(Files.readAllBytes(p))) :+
      ("build.sbt:" + sha(Files.readAllBytes(root.resolve("hardware_modules_scala/build.sbt")))))
      .mkString("\n").getBytes(UTF_8))
  }
  private val tops = Map(
    "bdp" -> ("BlockDeltaPackCompressor", "BlockDeltaPackDecompressor"),
    "spm" -> ("SparseMapSimpleIntCompressor", "SparseMapSimpleIntDecompressor"),
    "qsm" -> ("QuantizedSparseMapSimpleIntCompressor", "QuantizedSparseMapSimpleIntDecompressor"),
    "zxi1" -> ("SzxSimpleIntCompressor", "SzxSimpleIntDecompressor"),
    "boh" -> ("BlockOffsetHuffmanCompressor", "BlockOffsetHuffmanDecompressor"),
    "peh" -> ("PredictiveEscapeHuffmanCompressorAddressed", "PredictiveEscapeHuffmanDecompressorAddressed"),
    "ccsds121" -> ("Ccsds121IntegerCompressor", "Ccsds121IntegerDecompressor"),
    "lz4" -> ("Lz4SimpleIntCompressor", "Lz4SimpleIntDecompressor"),
    "snappy" -> ("SnappySimpleIntCompressor", "SnappySimpleIntDecompressor"),
    "streamvbyte" -> ("StreamVByteSimpleIntCompressor", "StreamVByteSimpleIntDecompressor"),
    "sz3" -> ("Sz3Binary32AmdCompressedZstdCompressor", "Sz3Binary32AmdCompressedZstdDecompressor"))

  /** Called only after both directions and their independent oracle pass. */
  def qualify(codec: String, datatype: String, suite: String,
      oracle: Seq[String], testedCounts: Seq[Int], notes: Seq[String] = Seq.empty): Unit = {
    val bits = R90DatatypeProfiles.format(datatype).storageBits
    val profile = s"${codec}_${datatype}"
    val receiptPath = campaign.resolve(s"functional/$profile/receipt.json")
    // A published gate/RTL pair may already be routed. Never rewrite either
    // identity merely because the same profile is selected by a retry suite.
    if (Files.isRegularFile(receiptPath)) {
      require(new String(Files.readAllBytes(receiptPath), UTF_8).contains("\"status\":\"PASS\""))
      println(s"R90 ALREADY_QUALIFIED $profile (receipt and RTL unchanged)")
      return
    }
    val epoch = sourceEpoch
    val parameters = codec match {
      case "lz4" | "snappy" => s"""{"storage_bits":$bits,"max_frame_bytes":4096,"table_entries":4096,"token_literal_bytes":8,"codec_bytes":4,"production_storage":true,"source_format":${quote(datatype)},"command_count_domain":"bytes"}"""
      case "boh" => s"""{"sample_bits":$bits,"signed_data":${datatype.startsWith("sint")},"max_frame_samples":4096,"max_block_size":64,"encoder_max_leaves":${if (bits == 32) 32 else 128},"decoder_max_leaves":128,"max_code_bits":32,"codec_bytes":4,"explicit_block_ram":true,"parent_table_converter":true,"grouped_histogram":false,"iterative_histogram":true,"pipelined_histogram":true}"""
      case "peh" => s"""{"sample_bits":$bits,"signed_data":${datatype.startsWith("sint")},"max_frame_samples":4096,"max_code_entries":128,"max_code_bits":127,"codec_bytes":1,"explicit_block_ram":true,"mapper_quotient_bits_per_cycle":${if (bits == 16) 3 else 2}}"""
      case "streamvbyte" => """{"sample_bits":32,"max_values_per_frame":4096,"codec_bytes":4,"synchronous_storage":true,"explicit_block_ram":true}"""
      case "sz3" => """{"numeric_type":"ieee_binary32","max_samples":4096,"max_code_entries":49,"max_code_bits":16,"max_staged_bytes":32768,"backend":"pinned_amd_compressed_zstd","explicit_memories":true}"""
      case "ccsds121" => s"""{"sample_bits":$bits,"block_size":64,"max_blocks":64,"max_frame_samples":4096,"reference_sample_interval":1,"transport_bytes":1}"""
      case _ => s"""{"sample_bits":$bits,"signed_data":${datatype.startsWith("sint")},"max_block_size":64,"codec_bytes":4,"encoder_parallel_lanes":${if (codec == "qsm") 8 else 1},"decoder_parallel_lanes":${if (codec == "qsm") 4 else 1},"divider_early_exit":${codec == "zxi1"}}"""
    }
    val capacity = codec match {
      case "lz4" | "snappy" => s"""{"kind":"frame_bytes","bytes":4096,"samples":${4096 / (bits / 8)}}"""
      case "boh" | "peh" | "streamvbyte" | "sz3" => "{\"kind\":\"frame_samples\",\"samples\":4096}"
      case "ccsds121" => "{\"kind\":\"frame_samples\",\"samples\":4096,\"block_samples\":64,\"max_blocks\":64}"
      case _ => "{\"kind\":\"streamed_blocks\",\"block_samples\":64,\"frame_samples\":null}"
    }
    val emitted = Seq("encoder", "decoder").map { direction =>
      val target = campaign.resolve(s"rtl/$profile/$direction")
      Files.createDirectories(target)
      (new ChiselStage).emitVerilog(R90DatatypeProfiles.module(codec, datatype, direction),
        Array("--target-dir", target.toString))
      val top = if (direction == "encoder") tops(codec)._1 else tops(codec)._2
      val rtl = target.resolve(top + ".v")
      require(Files.isRegularFile(rtl), rtl.toString)
      val verilog = Files.list(target)
      val hashes = try verilog.iterator().asScala.filter(p => p.toString.endsWith(".v"))
        .toVector.sortBy(_.toString).map(p => s"""{"path":${quote(rel(p))},"sha256":${quote(sha(Files.readAllBytes(p)))}}""")
        finally verilog.close()
      val json = s"""{"rtl_path":${quote(rel(rtl))},"top_module":${quote(top)},"rtl_sha256":${quote(sha(Files.readAllBytes(rtl)))},"rtl_hashes":[${hashes.mkString(",")}],"status":"READY","additional_verilog_dirs":[],"emitter":"modularhwcomp.pipelines.qualification.EmitR90DatatypeProfile","clock":"clock","reset":"reset","flatten_hierarchy":"rebuilt"}"""
      quote(direction) + ":" + json
    }
    require(sourceEpoch == epoch, "production source changed during gate/emission")
    val receipt = s"""{"schema":"r90_functional_rtl_gate_v1","status":"PASS","codec_id":${quote(codec)},"datatype":${quote(datatype)},"source_epoch":${quote(epoch)},"completed_utc":${quote(java.time.Instant.now.toString)},"capacity":$capacity,"parameters":$parameters,"tested_counts":[${testedCounts.mkString(",")}],"tests":[${quote(suite)}],"oracles":[${oracle.map(quote).mkString(",")}],"directions":{${emitted.mkString(",")}},"notes":[${notes.map(quote).mkString(",")}]}""" + "\n"
    write(receiptPath, receipt)
    println(s"R90 QUEUE_READY $profile ${campaign.resolve(s"functional/$profile/receipt.json")}")
  }
}
