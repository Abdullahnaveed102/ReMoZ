/*
 * ReMoZ | shared / qualification | EmitR90SharedAmdConsumerCorroboration
 *
 * Generate the codec wrappers that use the shared AMD Zstandard backend.
 * - Link the external RTL separately for simulation.
 */

package modularhwcomp.pipelines.qualification

import chisel3.RawModule
import chisel3.stage.ChiselStage
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import scala.jdk.CollectionConverters._
import modularhwcomp.pipelines.mgard._
import modularhwcomp.pipelines.hpez._

/** Additive current-source emission. No production emitter or old build is edited. */
object EmitR90SharedAmdConsumerCorroboration extends App {
  require(args.length == 1, "fresh R90 functional emission parent directory")
  private val expectedEpoch = "c6ae9ced5f14ae77836446dd9ea1d56ef984c400ed16b7f1659a29848d02033b"
  private val root = R90Evidence.root
  private val target = Paths.get(args(0)).toAbsolutePath.normalize()
  private val allowed = R90Evidence.campaign.resolve("functional/shared_amd_corrected_backend")
  require(target.startsWith(allowed) && target != allowed, "target must be a fresh R90 functional child")
  require(!Files.exists(target), "refusing an existing emission directory")
  private val before = R90Evidence.sourceEpoch
  require(before == expectedEpoch, s"unexpected production source epoch: $before")

  private def sha(path: Path): String = MessageDigest.getInstance("SHA-256")
    .digest(Files.readAllBytes(path)).map(b => f"${b & 255}%02x").mkString
  private def quote(s: String): String = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
  private def rel(path: Path): String = root.relativize(path.toAbsolutePath.normalize()).toString
  private def files(directory: Path, suffix: String): Vector[Path] = {
    val stream = Files.walk(directory)
    try stream.iterator().asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(suffix))
      .toVector.sortBy(_.toString) finally stream.close()
  }
  private val variants: Seq[(String, String, () => RawModule, String)] = Seq(
    ("mgard64", "encoder", () => new MgardFp32ZstdCompressor64, "mgard_fp32_zstd_compressor64"),
    ("mgard64", "decoder", () => new MgardFp32ZstdDecompressor64, "mgard_fp32_zstd_decompressor64"),
    ("mgard4096", "encoder", () => new MgardFp32BatchedZstdCompressor4096, "mgard_fp32_batched_zstd_compressor4096"),
    ("mgard4096", "decoder", () => new MgardFp32BatchedZstdDecompressor4096, "mgard_fp32_batched_zstd_decompressor4096"),
    ("hpez16x16", "encoder", () => new HpezFp32ZstdCompressor16x16, "hpez_fp32_zstd_compressor16x16"),
    ("hpez16x16", "decoder", () => new HpezFp32ZstdDecompressor16x16, "hpez_fp32_zstd_decompressor16x16"))
  private val records = variants.map { case (consumer, direction, factory, oldDirectory) =>
    val destination = target.resolve(s"$consumer/$direction")
    (new ChiselStage).emitVerilog(factory(), Array("--target-dir", destination.toString))
    val generated = files(destination, ".v")
    val old = root.resolve(s"hardware_modules_scala/build/$oldDirectory")
    val retained = files(old, ".v")
    require(generated.nonEmpty, s"no Verilog emitted: $consumer/$direction")
    val sameFileNames = generated.map(_.getFileName.toString).toSet == retained.map(_.getFileName.toString).toSet
    val entries = generated.map { path =>
      val prior = old.resolve(path.getFileName)
      val identical = Files.isRegularFile(prior) && sha(path) == sha(prior)
      s"""{"path":${quote(rel(path))},"bytes":${Files.size(path)},"sha256":${quote(sha(path))},"retained_path":${quote(rel(prior))},"retained_sha256":${if (Files.isRegularFile(prior)) quote(sha(prior)) else "null"},"identical_to_retained":$identical}"""
    }
    val allIdentical = sameFileNames && generated.forall(p => {
      val prior = old.resolve(p.getFileName)
      Files.isRegularFile(prior) && sha(p) == sha(prior)
    })
    println(s"R90_SHARED_EMISSION $consumer/$direction files=${generated.size} retained_byte_identical=$allIdentical")
    s"""{"consumer":${quote(consumer)},"direction":${quote(direction)},"same_verilog_file_names":$sameFileNames,"all_verilog_byte_identical_to_retained":$allIdentical,"files":[${entries.mkString(",")}] }"""
  }
  private val after = R90Evidence.sourceEpoch
  require(after == before, "production source epoch changed during emissions")
  private val production = files(root.resolve("hardware_modules_scala/src/main"), ".scala") :+
    root.resolve("hardware_modules_scala/build.sbt")
  private val sourceBindings = production.map(p =>
    s"""{"path":${quote(rel(p))},"bytes":${Files.size(p)},"sha256":${quote(sha(p))}}""")
  private val emitter = root.resolve("hardware_modules_scala/src/test/scala/modularhwcomp/pipelines/qualification/EmitR90SharedAmdConsumerCorroboration.scala")
  private val helper = root.resolve("hardware_modules_scala/src/test/scala/modularhwcomp/pipelines/qualification/R90Evidence.scala")
  private val receipt = s"""{"schema":"modularhwcomp.r90.shared-amd-current-source-emission.v1","generated_utc":${quote(java.time.Instant.now.toString)},"source_epoch":${quote(before)},"source_epoch_after":${quote(after)},"production_main_and_build_unchanged":true,"emitter_path":${quote(rel(emitter))},"emitter_sha256":${quote(sha(emitter))},"epoch_helper_sha256":${quote(sha(helper))},"production_source_bindings":[${sourceBindings.mkString(",")}],"emissions":[${records.mkString(",")}],"qualification_scope":"Emission and byte comparison only; external AMD backend must be explicitly selected. No physical/default promotion."}""" + "\n"
  R90Evidence.write(target.resolve("emission_receipt.json"), receipt)
  println(s"R90_SHARED_EMISSION_RECEIPT ${target.resolve("emission_receipt.json")}")
}
