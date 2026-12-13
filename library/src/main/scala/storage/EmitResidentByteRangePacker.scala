/*
 * ReMoZ | storage | EmitResidentByteRangePacker
 *
 * Emit a standalone, parameterized reader for a user-owned one-cycle byte RAM.
 * - Method: write.
 */

package modularhwcomp.storage

import chisel3.stage.ChiselStage
import java.nio.file.{Files, Paths, StandardOpenOption}
import java.nio.charset.StandardCharsets

/** Emit a standalone, parameterized reader for a user-owned one-cycle byte RAM. */
object EmitResidentByteRangePacker extends App {
  require(args.length == 3, "usage: EmitResidentByteRangePacker CAPACITY_BYTES WORD_BYTES NEW_DIRECTORY")
  val capacity = args(0).toInt
  val lanes = args(1).toInt
  require(capacity >= 2 && capacity <= (1 << 20) && lanes >= 1 && lanes <= 16)
  val dir = Paths.get(args(2)).toAbsolutePath.normalize
  require(!Files.exists(dir), "refusing to overwrite an existing export")
  Files.createDirectories(dir)
  (new ChiselStage).emitVerilog(new ResidentByteRangePacker(capacity, lanes), Array("--target-dir", dir.toString))
  def write(name: String, value: String): Unit = {
    Files.write(dir.resolve(name), value.getBytes(StandardCharsets.UTF_8), StandardOpenOption.CREATE_NEW)
    ()
  }
  write("files.f", "ResidentByteRangePacker.v\n")
  write("reader.json", s"""{"schema":"remoz.resident-byte-range.v1","top":"ResidentByteRangePacker","capacity_bytes":$capacity,"word_bytes":$lanes,"read_latency_cycles":1}""" + "\n")
}
