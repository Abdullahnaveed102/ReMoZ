/*
 * ReMoZ | infrastructure | AtomicFrameStore
 *
 * Typed Chisel parent interface to the same RTL protocol.
 * - Methods: emit, desiredName.
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util.{Decoupled, HasBlackBoxPath}
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest

/** Elaborate once outside the parent and pass this handle to any number of stores
  * using the same memory backend. Distinct implementation names allow both
  * choices to coexist in a single parent without conflicting source files.
  */
final class AtomicStoreFiles private (
    val memory: AtomicFrameStoreRtl.Memory,
    val capacity: Int,
    val scanPolicy: AtomicFrameStoreRtl.ScanPolicy,
    private val manifest: Vector[(Path, Vector[Byte])]) {
  private[infrastructure] def verifiedPaths: Vector[Path] = manifest.map { case (p, hash) =>
    require(Files.isRegularFile(p) && !Files.isSymbolicLink(p) &&
      AtomicStoreFiles.digest(p) == hash, "emitted atomic-store source changed: " + p)
    p
  }
}
object AtomicStoreFiles {
  private def digest(p: Path): Vector[Byte] =
    MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(p)).toVector
  def emit(memory: AtomicFrameStoreRtl.Memory, freshDirectory: Path): AtomicStoreFiles =
    emit(memory, freshDirectory, AtomicFrameStoreRtl.DefaultCapacity)
  def emit(memory: AtomicFrameStoreRtl.Memory, freshDirectory: Path, capacity: Int): AtomicStoreFiles =
    emit(memory,freshDirectory,capacity,AtomicFrameStoreRtl.FullScan)
  def emit(memory: AtomicFrameStoreRtl.Memory, freshDirectory: Path, capacity: Int, scanPolicy: AtomicFrameStoreRtl.ScanPolicy): AtomicStoreFiles = {
    val paths = AtomicFrameStoreRtl.emitComponent(memory, freshDirectory, capacity,scanPolicy)
    new AtomicStoreFiles(memory, capacity,scanPolicy,paths.map(p => p -> digest(p)))
  }
}

class StoreFrameCommand extends Bundle {
  val words = UInt(13.W) // legal transaction length: 1..4096
  val crc = UInt(32.W)   // expected little-endian final-word CRC32
}
class ProvisionalFrameWrite extends Bundle {
  val patch = Bool()
  val address = UInt(13.W) // preserve the invalid high bit; do not truncate to a RAM address
  val word = UInt(32.W)
}
class CommittedFrameWord extends Bundle {
  val word = UInt(32.W)
  val first = Bool()
  val last = Bool()
}
private[infrastructure] class AtomicStorePrimitive(files: AtomicStoreFiles) extends BlackBox with HasBlackBoxPath {
  override def desiredName: String = AtomicFrameStoreRtl.componentName(files.memory, files.capacity, files.scanPolicy)
  val io = IO(new Bundle {
    val clock = Input(Clock()); val reset = Input(Bool()); val cancel = Input(Bool())
    val start_valid = Input(Bool()); val start_ready = Output(Bool()); val start_words = Input(UInt(13.W)); val start_crc = Input(UInt(32.W))
    val wr_valid = Input(Bool()); val wr_ready = Output(Bool()); val wr_patch = Input(Bool()); val wr_addr = Input(UInt(13.W)); val wr_word = Input(UInt(32.W))
    val seal_valid = Input(Bool()); val seal_ready = Output(Bool())
    val out_valid = Output(Bool()); val out_ready = Input(Bool()); val out_word = Output(UInt(32.W)); val out_first = Output(Bool()); val out_last = Output(Bool())
    val status_valid = Output(Bool()); val status_ready = Input(Bool()); val status_ok = Output(Bool())
  })
  files.verifiedPaths.foreach(p => addPath(p.toString))
}
class AtomicFrameStoreIO extends Bundle {
    val cancel = Input(Bool())
    val command = Flipped(Decoupled(new StoreFrameCommand))
    val write = Flipped(Decoupled(new ProvisionalFrameWrite))
    val sealValid = Input(Bool()); val sealReady = Output(Bool())
    val output = Decoupled(new CommittedFrameWord)
    val status = Decoupled(Bool())
}
/** Typed Chisel parent interface to the same RTL protocol. Cancellation never
  * rolls back already-accepted output words. CRC is an integrity check, not authentication.
  */
class AtomicFrameStore(files: AtomicStoreFiles) extends Module {
  val io = IO(new AtomicFrameStoreIO)
  private val core = Module(new AtomicStorePrimitive(files))
  core.io.clock := clock; core.io.reset := reset.asBool; core.io.cancel := io.cancel
  core.io.start_valid := io.command.valid; io.command.ready := core.io.start_ready
  core.io.start_words := io.command.bits.words; core.io.start_crc := io.command.bits.crc
  core.io.wr_valid := io.write.valid; io.write.ready := core.io.wr_ready
  core.io.wr_patch := io.write.bits.patch; core.io.wr_addr := io.write.bits.address; core.io.wr_word := io.write.bits.word
  core.io.seal_valid := io.sealValid; io.sealReady := core.io.seal_ready
  io.output.valid := core.io.out_valid; core.io.out_ready := io.output.ready
  io.output.bits.word := core.io.out_word; io.output.bits.first := core.io.out_first; io.output.bits.last := core.io.out_last
  io.status.valid := core.io.status_valid; core.io.status_ready := io.status.ready; io.status.bits := core.io.status_ok
}
object EmitTypedAtomicFrameStore extends App {
  require(args.length >= 2 && args.length <= 4, "usage: EmitTypedAtomicFrameStore <memory-selector> <new-directory> [max-words [full|checkpoint-half]]")
  val arm = AtomicFrameStoreRtl.parse(args(0))
  val capacity = AtomicFrameStoreRtl.checkedCapacity(args.lift(2).fold(AtomicFrameStoreRtl.DefaultCapacity)(_.toInt))
  val scan = args.lift(3).fold[AtomicFrameStoreRtl.ScanPolicy](AtomicFrameStoreRtl.FullScan)(AtomicFrameStoreRtl.parseScan)
  val d = Files.createDirectory(Paths.get(args(1)).toAbsolutePath.normalize())
  val files = AtomicStoreFiles.emit(arm, d.resolve("sources"), capacity, scan)
  (new chisel3.stage.ChiselStage).emitVerilog(new AtomicFrameStore(files), Array("--target-dir", d.resolve("rtl").toString))
}
