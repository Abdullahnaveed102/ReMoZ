/*
 * ReMoZ | infrastructure | AtomicFrameStoreRtl
 *
 * Explicit implementation choice for the same 1..4096-word atomic commit protocol.
 * - Methods: parse, parseScan, controllerRtl.
 */

package modularhwcomp.infrastructure

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import scala.io.Source
import chisel3.stage.ChiselStage

/** Explicit implementation choice for the same 1..4096-word atomic commit protocol.
  * The memory choice does not change a codec's format, parent control, or default implementation.
  * The emitted AtomicFrameWordStore is suitable for direct RTL instantiation.
  */
object AtomicFrameStoreRtl {
  sealed trait Memory { def id: String }
  case object Inferred extends Memory { val id = "inferred" }
  case object SingleAddress extends Memory { val id = "inferred-1r1w" }
  case object Distributed extends Memory { val id = "distributed-1r1w" }
  case object Public1R1W extends Memory { val id = "public-1r1w" }
  val choices: Vector[Memory] = Vector(Inferred, Public1R1W, SingleAddress, Distributed)
  def parse(id: String): Memory = choices.find(_.id == id).getOrElse(
    throw new IllegalArgumentException("unknown memory '" + id + "'; expected " + choices.map(_.id).mkString(", ")))
  sealed trait ScanPolicy { def id: String }
  case object FullScan extends ScanPolicy { val id = "full" }
  case object CheckpointHalf extends ScanPolicy { val id = "checkpoint-half" }
  def parseScan(s: String): ScanPolicy = Seq(FullScan, CheckpointHalf).find(_.id == s)
    .getOrElse(throw new IllegalArgumentException("unknown scan policy; expected full or checkpoint-half"))

  private val canonicalName = "AtomicFrameWordStore"
  val DefaultCapacity = 4096
  private[infrastructure] def checkedCapacity(words: Int): Int = {
    require(words >= 1 && words <= DefaultCapacity, "atomic store capacity must be 1..4096 words")
    words
  }
  private[infrastructure] def componentName(memory: Memory): String = memory match {
    case Inferred => canonicalName + "_Inferred"
    case SingleAddress => canonicalName + "_SingleAddress"
    case Distributed => canonicalName + "_Distributed"
    case Public1R1W => canonicalName + "_Public1R1W"
  }
  private[infrastructure] def componentName(memory: Memory, capacity: Int): String =
    componentName(memory) + (if (capacity == DefaultCapacity) "" else "_D" + checkedCapacity(capacity))
  private[infrastructure] def componentName(memory: Memory, capacity: Int, scan: ScanPolicy): String =
    componentName(memory, capacity) + (if (scan == CheckpointHalf) "_HalfScan" else "")
  private val template = "/modularhwcomp/store/AtomicFrameWordStore.v.in"

  def controllerRtl(memory: Memory): String = controllerRtl(memory, canonicalName, DefaultCapacity, FullScan)
  private def controllerRtl(memory: Memory, name: String, capacity: Int, policy: ScanPolicy): String = {
    checkedCapacity(capacity)
    // Even a logical one-word store uses a legal primitive address width.
    // The command and write ports stay 13 bits: reject a bad extent or
    // address before narrowing it to the physical RAM port.
    val depth = math.max(2, capacity)
    val bits = chisel3.util.log2Ceil(depth)
    val hi = bits - 1
    val next = s"(pos[${hi}:0]+${bits}'d1)"
    val half = policy == CheckpointHalf
    val initialAddress = if (half) s"pos[$hi:0]" else s"${bits}'d0"
    val initialArrayIndex = if (half) s"pos[$hi:0]" else "0"
    val ramStyle = if (memory == Distributed) "distributed" else "block"
    val mem = s""" (* ram_style="$ramStyle" *) reg[31:0] store[0:${depth-1}];"""
    val in = Option(getClass.getResourceAsStream(template)).getOrElse(
      throw new IllegalStateException("missing packaged controller template: " + template))
    val source = Source.fromInputStream(in, "UTF-8")
    val lines = try source.getLines.toVector finally source.close()
    val (declaration, access) = memory match {
      case Inferred =>
        (" reg[31:0] rolling,expected,q;\n" + mem,
         s""" always @(posedge clock)begin
           |  if(w&&legal&&!invalid)store[wr_addr[$hi:0]]<=wr_word;
           |  if(state==SCAN0||state==READ0)q<=store[$initialArrayIndex];
           |  else if((scan||(state==EMIT&&out_ready))&&pos+13'd1<n)q<=store[pos[$hi:0]+${bits}'d1];""".stripMargin)
      case SingleAddress | Distributed =>
        // Expose one synchronous read port to inference. The mux chooses the
        // address *before* the array access; no second read of store[0] exists.
        (s" // ReMoZ memory backend: ${memory.id}\n reg[31:0] rolling,expected,q;\n" + mem,
         s""" wire prime=state==SCAN0||state==READ0;
           | wire advance=(scan||(state==EMIT&&out_ready))&&pos+13'd1<n;
           | wire[$hi:0] read_address=prime?$initialAddress:$next;
           | always @(posedge clock)begin
           |  if(w&&legal&&!invalid)store[wr_addr[$hi:0]]<=wr_word;
           |  if(prime||advance)q<=store[read_address];
           | end
           | always @(posedge clock)begin""".stripMargin)
      case Public1R1W =>
        (" reg[31:0] rolling,expected;wire[31:0] q;",
         s""" wire prime=state==SCAN0||state==READ0;
           | wire advance=(scan||(state==EMIT&&out_ready))&&pos+13'd1<n;
           | ExplicitBlockRam1R1W_${depth}_32 backing(.clock(clock),.readEnable(prime||advance),
           |   .readAddress(prime?$initialAddress:$next),.readData(q),
           |   .writeEnable(w&&legal&&!invalid),.writeAddress(wr_addr[$hi:0]),.writeData(wr_word));
           | always @(posedge clock)begin""".stripMargin)
    }
    val checkpointRegs = if (half)
      "\n reg [31:0] prefix_crc; reg early_patch; wire [12:0] split_at=n>>1;" else ""
    val slots = Map("@@module-header@@" -> ("module " + name + "("),
      "@@memory-declaration@@" -> (declaration + checkpointRegs), "@@memory-access@@" -> access)
    require(lines.filter(_.startsWith("@@")).sorted == slots.keys.toVector.sorted,
      "controller template must declare each memory slot exactly once")
    val inline = Map("@@capacity@@" -> capacity.toString,
      "@@checkpoint-start@@" -> (if (half) "early_patch<=0;prefix_crc<=~32'b0;" else ""),
      "@@checkpoint-patch@@" -> (if (half) "if(wr_addr<split_at)early_patch<=1;" else ""),
      "@@checkpoint-fill@@" -> (if (half) "if(filled+13'd1==split_at)prefix_crc<=next_crc;" else ""),
      "@@checkpoint-seal@@" -> (if (half)
        "if(!early_patch&&split_at!=0)begin rolling<=prefix_crc;pos<=split_at;end else rolling<=~32'b0; " else "rolling<=~32'b0;"))
    require(inline.keys.forall(s => lines.count(_.contains(s)) == 1), "missing or duplicate option marker")
    val marker = (if (capacity == DefaultCapacity) "" else s"// ReMoZ atomic store max_words: $capacity\n") +
      (if (half) "// ReMoZ CRC scan: checkpoint-half\n" else "")
    lines.map(line => slots.getOrElse(line, inline.foldLeft(line) { case (s, (k, v)) => s.replace(k, v) })).mkString(marker, "\n", "\n")
  }

  /** Writes to a fresh directory. sources.f lists just the files required by the parent.
    * Chisel's wrapper and diagnostic files, when present, are not compilation inputs.
    */
  def emit(memory: Memory, output: Path): Vector[Path] = emit(memory, output, DefaultCapacity)
  def emit(memory: Memory, output: Path, capacity: Int): Vector[Path] = emit(memory,output,capacity,FullScan)
  def emit(memory: Memory, output: Path, capacity: Int, scan: ScanPolicy): Vector[Path] = emitAs(memory,output,canonicalName,capacity,scan)
  private[infrastructure] def emitComponent(memory: Memory, output: Path): Vector[Path] =
    emitComponent(memory, output, DefaultCapacity)
  private[infrastructure] def emitComponent(memory: Memory, output: Path, capacity: Int): Vector[Path] =
    emitComponent(memory,output,capacity,FullScan)
  private[infrastructure] def emitComponent(memory: Memory, output: Path, capacity: Int, scan: ScanPolicy): Vector[Path] =
    emitAs(memory,output,componentName(memory,capacity,scan),capacity,scan)
  private def emitAs(memory: Memory, output: Path, name: String, capacity: Int, policy: ScanPolicy): Vector[Path] = {
    val rtl = controllerRtl(memory, name, capacity, policy)
    val dir = Files.createDirectory(output.toAbsolutePath.normalize())
    val publicFiles = memory match {
      case Inferred | SingleAddress | Distributed => Vector.empty[Path]
      case Public1R1W =>
        val depth = math.max(2, capacity)
        val backing = s"ExplicitBlockRam1R1W_${depth}_32.v"
        val work = dir.resolve("chisel")
        (new ChiselStage).emitVerilog(new ExplicitBlockRam1R1WModule(depth, 32),
          Array("--target-dir", work.toString))
        Vector(Files.copy(work.resolve(backing), dir.resolve(backing)))
    }
    val top = Files.write(dir.resolve(name + ".v"), rtl.getBytes(UTF_8), StandardOpenOption.CREATE_NEW)
    val files = top +: publicFiles
    Files.write(dir.resolve("sources.f"),
      files.map(_.getFileName.toString).mkString("", "\n", "\n").getBytes(UTF_8), StandardOpenOption.CREATE_NEW)
    files
  }
}

object EmitAtomicFrameStore extends App {
  require(args.length >= 2 && args.length <= 4, "usage: EmitAtomicFrameStore <memory-selector> <new-directory> [max-words [full|checkpoint-half]]")
  AtomicFrameStoreRtl.emit(AtomicFrameStoreRtl.parse(args(0)), Paths.get(args(1)),
    args.lift(2).fold(AtomicFrameStoreRtl.DefaultCapacity)(_.toInt),
    args.lift(3).fold[AtomicFrameStoreRtl.ScanPolicy](AtomicFrameStoreRtl.FullScan)(AtomicFrameStoreRtl.parseScan))
}
