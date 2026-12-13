/*
 * ReMoZ | infrastructure | AtomicFrameStoreSpec
 *
 * Commit only verified frames.
 * - Reuse the same storage instance after a rejected frame.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import java.nio.file.{Files, Path}
import java.util.zip.CRC32
import org.scalatest.flatspec.AnyFlatSpec
import scala.jdk.CollectionConverters._

/** Production Chisel API: no campaign archives or pre-emitted RTL required. */
class AtomicFrameStoreSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "AtomicFrameStore"

  private def crc(words: Seq[Long]): Long = {
    val sum = new CRC32
    words.foreach(w => (0 until 4).foreach(i => sum.update(((w >>> (8 * i)) & 255).toInt)))
    sum.getValue
  }

  for (backend <- AtomicFrameStoreRtl.choices) {
    it should s"commit only verified words and reuse the same ${backend.id} instance after a refused frame" in {
      val scratch = Files.createTempDirectory("remoz-store-spec-")
      try {
        val source = AtomicStoreFiles.emit(backend, scratch.resolve("export"))
        test(new AtomicFrameStore(source)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
          val x = d.io
          x.cancel.poke(false.B); x.command.valid.poke(false.B); x.write.valid.poke(false.B)
          x.write.bits.patch.poke(false.B); x.write.bits.address.poke(0.U); x.write.bits.word.poke(0.U)
          x.command.bits.words.poke(0.U); x.command.bits.crc.poke(0.U)
          x.sealValid.poke(false.B); x.output.ready.poke(false.B); x.status.ready.poke(false.B)
          d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B)
          def start(n: Int, expected: Long): Unit = {
            x.command.bits.words.poke(n.U); x.command.bits.crc.poke(expected.U)
            x.command.valid.poke(true.B); x.command.ready.expect(true.B); d.clock.step(); x.command.valid.poke(false.B)
          }
          def write(addr: Int, w: Long, patch: Boolean = false): Unit = {
            x.write.bits.address.poke(addr.U); x.write.bits.word.poke(w.U); x.write.bits.patch.poke(patch.B)
            x.write.valid.poke(true.B); x.write.ready.expect(true.B); x.output.valid.expect(false.B)
            x.sealReady.expect(false.B); d.clock.step(); x.write.valid.poke(false.B)
          }
          def seal(): Unit = {
            x.sealValid.poke(true.B); x.sealReady.expect(true.B); d.clock.step(); x.sealValid.poke(false.B)
          }
          def receive(w: Long, first: Boolean, last: Boolean): Unit = {
            var n=0
            while (!x.output.valid.peek().litToBoolean && n<24) { x.status.valid.expect(false.B); d.clock.step(); n+=1 }
            for (_ <- 0 until 3) {
              x.output.valid.expect(true.B); x.output.bits.word.expect(w.U)
              x.output.bits.first.expect(first.B); x.output.bits.last.expect(last.B); d.clock.step()
            }
            x.output.ready.poke(true.B); d.clock.step(); x.output.ready.poke(false.B)
          }
          def retire(ok: Boolean): Unit = {
            var n=0
            while (!x.status.valid.peek().litToBoolean && n<24) { x.output.valid.expect(false.B); d.clock.step(); n+=1 }
            for (_ <- 0 until 3) {
              x.output.valid.expect(false.B); x.status.valid.expect(true.B); x.status.bits.expect(ok.B)
              x.command.ready.expect(false.B); d.clock.step()
            }
            x.status.ready.poke(true.B); d.clock.step(); x.status.ready.poke(false.B)
          }
          val zero = 0x80000000L
          val nan = 0x7fc01234L
          start(2,crc(Seq(zero,nan))); write(0,zero); write(1,0)
          x.sealValid.poke(true.B); write(1,nan,patch=true); seal()
          receive(zero,first=true,last=false); receive(nan,first=false,last=true); retire(true)
          // Correct extent, wrong reconstructed CRC: no word may be published.
          start(1,crc(Seq(nan)) ^ 1L); write(0,nan); seal(); retire(false)
          // Address 4096 must not alias address 0 through the 12-bit RAM port.
          start(1,crc(Seq(nan))); write(0,nan); write(4096,nan,patch=true); seal(); retire(false)
          // Cancel a partially staged frame, then recover without an intervening reset.
          start(2,crc(Seq(zero,nan))); write(0,zero); x.cancel.poke(true.B)
          x.write.ready.expect(false.B); d.clock.step(); x.cancel.poke(false.B)
          start(1,crc(Seq(nan))); write(0,nan); seal(); receive(nan,first=true,last=true); retire(true)
        }
      } finally {
        val files=Files.walk(scratch)
        try files.iterator.asScala.toSeq.sortBy(_.getNameCount).reverse.foreach(p => Files.delete(p))
        finally files.close()
      }
    }
  }
}
