/*
 * ReMoZ | infrastructure | AtomicFrameStoreCapacitySpec
 *
 * - Let a typed parent use two scan schedules without changing the committed words or
 *   receipt.
 * - Reject invalid capacities without creating an incomplete export.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import java.nio.file.Files
import java.util.zip.CRC32
import org.scalatest.flatspec.AnyFlatSpec
import scala.jdk.CollectionConverters._

private class MixedCapacityParent(one: AtomicStoreFiles, two: AtomicStoreFiles) extends Module {
  val io = IO(new Bundle {
    val left = new AtomicFrameStoreIO
    val right = new AtomicFrameStoreIO
  })
  Module(new AtomicFrameStore(one)).io <> io.left
  Module(new AtomicFrameStore(two)).io <> io.right
}

class AtomicFrameStoreCapacitySpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "An explicitly sized frame store"
  it should "let a typed parent use two scan schedules without changing the committed words or receipt" in {
    val dir = Files.createTempDirectory("atomic-store-scan-")
    try {
      import AtomicFrameStoreRtl._
      intercept[IllegalArgumentException] { parseScan("unchecked") }
      val a=AtomicStoreFiles.emit(SingleAddress,dir.resolve("a"),7)
      val b=AtomicStoreFiles.emit(SingleAddress,dir.resolve("b"),7,parseScan("checkpoint-half"))
      assert(a.scanPolicy==FullScan && b.scanPolicy==CheckpointHalf)
      test(new MixedCapacityParent(a,b)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val l=d.io.left; val r=d.io.right
        val ports=Seq(l,r)
        ports.foreach { x =>
          x.cancel.poke(false.B); x.command.valid.poke(false.B); x.write.valid.poke(false.B)
          x.write.bits.patch.poke(false.B); x.sealValid.poke(false.B); x.output.ready.poke(false.B); x.status.ready.poke(false.B)
        }
        d.reset.poke(true.B);d.clock.step(2);d.reset.poke(false.B)
        val words=Seq(7L,39L,0x80000000L,0x7fc00001L,0xdeadbeefL,63L,127L)
        for (patchAt <- Seq(3,2); corrupt <- Seq(false,true)) {
          val finalWords=words.updated(patchAt,0xfeedfaceL);val crc=new CRC32
          finalWords.foreach(w => (0 until 4).foreach(i=>crc.update(((w >>> (8*i)) & 255).toInt)))
          ports.foreach { x => x.command.bits.words.poke(7.U);x.command.bits.crc.poke((crc.getValue ^ (if(corrupt) 1L else 0L)).U)
            x.command.valid.poke(true.B);x.command.ready.expect(true.B) }
          d.clock.step()
          for ((w,i) <- words.zipWithIndex) {
            ports.foreach { x => x.command.valid.poke(false.B);x.write.valid.poke(true.B);x.write.bits.patch.poke(false.B)
              x.write.bits.address.poke(i.U);x.write.bits.word.poke(w.U);x.write.ready.expect(true.B) };d.clock.step()
          }
          ports.foreach { x => x.write.bits.patch.poke(true.B);x.write.bits.address.poke(patchAt.U);x.write.bits.word.poke(finalWords(patchAt).U) }
          d.clock.step();ports.foreach { x => x.write.valid.poke(false.B);x.sealValid.poke(true.B);x.sealReady.expect(true.B) }
          d.clock.step();ports.foreach(_.sealValid.poke(false.B))
          val delays=ports.map(x=>if((x eq r) && patchAt>=3) 1+4 else 1+7).map(v=>v+(if(corrupt) 0 else 1))
          for(t <- 0 to delays.max) {
            ports.zip(delays).foreach { case(x,lat) => x.output.valid.expect((!corrupt && t>=lat).B);x.status.valid.expect((corrupt && t>=lat).B) }
            if(t<delays.max)d.clock.step()
          }
          if(!corrupt) {
            ports.foreach(_.output.ready.poke(true.B))
            for((w,i)<-finalWords.zipWithIndex) {
              ports.foreach { x=>x.output.valid.expect(true.B);x.output.bits.word.expect(w.U)
                x.output.bits.first.expect((i==0).B);x.output.bits.last.expect((i==6).B) };d.clock.step()
            }
          }
          ports.foreach { x=>x.output.ready.poke(false.B);x.status.valid.expect(true.B);x.status.bits.expect((!corrupt).B);x.status.ready.poke(true.B) }
          d.clock.step();ports.foreach(_.status.ready.poke(false.B))
        }
      }
    } finally {
      val tree=Files.walk(dir);try tree.iterator.asScala.toSeq.sortBy(_.getNameCount).reverse.foreach(p=>Files.delete(p)) finally tree.close()
    }
  }
  it should "reject invalid capacities without creating an incomplete export" in {
    val dir = Files.createTempDirectory("atomic-store-invalid-")
    try {
      for (n <- Seq(0, -1, 4097); arm <- AtomicFrameStoreRtl.choices) {
        val out = dir.resolve(s"$n-${arm.id}")
        intercept[IllegalArgumentException] { AtomicStoreFiles.emit(arm, out, n) }
        assert(!Files.exists(out))
      }
    } finally Files.delete(dir)
  }
  it should "enforce different logical extents even for two instances of the same physical primitive" in {
    val dir = Files.createTempDirectory("atomic-store-capacities-")
    try {
      val mem = AtomicFrameStoreRtl.Public1R1W
      val left = AtomicStoreFiles.emit(mem, dir.resolve("one"), 1)
      val right = AtomicStoreFiles.emit(mem, dir.resolve("two"), 2)
      assert(left.capacity == 1 && right.capacity == 2)
      test(new MixedCapacityParent(left, right)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val l = d.io.left; val r = d.io.right
        for (x <- Seq(l,r)) {
          x.cancel.poke(false.B); x.command.valid.poke(false.B); x.write.valid.poke(false.B)
          x.command.bits.words.poke(0.U); x.command.bits.crc.poke(0.U)
          x.write.bits.patch.poke(false.B); x.write.bits.address.poke(0.U); x.write.bits.word.poke(0.U)
          x.sealValid.poke(false.B); x.output.ready.poke(false.B); x.status.ready.poke(false.B)
        }
        d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B)
        val words = Seq(0x80000000L, 0x7fc02345L)
        val crc = new CRC32
        words.foreach(w => (0 until 4).foreach(i => crc.update(((w >>> (8*i)) & 255).toInt)))
        for (x <- Seq(l,r)) {
          x.command.bits.words.poke(2.U); x.command.bits.crc.poke(crc.getValue.U)
          x.command.valid.poke(true.B); x.command.ready.expect(true.B)
        }
        d.clock.step(); l.command.valid.poke(false.B); r.command.valid.poke(false.B)
        l.status.valid.expect(true.B); l.status.bits.expect(false.B); l.write.ready.expect(false.B)
        for ((w,i) <- words.zipWithIndex) {
          r.write.bits.address.poke(i.U); r.write.bits.word.poke(w.U); r.write.valid.poke(true.B)
          r.write.ready.expect(true.B); d.clock.step()
        }
        r.write.valid.poke(false.B); r.sealValid.poke(true.B); r.sealReady.expect(true.B)
        d.clock.step(); r.sealValid.poke(false.B); d.clock.step()
        r.output.ready.poke(true.B)
        for ((w,i) <- words.zipWithIndex) {
          l.status.valid.expect(true.B); l.output.valid.expect(false.B)
          r.output.valid.expect(true.B); r.output.bits.word.expect(w.U)
          r.output.bits.first.expect((i==0).B); r.output.bits.last.expect((i==1).B)
          d.clock.step()
        }
        r.status.valid.expect(true.B); r.status.bits.expect(true.B)
        l.status.ready.poke(true.B); r.status.ready.poke(true.B); d.clock.step()
        l.command.ready.expect(true.B); r.command.ready.expect(true.B)
      }
    } finally {
      val tree=Files.walk(dir)
      try tree.iterator.asScala.toSeq.sortBy(_.getNameCount).reverse.foreach(p => Files.delete(p))
      finally tree.close()
    }
  }
}
