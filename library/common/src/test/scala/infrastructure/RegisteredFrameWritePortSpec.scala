/*
 * ReMoZ | infrastructure | RegisteredFrameWritePortSpec
 *
 * - Never bypass a beat or accept a seal ahead of a pending or simultaneous write.
 * - Discard a queued cancelled frame, reject a high address, and recover without reset.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import java.nio.file.Files
import java.util.zip.CRC32
import org.scalatest.flatspec.AnyFlatSpec
import chiseltest.simulator.VerilatorBackendAnnotation

class RegisteredFrameWritePortSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "a registered provisional write boundary"
  it should "never bypass a beat or accept a seal ahead of a pending or simultaneous write" in {
    test(new RegisteredFrameWritePort) { d =>
      var model = Option.empty[(Int, Long, Boolean)]
      val random = new scala.util.Random(0x52424631L)
      for (t <- 0 until 1100) {
        val reset = (t % 211) == 0; val cancel = (t % 47) == 2
        val live = !reset && !cancel
        val in = random.nextBoolean(); val out = random.nextBoolean()
        val seal = random.nextBoolean(); val sinkSeal = random.nextBoolean()
        val next = (random.nextInt(8192), random.nextInt().toLong & 0xffffffffL, random.nextBoolean())
        d.reset.poke(reset.B); d.io.cancel.poke(cancel.B)
        d.io.write.valid.poke(in.B); d.io.write.bits.address.poke(next._1.U)
        d.io.write.bits.word.poke(next._2.U); d.io.write.bits.patch.poke(next._3.B)
        d.io.toStore.ready.poke(out.B); d.io.sealValid.poke(seal.B); d.io.toStoreSealReady.poke(sinkSeal.B)
        d.io.write.ready.expect((live && out).B); d.io.toStore.valid.expect((live && model.isDefined).B)
        d.io.sealReady.expect((live && !in && model.isEmpty && sinkSeal).B)
        d.io.toStoreSealValid.expect((live && !in && model.isEmpty && seal).B)
        if (live) model.foreach { case (a,w,p) =>
          d.io.toStore.bits.address.expect(a.U); d.io.toStore.bits.word.expect(w.U); d.io.toStore.bits.patch.expect(p.B)
        }
        if (!live) model = None else if (out) model = if (in) Some(next) else None
        d.clock.step()
      }
    }
  }
  it should "discard a queued cancelled frame, reject a high address, and recover without reset" in {
    val dir=Files.createTempDirectory("remoz-registered-write-")
    try {
      val core=AtomicStoreFiles.emit(AtomicFrameStoreRtl.Public1R1W,dir.resolve("mem"),2)
      test(new RegisteredWriteAtomicFrameStore(core)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        val x=d.io; val expected=Seq(0x80000000L,0x7fc0001dL);val crc=new CRC32
        expected.foreach(v=>(0 until 4).foreach(i=>crc.update((v >>> (8*i)).toInt & 255)))
        x.cancel.poke(false.B); x.command.valid.poke(false.B); x.write.valid.poke(false.B)
        x.write.bits.patch.poke(false.B);x.sealValid.poke(false.B);x.output.ready.poke(false.B);x.status.ready.poke(false.B)
        d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B)
        def start(): Unit = {x.command.bits.words.poke(2.U);x.command.bits.crc.poke(crc.getValue.U);x.command.valid.poke(true.B)
          x.command.ready.expect(true.B);d.clock.step();x.command.valid.poke(false.B)}
        def write(addr:Int,w:Long): Unit = {x.write.bits.address.poke(addr.U);x.write.bits.word.poke(w.U);x.write.valid.poke(true.B)
          x.write.ready.expect(true.B);x.sealReady.expect(false.B);d.clock.step();x.write.valid.poke(false.B)}
        def seal(): Unit = {x.sealValid.poke(true.B);x.sealReady.expect(false.B);d.clock.step()
          x.sealReady.expect(true.B);d.clock.step();x.sealValid.poke(false.B)}
        def retire(ok:Boolean): Unit = {x.status.valid.expect(true.B);x.status.bits.expect(ok.B)
          x.status.ready.poke(true.B);d.clock.step();x.status.ready.poke(false.B)}
        start();write(0,123);x.cancel.poke(true.B);x.output.valid.expect(false.B);d.clock.step();x.cancel.poke(false.B)
        start();write(4096,expected.head);write(1,expected.last);seal()
        x.output.valid.expect(false.B);retire(false)
        start();x.sealValid.poke(true.B);write(0,expected.head);write(1,expected.last);seal()
        for ((word,i)<-expected.zipWithIndex) {
          var ticks=0;while(!x.output.valid.peek().litToBoolean && ticks<10){d.clock.step();ticks+=1}
          x.output.valid.expect(true.B);x.output.bits.word.expect(word.U)
          x.output.bits.first.expect((i==0).B);x.output.bits.last.expect((i==1).B)
          d.clock.step(2);x.output.valid.expect(true.B);x.output.bits.word.expect(word.U)
          x.output.ready.poke(true.B);d.clock.step();x.output.ready.poke(false.B)
        }
        retire(true)
      }
    } finally {
      val tree=Files.walk(dir)
      try tree.sorted(java.util.Comparator.reverseOrder()).forEach(p=>Files.delete(p)) finally tree.close()
    }
  }
}
