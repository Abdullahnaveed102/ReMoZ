/*
 * ReMoZ | szp | SzpResidualAbortRecoverySpec
 *
 * Check recovery from residual overflow without resetting the decoder.
 * - Reject both overflow signs and accept the next valid frame.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Raw SZp, without the optional outer container. An overflowing residual
  * must not be followed by another child input before the local abort reset.
  * Prefix samples on this raw interface are provisional, not atomic.
  */
class SzpResidualAbortRecoverySpec extends AnyFlatSpec with ChiselScalatestTester {
  for (lanes <- Seq(1,4)) {
    it should s"reject positive and negative overflow and accept the next frame at $lanes input lanes" in {
      test(new SzpFp32Decompressor(maxFrameSamples=128,inBytes=lanes))
        .withAnnotations(Seq(VerilatorBackendAnnotation)){ d =>
        d.clock.setTimeout(0);d.io.cfg.valid.poke(false.B);d.io.in.valid.poke(false.B)
        d.io.out.ready.poke(false.B);d.io.result.ready.poke(false.B);d.clock.step()
        // Upstream binary32 precision, LP64 offset, and little-endian first index.
        val header=Vector(0x3f,0x80)++Vector.fill(10)(0)
        val safe=header++Vector.fill(4)(0)++Vector(0)
        val positive=header++Vector(255,255,255,127,1,0,0,128,0)
        val negative=header++Vector(0,0,0,128,1,128,0,128,0)
        var id=1
        def frame(payload:Vector[Int],valid:Boolean,stalls:Boolean):Unit={
          val beats=payload.grouped(lanes).toVector
          d.io.cfg.bits.contractVersion.poke(1.U);d.io.cfg.bits.frameId.poke(id.U)
          d.io.cfg.bits.inputCountKnown.poke(true.B);d.io.cfg.bits.inputItemCount.poke(payload.size.U)
          d.io.cfg.bits.sourceCountKnown.poke(true.B);d.io.cfg.bits.sourceItemCount.poke(17.U)
          d.io.cfg.bits.elementBits.poke(32.U);d.io.cfg.bits.signedData.poke(false.B);d.io.cfg.bits.flags.poke(0.U)
          d.io.cfg.valid.poke(true.B)
          var wait=0;while(!d.io.cfg.ready.peek().litToBoolean && wait<20){d.clock.step();wait+=1}
          assert(wait<20);d.clock.step();d.io.cfg.valid.poke(false.B)
          var i=0;var samples=0;var cycle=0;var held:Option[(BigInt,Boolean,Boolean)]=None
          while(!d.io.result.valid.peek().litToBoolean && cycle<5000){
            val ready= !stalls || cycle%11>=7;d.io.out.ready.poke(ready.B);d.io.in.valid.poke((i<beats.size).B)
            if(i<beats.size){
              val b=beats(i);d.io.in.bits.data.poke(b.zipWithIndex.map{case(x,j)=>BigInt(x)<<(8*j)}.sum.U)
              d.io.in.bits.nBytes.poke(b.size.U);d.io.in.bits.frameStart.poke((i==0).B);d.io.in.bits.frameEnd.poke((i+1==beats.size).B)
            }
            val offered=d.io.out.valid.peek().litToBoolean
            def sample=(d.io.out.bits.samples(0).peek().litValue,d.io.out.bits.frameStart.peek().litToBoolean,d.io.out.bits.frameEnd.peek().litToBoolean)
            held.foreach(x=>assert(offered && x==sample,"decoder withdrew or changed a stalled sample"))
            if(offered && ready){
              val (bits,first,last)=sample;assert(first==(samples==0))
              if(valid)assert(bits==0 && last==(samples==16))
              d.io.out.bits.nSamples.expect(1.U);samples+=1
            }
            held=if(offered && !ready)Some(sample) else None
            val take=i<beats.size && d.io.in.ready.peek().litToBoolean
            d.clock.step();if(take)i+=1;cycle+=1
          }
          assert(cycle<5000 && held.isEmpty && (!valid || (samples==17 && i==beats.size)))
          d.io.in.valid.poke(false.B)
          for (_ <- 0 until 5){
            d.io.result.valid.expect(true.B);d.io.out.valid.expect(false.B)
            d.io.result.bits.status.expect(if(valid)StreamStatus.Success else StreamStatus.ArithmeticOverflow)
            d.io.result.bits.inputItems.expect(beats.take(i).map(_.size).sum.U)
            d.io.result.bits.outputItems(0).expect(samples.U);d.io.result.bits.frameId.expect(id.U);d.clock.step()
          }
          d.io.result.ready.poke(true.B);d.clock.step();d.io.result.ready.poke(false.B);id+=1
        }
        for(stalls<-Seq(false,true);bad<-Seq(positive,negative)){frame(bad,false,stalls);frame(safe,true,stalls)}
      }
    }
  }
}
