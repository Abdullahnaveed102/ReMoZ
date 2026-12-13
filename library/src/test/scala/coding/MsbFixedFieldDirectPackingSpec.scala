/*
 * ReMoZ | coding | MsbFixedFieldDirectPackingSpec
 *
 * Pack fixed-width fields most significant bit first.
 * - Check zero padding and retained bytes at frame boundaries.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Standalone legal-width byte producer, independently of its reciprocal parser. */
class MsbFixedFieldDirectPackingSpec extends AnyFlatSpec with ChiselScalatestTester {
  for(width<-Seq(1,2,4,8)){
    it should s"pack width $width in MSB order, zero-pad, and preserve held bytes across frames" in {
      test(new MsbFixedFieldPacker(width,32)){ d=>
        // A positive runtime identity is required, not just a rejected constructor.
        assert(d.getClass.getName=="modularhwcomp.coding.MsbFixedFieldPacker")
        d.io.cfg.valid.poke(false.B);d.io.in.valid.poke(false.B);d.io.out.ready.poke(false.B);d.clock.step()
        for(n<-Seq(1,7,17,32)){
          val values=Vector.tabulate(n)(j=>(j*17+3)&((1<<width)-1))
          val words=values.grouped(8/width).map{g=>g.zipWithIndex.map{case(v,i)=>v<<(8-(i+1)*width)}.sum}.toVector
          d.io.cfg.valid.poke(true.B);d.io.cfg.bits.fieldCount.poke(n.U);d.io.cfg.ready.expect(true.B);d.clock.step();d.io.cfg.valid.poke(false.B)
          var i=0;var j=0;var cycle=0;var held:Option[(BigInt,Boolean,Boolean)]=None
          while(j<words.size && cycle<500){
            d.io.in.valid.poke((i<n).B)
            if(i<n){d.io.in.bits.value.poke(values(i).U);d.io.in.bits.frameStart.poke((i==0).B);d.io.in.bits.frameEnd.poke((i==n-1).B)}
            val ready=cycle%7>=4;d.io.out.ready.poke(ready.B);val valid=d.io.out.valid.peek().litToBoolean
            def word=(d.io.out.bits.data.peek().litValue,d.io.out.bits.frameStart.peek().litToBoolean,d.io.out.bits.frameEnd.peek().litToBoolean)
            held.foreach(w=>assert(valid && w==word))
            if(valid && ready){assert(word==((BigInt(words(j)),j==0,j+1==words.size)));d.io.out.bits.nBytes.expect(1.U);j+=1}
            held=if(valid && !ready)Some(word) else None;d.io.error.valid.expect(false.B)
            val take=i<n && d.io.in.ready.peek().litToBoolean;d.clock.step();if(take)i+=1;cycle+=1
          }
          assert(i==n && j==words.size && held.isEmpty)
        }
        println(s"DIRECT_PACKER_PASS,${d.getClass.getName},$width,4")
      }
    }
  }
}
