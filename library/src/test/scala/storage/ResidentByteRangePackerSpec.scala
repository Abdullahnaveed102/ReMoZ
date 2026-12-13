/*
 * ReMoZ | storage | ResidentByteRangePackerSpec
 *
 * Read resident byte ranges on 1, 3, 4 and 8 lanes.
 * - Check range bounds, stalls and recovery after cancellation.
 */

package modularhwcomp.storage
import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

class ResidentByteRangePackerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "A resident byte range through the public byte packer"
  for (lanes <- Seq(1,3,4,8)) {
    it should s"replay arbitrary ranges, reject bad bounds, and recover from stalls or cancellation at $lanes lanes" in {
      val cap=33
      test(new ResidentByteRangePacker(cap,lanes)) { d =>
        val rand=new Random(715+lanes);val mem=Vector.fill(cap)(rand.nextInt(256))
        val io=d.io;io.cancel.poke(false.B);io.command.valid.poke(false.B)
        io.out.ready.poke(false.B);io.status.ready.poke(false.B);io.readData.poke(0.U)
        d.reset.poke(true.B);d.clock.step(2);d.reset.poke(false.B)
        def frame(base:Int,n:Int,continuous:Boolean=false,cut:Int= -1,resetInstead:Boolean=false):Unit={
          val legal=n>0 && base+n<=cap;val gold=if(legal)mem.slice(base,base+n).grouped(lanes).toVector else Vector.empty
          var reads=0;var out=0;var t=0;var response=rand.nextInt(256);var lastRead= -1;var done=false
          io.command.bits.base.poke(base.U);io.command.bits.bytes.poke(n.U);io.command.valid.poke(true.B)
          io.command.ready.expect(true.B);io.readEnable.expect(false.B);d.clock.step();io.command.valid.poke(false.B)
          while(!done && t<300){
            val abort=t==cut
            if(abort && resetInstead)d.reset.poke(true.B) else io.cancel.poke(abort.B)
            io.readData.poke(response.U);val ready=continuous || (t%15>=7 && rand.nextBoolean())
            io.out.ready.poke(ready.B);io.status.ready.poke((t>=5 && (continuous || t%9==3)).B)
            if(abort){io.out.valid.expect(false.B);io.status.valid.expect(false.B);io.readEnable.expect(false.B);done=true}
            if(io.out.valid.peek().litToBoolean){
              assert(out<gold.length);val chunk=gold(out);val bits=chunk.zipWithIndex.foldLeft(BigInt(0)){case(acc,(v,i))=>acc|(BigInt(v)<<(8*i))}
              io.out.bits.data.expect(bits.U);io.out.bits.nBytes.expect(chunk.size.U)
              io.out.bits.frameStart.expect((out==0).B);io.out.bits.frameEnd.expect((out+1==gold.size).B)
              if(ready)out+=1
            }
            if(io.status.valid.peek().litToBoolean){
              io.status.bits.expect(legal.B);assert(reads==(if(legal)n else 0) && out==gold.length)
              if(io.status.ready.peek().litToBoolean)done=true
            }
            // Model a one-cycle memory that deliberately poisons data on idle cycles.
            response=if(io.readEnable.peek().litToBoolean){
              assert(legal && reads<n);io.address.expect((base+reads).U)
              if(continuous && lastRead>=0)assert(t==lastRead+1,"unnecessary read bubble")
              lastRead=t;val b=mem(base+reads);reads+=1;b
            }else rand.nextInt(256)
            d.clock.step();t+=1
          }
          assert(done);io.cancel.poke(false.B);d.reset.poke(false.B);io.command.ready.expect(true.B)
        }
        for((base,n)<-Seq((0,33),(32,1),(1,32),(3,9),(7,0),(32,2),(0,34),(43,25),(53,30)))frame(base,n)
        frame(0,33,continuous=true)
        for(c<-Seq(0,1,3,8,15);r<-Seq(false,true)){frame(0,33,cut=c,resetInstead=r);frame(1,7)}
      }
    }
  }
}
