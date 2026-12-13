/*
 * ReMoZ | shared / lz | LzPipelinedCandidateTable
 *
 * An ordered, stallable hash/lookup/response pipeline over one epoch-tagged synchronous
 * RAM.
 * - Definitions: LzCandidateLoad.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/** Alternative loading schedules for the format-neutral window/candidate path. */
sealed abstract class LzCandidateLoad(val pipeline:Boolean,val windowHandoff:Boolean)
object LzCandidateLoad {
  case object Original extends LzCandidateLoad(false,false)
  case object PipelinedTable extends LzCandidateLoad(true,false)
  case object StreamingWindows extends LzCandidateLoad(true,true)
}

/** An ordered, stallable hash/lookup/response pipeline over one epoch-tagged
  * synchronous RAM. If the next lookup addresses the entry currently being
  * replaced, forwarding supplies its *new* word and position. No overlapping
  * same-address primitive read/write occurs. Frame closure blocks new inputs
  * until the terminal response retires; protocol errors wait behind older work.
  */
class LzPipelinedCandidateTable(val tableEntries:Int=4096,val epochBits:Int=16,
    val hashConstant:BigInt=BigInt("9e3779b1",16)) extends Module {
  require(tableEntries>=2 && isPow2(tableEntries) && epochBits>=2 && hashConstant>=0 && hashConstant.bitLength<=32)
  val io=IO(new Bundle{
    val cfg=Flipped(Decoupled(new LzCandidateConfig));val in=Flipped(Decoupled(new LzWindow))
    val out=Decoupled(new LzMatchCandidate);val error=Valid(StreamStatus())
  })
  private val bits=log2Ceil(tableEntries)
  private val startup::idle::active::wrap::Nil=Enum(4)
  private val phase=RegInit(startup);private val epoch=RegInit(0.U(epochBits.W));private val scrub=RegInit(0.U(bits.W))
  private val tag=Reg(UInt(16.W));private val maxOff=Reg(UInt(32.W));private val closed=RegInit(false.B)
  private val seen=RegInit(false.B);private val lastPos=Reg(UInt(32.W))
  private val hashV=RegInit(false.B);private val hashW=Reg(new LzWindow);private val addrH=Reg(UInt(bits.W))
  private val lookupV=RegInit(false.B);private val lookupW=Reg(new LzWindow);private val addrL=Reg(UInt(bits.W))
  private val bypass=RegInit(false.B);private val bypassData=Reg(UInt((epochBits+64).W))
  private val outV=RegInit(false.B);private val outR=Reg(new LzMatchCandidate)
  private val errorV=RegInit(false.B);private val errorCode=RegInit(StreamStatus.ProtocolViolation)
  io.out.valid:=outV;io.out.bits:=outR;io.error.valid:=errorV;io.error.bits:=errorCode;errorV:=false.B
  private val outSlot= !outV || io.out.ready
  private val lookupSlot= !lookupV || outSlot
  private val hashSlot= !hashV || lookupSlot
  private val commit=lookupV && outSlot;private val issue=hashV && lookupSlot
  private val bad=io.in.bits.frameStart=/= !seen || (seen && io.in.bits.position<=lastPos)
  io.cfg.ready:=phase===idle
  io.in.ready:=phase===active && !closed && hashSlot && (!io.in.valid || !bad || !(hashV||lookupV||outV))
  private val mem=Module(new ExplicitBlockRam1R1W(tableEntries,epochBits+64))
  private val forwarding=commit && addrH===addrL
  private val written=Cat(epoch,lookupW.word,lookupW.position)
  private val scrubbing=phase===startup || phase===wrap
  mem.io.clock:=clock;mem.io.readEnable:=issue && !forwarding;mem.io.readAddress:=addrH
  mem.io.writeEnable:=scrubbing || commit;mem.io.writeAddress:=Mux(scrubbing,scrub,addrL)
  mem.io.writeData:=Mux(scrubbing,0.U,written)
  when(outSlot){outV:=lookupV}
  when(lookupSlot){lookupV:=hashV}
  when(hashSlot){hashV:=io.in.fire && !bad}
  when(issue){
    lookupW:=hashW;addrL:=addrH;bypass:=forwarding
    when(forwarding){bypassData:=written}
  }
  when(commit){
    val prior=Mux(bypass,bypassData,mem.io.readData)
    val valid=prior(epochBits+63,64)===epoch
    val position=prior(31,0);val distance=lookupW.position-position
    outR.frameId:=tag;outR.word:=lookupW.word;outR.position:=lookupW.position
    outR.candidatePosition:=Mux(valid,position,0.U);outR.offset:=Mux(valid,distance,0.U)
    outR.matched:=valid && prior(63,32)===lookupW.word && position<lookupW.position && distance<=maxOff
    outR.frameStart:=lookupW.frameStart;outR.frameEnd:=lookupW.frameEnd
  }
  when(io.in.fire){
    when(bad){phase:=idle;seen:=false.B;errorV:=true.B;errorCode:=StreamStatus.ProtocolViolation}
    .otherwise{
      val prod=io.in.bits.word*hashConstant.U(32.W)
      addrH:=prod(31,32-bits);hashW:=io.in.bits
      seen:=true.B;lastPos:=io.in.bits.position;closed:=io.in.bits.frameEnd
    }
  }
  when(io.out.fire && outR.frameEnd){phase:=idle;seen:=false.B;closed:=false.B}
  when(io.cfg.fire){
    when(io.cfg.bits.maxOffset===0.U){errorV:=true.B;errorCode:=StreamStatus.UnsupportedConfig}
    .otherwise{
      tag:=io.cfg.bits.frameId;maxOff:=io.cfg.bits.maxOffset;seen:=false.B;closed:=false.B
      when(epoch.andR){phase:=wrap;scrub:=0.U}
      .otherwise{epoch:=epoch+1.U;phase:=active}
    }
  }
  when(scrubbing){
    when(scrub.andR){scrub:=0.U;when(phase===startup){phase:=idle}.otherwise{epoch:=1.U;phase:=active}}
    .otherwise{scrub:=scrub+1.U}
  }
}
