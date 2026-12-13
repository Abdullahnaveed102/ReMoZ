/*
 * ReMoZ | shared / lz | BankedLzHistoryReplay
 *
 * - Input: cfg (FrameCommand).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/** Bounded independent LZ history shared by raw token producers (e.g. LZ4 and
  * Snappy). Four byte banks provide one registered read and one write per bank.
  * Short overlapping matches replicate the true earlier byte in the same beat.
  * The optional next-beat issue bypasses just-committed prior-beat bytes and
  * suppresses their RAM reads, never assuming a read/write collision mode.
  * All history writes occur only when output transfers. Lanes beyond nBytes are
  * zero; token boundaries may produce short beats, including before frame end.
  */
class BankedLzHistoryReplay(val maxLiteralBytes:Int=8,val historyBytes:Int=4096,val maxOutputBytes:Int=4096,
    val overlapReads:Boolean=true,val moduleId:Int=500,val compactBankAddressing:Boolean=false,val allowResidentRead:Boolean=false) extends Module {
  def this(maxLiteralBytes:Int,historyBytes:Int,maxOutputBytes:Int,overlapReads:Boolean,moduleId:Int,compact:Boolean)=
    this(maxLiteralBytes,historyBytes,maxOutputBytes,overlapReads,moduleId,compact,false)
  def this(maxLiteralBytes:Int,historyBytes:Int,maxOutputBytes:Int,overlapReads:Boolean,moduleId:Int)=
    this(maxLiteralBytes,historyBytes,maxOutputBytes,overlapReads,moduleId,false)
  private val lanes=4;private val aw=log2Ceil(historyBytes);private val ow=log2Ceil(maxOutputBytes+1)
  require(historyBytes>=2*lanes && isPow2(historyBytes) && historyBytes<=65536)
  require(!allowResidentRead || maxOutputBytes<=historyBytes,"resident replay cannot read an overwritten sliding window")
  require(maxLiteralBytes>=1 && maxLiteralBytes<=64 && maxOutputBytes>=4 && maxOutputBytes<=(1<<20) && moduleId>=0 && moduleId<65536)
  val io=IO(new Bundle {
    val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new LzToken(maxLiteralBytes)))
    val out=Decoupled(new ByteBeat(lanes));val result=Decoupled(new FrameResult(1))
  })
  val resident=if(allowResidentRead)Some(IO(new Bundle{
    val lease=Input(Bool());val read=Input(Bool());val row=Input(UInt((aw-2).W));val data=Output(UInt(32.W))
  }))else None
  private val idle::needToken::matchRead::matchOut::literalOut::terminal::Nil=Enum(6)
  private val state=RegInit(idle);private val id=Reg(UInt(16.W));private val goal=Reg(UInt(ow.W));private val prod=Reg(UInt(ow.W))
  private val count=Reg(UInt(ow.W));private val known=Reg(Bool());private val expected=Reg(UInt(64.W));private val ptr=Reg(UInt(aw.W))
  private val remain=Reg(UInt(ow.W));private val dist=Reg(UInt((aw+1).W));private val data=Reg(UInt((maxLiteralBytes*8).W));private val lastToken=Reg(Bool())
  private val rec=Reg(new FrameResult(1));io.result.valid:=state===terminal;io.result.bits:=rec
  io.cfg.ready:=state===idle;io.in.ready:=state===needToken
  resident.foreach{r=>io.cfg.ready:=state===idle && !r.lease;when(r.lease){assert(state===idle || state===terminal);assert(!io.cfg.fire)}}
  private def finish(code:StreamStatus.Type,tag:UInt,seen:UInt,bytes:UInt):Unit={
    rec.status:=code;rec.frameId:=tag;rec.sourceId:=moduleId.U;rec.inputItems:=seen;rec.outputItems(0):=bytes;rec.outputBytes(0):=bytes;rec.blockCount:=seen;state:=terminal
  }
  when(io.cfg.fire){
    val c=io.cfg.bits;val empty=c.sourceItemCount===0.U
    val legal=c.contractVersion===ProtocolVersion.current.U && c.sourceCountKnown && c.sourceItemCount<=maxOutputBytes.U && c.elementBits===8.U && !c.signedData &&
      (!empty || !c.inputCountKnown || !c.inputItemCount.orR)
    id:=c.frameId;goal:=c.sourceItemCount;prod:=0.U;ptr:=0.U;count:=0.U;known:=c.inputCountKnown;expected:=c.inputItemCount
    when(!legal){finish(StreamStatus.UnsupportedConfig,c.frameId,0.U,0.U)}.elsewhen(empty){finish(StreamStatus.Success,c.frameId,0.U,0.U)}.otherwise{state:=needToken}
  }
  when(io.in.fire){
    val t=io.in.bits;val lit=t.kind===LzTokenKind.Literal;val len=Mux(lit,t.literalLength,t.matchLength);val next=prod+&len;val tok=count+&1.U
    val badOff= !lit && (t.offset===0.U || t.offset>prod || t.offset>historyBytes.U)
    val pad=VecInit((0 until maxLiteralBytes).map(i=>i.U>=t.literalLength && t.literalData(8*i+7,8*i).orR)).asUInt.orR
    val badData=Mux(lit,!t.literalLength.orR || t.literalLength>maxLiteralBytes.U || t.offset.orR || t.matchLength.orR || pad,
      t.literalLength.orR || t.literalData.orR || !t.matchLength.orR)
    val badCount=next>goal || t.frameEnd=/=(next===goal) || t.frameStart=/=(count===0.U) || (known && (tok>expected || t.frameEnd=/=(tok===expected)))
    count:=tok
    when(badData || badCount || badOff){finish(Mux(badOff,StreamStatus.InvalidOffset,Mux(badCount,StreamStatus.LengthMismatch,StreamStatus.MalformedStream)),id,tok,prod)}
      .otherwise{data:=t.literalData;remain:=len;dist:=t.offset;lastToken:=t.frameEnd;state:=Mux(lit,literalOut,matchRead)}
  }
  private val n=Mux(remain>=lanes.U,lanes.U(3.W),remain(2,0));private val last=remain<=lanes.U
  io.out.valid:=state===literalOut || state===matchOut;io.out.bits.nBytes:=n;io.out.bits.frameStart:=prod===0.U;io.out.bits.frameEnd:=lastToken && last
  private val banks=Seq.fill(lanes)(Module(new ExplicitBlockRam1R1W(historyBytes/lanes,8)));banks.foreach(_.io.clock:=clock)
  private val forwarding=RegInit(VecInit(Seq.fill(lanes)(false.B)));private val forwarded=Reg(Vec(lanes,UInt(8.W)))
  private val activeAddr=if(compactBankAddressing){
    // Compute the match source once per token. An interior output always
    // commits four bytes; a final partial beat never issues the next read.
    val source=Reg(UInt(aw.W))
    when(io.in.fire){source:=ptr-io.in.bits.offset}
    when(io.out.fire && state===matchOut && !last){source:=source+lanes.U}
    source
  }else (ptr-dist)(aw-1,0)
  private val ramBytes=VecInit(banks.map(_.io.readData))
  resident.foreach{r=>r.data:=ramBytes.asUInt;when(r.read){assert(r.lease && !io.out.fire)}}
  private val seeds=(0 until lanes).map(i=>Mux(forwarding(i),forwarded(i),ramBytes((activeAddr+i.U)(1,0))))
  private val out=Wire(Vec(lanes,UInt(8.W)))
  for(i<-0 until lanes){
    val seed=seeds(i)
    val copied=if(i==0)seed else if(compactBankAddressing)
      MuxLookup(dist,seed,(1 to i).map(off=>off.U->seeds(i%off)))
    else MuxLookup(dist,seed,(1 to i).map(off=>off.U->out(i-off)))
    val literal=if(i<maxLiteralBytes)data(8*i+7,8*i) else 0.U(8.W)
    out(i):=Mux(i.U>=n,0.U,Mux(state===literalOut,literal,copied))
  }
  io.out.bits.data:=out.asUInt
  private val ahead=if(overlapReads) io.out.fire && state===matchOut && !last else false.B
  private val issue=state===matchRead || ahead
  private val start=Mux(ahead,ptr+n,ptr);private val left=Mux(ahead,remain-n,remain)
  private val source=if(compactBankAddressing)Mux(ahead,activeAddr+lanes.U,activeAddr) else (start-dist)(aw-1,0)
  private val rp=(0 until lanes).map(i=>(source+i.U)(aw-1,0));private val wp=(0 until lanes).map(i=>(ptr+i.U)(aw-1,0))
  private val active=(0 until lanes).map(i=>if(compactBankAddressing)
    ((state===matchRead && remain>i.U)||(ahead && remain>(lanes+i).U)) && dist>i.U else issue && i.U<left && i.U<dist)
  private val bypass=(0 until lanes).map{i=>val hits=(0 until lanes).map(j=>if(compactBankAddressing)
    ahead && dist===(lanes+i-j).U else ahead && j.U<n && wp(j)===rp(i));val exist=hits.reduce(_||_)
    when(issue){forwarding(i):=active(i) && exist;forwarded(i):=Mux1H(hits.zip(out))};exist}
  for(b<-0 until lanes){
    val w=(0 until lanes).map(i=>io.out.fire && i.U<n && wp(i)(1,0)===b.U)
    val r=(0 until lanes).map(i=>active(i) && !bypass(i) && rp(i)(1,0)===b.U)
    val m=banks(b).io
    if(compactBankAddressing){
      // Four consecutive bytes rotate across four distinct banks. The row
      // crosses the next boundary exactly for the banks below the first bank.
      def index(address:UInt):UInt=(b.U(2.W)-address(1,0))(1,0)
      def row(address:UInt):UInt=Mux(b.U(2.W)<address(1,0),address(aw-1,2)+1.U,address(aw-1,2))
      val wi=index(ptr);val ri=index(source)
      m.writeEnable:=io.out.fire && wi<n;m.writeAddress:=row(ptr);m.writeData:=out(wi)
      m.readEnable:=VecInit(active)(ri) && !VecInit(bypass)(ri);m.readAddress:=row(source)
    }else{
      m.writeEnable:=w.reduce(_||_);m.writeAddress:=Mux1H(w.zip(wp.map(_(aw-1,2))));m.writeData:=Mux1H(w.zip(out))
      m.readEnable:=r.reduce(_||_);m.readAddress:=Mux1H(r.zip(rp.map(_(aw-1,2))))
    }
    assert(PopCount(VecInit(w))<=1.U && PopCount(VecInit(r))<=1.U)
    resident.foreach{port=>when(port.lease){assert(!issue && !m.writeEnable);m.readEnable:=port.read;m.readAddress:=port.row}}
    assert(!(m.readEnable && m.writeEnable && m.readAddress===m.writeAddress))
  }
  when(state===matchRead){state:=matchOut}
  when(io.out.fire){
    val next=prod+&n;prod:=next;ptr:=ptr+n;remain:=remain-n
    when(state===literalOut){data:=data>>(8*lanes)}
    when(last){when(lastToken){finish(StreamStatus.Success,id,count,next)}.otherwise{state:=needToken}}
      .elsewhen(state===matchOut && !overlapReads.B){state:=matchRead}
  }
  when(io.result.fire){state:=idle}
}
