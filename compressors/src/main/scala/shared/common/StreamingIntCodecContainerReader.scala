/*
 * ReMoZ | shared / common | StreamingIntCodecContainerReader
 * Input-side alternative for the 24-byte simple-integer envelope.
 */

package modularhwcomp.formats.common

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Input-side alternative for the 24-byte simple-integer envelope. The header
  * and payload are provisional: only closed certifies that the declared last
  * byte actually arrived with the terminal marker. A parent must separately
  * enforce successful decode/commit if failed prefixes must never be visible.
  * One transaction per child reset, including after error or empty source.
  */
class StreamingIntCodecContainerReader(val maxPayloadBytes:Int,val maxDecodedBytes:Int,val magic:Seq[Int],
    val drainRejectedFile:Boolean=false) extends Module {
  def this(maxPayloadBytes:Int,maxDecodedBytes:Int,magic:Seq[Int])=this(maxPayloadBytes,maxDecodedBytes,magic,false)
  require(maxPayloadBytes>0 && maxDecodedBytes>0 && magic.size==4 && magic.forall(x=>x>=0 && x<256))
  val io=IO(new Bundle {val in=Flipped(Decoupled(new ByteBeat(1)));val header=Decoupled(new IntCodecDecodedHeader)
    val out=Decoupled(new ByteBeat(1));val error=Valid(StreamStatus());val closed=Output(Bool())})
  private val states=Enum(if(drainRejectedFile)7 else 6)
  private val Seq(head,validate,offer,body,done,failed)=states.take(6)
  private val discard=if(drainRejectedFile)states(6) else failed
  private val phase=RegInit(head);private val pos=RegInit(0.U(5.W));private val bad=RegInit(false.B)
  private val src=if(drainRejectedFile)RegInit(VecInit(Seq.fill(8)(0.U(8.W)))) else Reg(Vec(8,UInt(8.W)))
  private val pay=Reg(Vec(8,UInt(8.W)));private val bits=Reg(UInt(8.W))
  private val short=if(drainRejectedFile)RegInit(false.B) else false.B
  private val srcCount=src.asUInt;private val payCount=pay.asUInt
  private val n=RegInit(0.U(log2Ceil(maxPayloadBytes+1).W));private val extent=Reg(UInt(log2Ceil(maxPayloadBytes+1).W))
  private val status=RegInit(StreamStatus.Success)
  private def reject(e:StreamStatus.Type):Unit={status:=e;phase:=failed}
  private val b=io.in.bits;private val first=n===0.U;private val last=n===extent-1.U
  private val flagsOK=b.nBytes===1.U && !b.frameStart
  private val lengthOK=b.frameEnd===last
  io.closed:=phase===done;io.error.valid:=phase===failed;io.error.bits:=status
  io.header.valid:=phase===offer;io.header.bits.elementBits:=bits;io.header.bits.sourceBytes:=srcCount;io.header.bits.payloadBytes:=payCount
  io.out.valid:=phase===body && io.in.valid && flagsOK && lengthOK
  io.out.bits.data:=b.data;io.out.bits.nBytes:=1.U;io.out.bits.frameStart:=first;io.out.bits.frameEnd:=last
  io.in.ready:=phase===head || (phase===body && (!flagsOK || !lengthOK || io.out.ready))
  when(phase===head && io.in.fire){
    when(b.nBytes=/=1.U || b.frameStart=/=(pos===0.U)){reject(StreamStatus.ProtocolViolation)}
    .otherwise{
      when(pos<4.U && b.data=/=MuxLookup(pos,0.U,magic.zipWithIndex.map{case(x,i)=>i.U->x.U})){bad:=true.B}
      when(pos===4.U){bits:=b.data;when(b.data=/=8.U && b.data=/=16.U && b.data=/=32.U){bad:=true.B}}
      when(pos>=5.U && pos<=7.U && b.data.orR){bad:=true.B}
      for(i<-0 until 8){
        when(pos===(8+i).U){src(i):=b.data}
        when(pos===(16+i).U){pay(i):=b.data}
      }
      when(b.frameEnd){
        if(drainRejectedFile){short:=true.B;phase:=validate}else{reject(StreamStatus.MalformedStream)}}
        .elsewhen(pos===23.U){phase:=validate}.otherwise{pos:=pos+1.U}
    }
  }
  when(phase===validate){
    val aligned=bits===8.U || (bits===16.U && !srcCount(0)) || (bits===32.U && !srcCount(1,0).orR)
    if(drainRejectedFile){
      // Check the same zero-filled source-length prefix as the retained reader
      // on truncation. Keep the verdict private until every offered file byte
      // retires. A transport fault can still override a stored header error.
      val over=srcCount>maxDecodedBytes.U
      when(short || over || bad || !aligned || payCount===0.U || payCount>maxPayloadBytes.U){
        status:=Mux(over,StreamStatus.CapacityExceeded,StreamStatus.MalformedStream);phase:=Mux(short,failed,discard)
      }.otherwise{extent:=payCount;phase:=offer}
    }else{
      when(srcCount>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
      .elsewhen(bad || !aligned || payCount===0.U || payCount>maxPayloadBytes.U){reject(StreamStatus.MalformedStream)}
      .otherwise{extent:=payCount;phase:=offer}
    }
  }
  when(io.header.fire){phase:=body}
  when(phase===body && io.in.fire){
    when(!flagsOK){reject(StreamStatus.ProtocolViolation)}.elsewhen(!lengthOK){
      if(drainRejectedFile){status:=StreamStatus.MalformedStream;phase:=Mux(b.frameEnd,failed,discard)}else{reject(StreamStatus.MalformedStream)}}
    .elsewhen(last){phase:=done}.otherwise{n:=n+1.U}
  }
  if(drainRejectedFile){
    when(phase===discard){
      io.in.ready:=true.B
      when(io.in.fire){when(b.nBytes=/=1.U || b.frameStart){reject(StreamStatus.ProtocolViolation)}
        .elsewhen(b.frameEnd){phase:=failed}}
    }
  }
}
