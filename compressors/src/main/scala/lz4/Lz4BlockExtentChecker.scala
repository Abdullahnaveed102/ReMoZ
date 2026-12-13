/*
 * ReMoZ | lz4 | Lz4BlockExtentChecker
 *
 * - Inputs: start (Bool), byte (UInt).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus

/** Non-backpressuring structural check for a captured independent LZ4 block.
  * Start one cycle before its first payload byte. Present only accepted bytes.
  * No literal or history data is retained. The terminal verdict is sticky
  * until the parent resets the checker for the next frame. This validates
  * the same bounded block grammar as Lz4IncrementalBlockParser, not the
  * integrity of stored data or the later execution of a replay engine.
  */
class Lz4BlockExtentChecker(val maxBlockBytes:Int=4144,val maxDecodedBytes:Int=4096) extends Module {
  require(maxBlockBytes>0 && maxDecodedBytes>0)
  private val bw=math.max(1,log2Ceil(maxBlockBytes+1));private val dw=math.max(5,log2Ceil(maxDecodedBytes+1))
  val io=IO(new Bundle {
    val start=Input(Bool());val encoded=Input(UInt(bw.W));val decoded=Input(UInt(dw.W))
    val byte=Flipped(Valid(UInt(8.W)));val done=Output(Bool());val error=Valid(StreamStatus())
  })
  private val idle::token::litExt::literal::lo::hi::matchExt::ok::bad::Nil=Enum(9)
  private val state=RegInit(idle);private val failure=Reg(StreamStatus())
  private val total=Reg(UInt(bw.W));private val goal=Reg(UInt(dw.W))
  private val pos=Reg(UInt(bw.W));private val output=Reg(UInt(dw.W));private val left=Reg(UInt(dw.W))
  private val run=Reg(UInt(dw.W));private val matched=Reg(UInt(dw.W));private val extended=Reg(Bool());private val offLo=Reg(UInt(8.W))
  private val next=pos+&1.U;private val last=next===total;private val b=io.byte.bits
  io.done:=state===ok;io.error.valid:=state===bad;io.error.bits:=failure

  private def reject(s:StreamStatus.Type):Unit={failure:=s;state:=bad}
  private def finish(seq:UInt):Unit={
    val n=output+&seq
    when(n>goal){reject(StreamStatus.CapacityExceeded)}
      .elsewhen(last && n=/=goal){reject(StreamStatus.LengthMismatch)}
      .otherwise{output:=n;state:=Mux(last,ok,token)}
  }
  private def beginLiterals(n:UInt):Unit={
    val end=next+&n
    when(n>maxDecodedBytes.U || output+&n>goal || end>total){reject(StreamStatus.CapacityExceeded)}
      .elsewhen(end=/=total && end+&1.U===total){reject(StreamStatus.MalformedStream)}
      .elsewhen(n.orR){run:=n;left:=n;state:=literal}
      .elsewhen(last){finish(0.U)}
      .otherwise{run:=0.U;state:=lo}
  }
  when(io.start){assert(state===idle);total:=io.encoded;goal:=io.decoded;pos:=0.U;output:=0.U;state:=token}
  when(io.byte.valid && state=/=idle && state=/=ok && state=/=bad){
    pos:=next
    switch(state){
      is(token){matched:=b(3,0)+&4.U;extended:=b(3,0)===15.U
        when(b(7,4)===15.U){run:=15.U;when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=litExt}}
          .otherwise{beginLiterals(b(7,4))}}
      is(litExt){val n=run+&b
        when(n>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
          .elsewhen(b===255.U){run:=n;when(last){reject(StreamStatus.MalformedStream)}}.otherwise{beginLiterals(n)}}
      is(literal){left:=left-1.U;when(left===1.U){when(last){finish(run)}.otherwise{state:=lo}}}
      is(lo){offLo:=b;when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=hi}}
      is(hi){val off=Cat(b,offLo)
        when(!off.orR || off>output+&run){reject(StreamStatus.InvalidOffset)}
          .elsewhen(extended){when(last){reject(StreamStatus.MalformedStream)}.otherwise{state:=matchExt}}
          .otherwise{finish(run+&matched)}}
      is(matchExt){val n=matched+&b
        when(n>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
          .elsewhen(b===255.U){matched:=n;when(last){reject(StreamStatus.MalformedStream)}}.otherwise{finish(run+&n)}}
    }
  }
}
