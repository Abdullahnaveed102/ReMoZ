/*
 * ReMoZ | snappy | SnappyIncrementalBlockParser
 *
 * Parse the length prefix and tags of a raw Snappy block.
 * - Input: compressed bytes with a known block length.
 * - Output: literal and copy tokens for the history decoder.
 */

package modularhwcomp.formats.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.families.lz.{KnownExtentLzParser,LzLiteralRunPacker}
import modularhwcomp.protocol._

/** Raw Snappy length preamble and tags, including all three copy forms and
  * four-byte little-endian literal lengths. Extents are checked at full
  * precision before resource-sized narrowing. No whole input store: earlier
  * checked tokens may be replayed while the next record arrives.
  */
class SnappyIncrementalBlockParser(val maxBlockBytes:Int=4810,val maxDecodedBytes:Int=4096,val tokenLiteralBytes:Int=8)
    extends KnownExtentLzParser(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes) {
  private val bw=math.max(1,log2Ceil(maxBlockBytes+1));private val dw=math.max(7,log2Ceil(maxDecodedBytes+1))
  private val idle::preamble::tag::literalExt::literal::literalFlush::offset::emitMatch::finished::failed::Nil=Enum(10)
  private val state=RegInit(idle);private val extent=Reg(UInt(bw.W));private val plain=Reg(UInt(dw.W))
  private val accepted=RegInit(0.U(bw.W));private val produced=RegInit(0.U(dw.W));private val firstToken=RegInit(true.B)
  private val acc=Reg(UInt(32.W));private val ix=Reg(UInt(3.W));private val extra=Reg(UInt(3.W))
  private val nbytes=Reg(UInt(dw.W));private val left=Reg(UInt(dw.W));private val dist=Reg(UInt(32.W))
  private val terminates=Reg(Bool());private val failure=Reg(StreamStatus());private val records=RegInit(0.U(32.W))
  val recordCount=IO(Output(UInt(32.W)));recordCount:=records
  private val payload=Module(new LzLiteralRunPacker(tokenLiteralBytes))
  private val tokens=Module(new Queue(new LzToken(tokenLiteralBytes),2,pipe=true))
  io.out<>tokens.io.deq
  private val reading=state===preamble || state===tag || state===literalExt || state===literal || state===offset
  private val next=accepted+&1.U;private val finalByte=next===extent;private val b=io.in.bits.data(7,0)
  private val correctMarker=io.in.bits.nBytes===1.U && io.in.bits.frameStart===(accepted===0.U) && io.in.bits.frameEnd===finalByte
  io.in.ready:=reading && (state=/=literal || payload.io.in.ready)
  io.done:=state===finished;io.error.valid:=state===failed;io.error.bits:=failure;io.acceptedBytes:=accepted
  payload.io.in.valid:=state===literal && io.in.valid && correctMarker
  payload.io.in.bits.nBytes:=1.U;payload.io.in.bits.data:=b
  payload.io.in.bits.frameStart:=left===nbytes;payload.io.in.bits.frameEnd:=left===1.U
  assert(!payload.io.error.valid)
  private val matchToken=state===emitMatch
  tokens.io.enq.valid:=Mux(matchToken,true.B,payload.io.out.valid)
  tokens.io.enq.bits:=payload.io.out.bits
  tokens.io.enq.bits.frameStart:=firstToken
  tokens.io.enq.bits.frameEnd:=terminates && (matchToken || payload.io.out.bits.frameEnd)
  when(matchToken){
    tokens.io.enq.bits.kind:=LzTokenKind.Match;tokens.io.enq.bits.literalData:=0.U
    tokens.io.enq.bits.literalLength:=0.U;tokens.io.enq.bits.offset:=dist;tokens.io.enq.bits.matchLength:=nbytes
  }
  payload.io.out.ready:= !matchToken && tokens.io.enq.ready
  private def reject(s:StreamStatus.Type):Unit={failure:=s;state:=failed}
  private def beginLiteral(num:UInt):Unit={
    val end=next+&num;val decodedEnd=produced+&num
    when(num>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
      .elsewhen(end>extent){reject(StreamStatus.MalformedStream)}
      .elsewhen(decodedEnd>plain || (end===extent)=/=(decodedEnd===plain)){reject(StreamStatus.LengthMismatch)}
      .otherwise{nbytes:=num;left:=num;terminates:=end===extent;produced:=decodedEnd;records:=records+1.U;state:=literal}
  }
  when(io.start){assert(state===idle);extent:=io.encodedBytes;plain:=io.decodedBytes;accepted:=0.U;produced:=0.U;records:=0.U
    firstToken:=true.B;ix:=0.U;acc:=0.U;state:=preamble}
  when(io.in.fire){
    accepted:=next
    when(!correctMarker){reject(StreamStatus.ProtocolViolation)}
    .otherwise{
      switch(state){
        is(preamble){
          val fields=VecInit((0 until 5).map(i=>(b(6,0) << (7*i)).pad(35)))
          val full=acc | fields(ix)
          when((ix===4.U && (b(7) || b(6,4).orR)) || (b(7) && finalByte)){reject(StreamStatus.MalformedStream)}
            .elsewhen(b(7)){acc:=full;ix:=ix+1.U}
            .elsewhen(full>maxDecodedBytes.U){reject(StreamStatus.CapacityExceeded)}
            .elsewhen(full=/=plain || (full===0.U && !finalByte)){reject(StreamStatus.LengthMismatch)}
            .elsewhen(full===0.U){state:=finished}
            .elsewhen(finalByte){reject(StreamStatus.MalformedStream)}
            .otherwise{state:=tag}
        }
        is(tag){
          val code=b(7,2)
          when(b(1,0)===0.U){
            when(code<60.U){beginLiteral(code+&1.U)}
              .elsewhen(finalByte){reject(StreamStatus.MalformedStream)}
              .otherwise{extra:=code-59.U;ix:=0.U;acc:=0.U;state:=literalExt}
          }.otherwise{
            when(finalByte){reject(StreamStatus.MalformedStream)}.otherwise{
              nbytes:=Mux(b(1,0)===1.U,b(4,2)+&4.U,code+&1.U)
              acc:=Mux(b(1,0)===1.U,Cat(b(7,5),0.U(8.W)),0.U);ix:=0.U
              extra:=MuxLookup(b(1,0),4.U,Seq(1.U->1.U,2.U->2.U));state:=offset
            }
          }
        }
        is(literalExt,offset){
          val parts=VecInit((0 until 4).map(i=>(b << (8*i)).pad(32)));val full=acc|parts(ix(1,0))
          when(ix+&1.U===extra){
            when(state===literalExt){beginLiteral(full+&1.U)}.otherwise{
              val decodedEnd=produced+&nbytes
              when(full===0.U || full>produced){reject(StreamStatus.InvalidOffset)}
                .elsewhen(decodedEnd>plain || (decodedEnd===plain)=/=finalByte){reject(StreamStatus.LengthMismatch)}
                .otherwise{produced:=decodedEnd;dist:=full;records:=records+1.U;terminates:=finalByte;state:=emitMatch}
            }
          }.elsewhen(finalByte){reject(StreamStatus.MalformedStream)}
          .otherwise{ix:=ix+1.U;acc:=full}
        }
        is(literal){left:=left-1.U;when(left===1.U){state:=literalFlush}}
      }
    }
  }
  when(tokens.io.enq.fire){
    firstToken:=false.B
    when(matchToken || (state===literalFlush && payload.io.out.bits.frameEnd)){state:=Mux(terminates,finished,tag)}
  }
}
