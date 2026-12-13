/*
 * ReMoZ | snappy | SnappyKnownExtentRawDecoder
 * Same command/grammar for the retained-input and incremental Snappy arms.
 */

package modularhwcomp.pipelines.snappy
import chisel3._
import chisel3.util._
import modularhwcomp.families.lz.{KnownExtentLzParser,KnownExtentRawLzDecoder}
import modularhwcomp.formats.snappy.{SnappyIncrementalBlockParser,SnappyRawTokenParser}
import modularhwcomp.protocol._

/** Same command/grammar for the retained-input and incremental Snappy arms. */
private class SnappyRetainedExtentParser(cap:Int,plainCap:Int,lanes:Int) extends KnownExtentLzParser(cap,plainCap,lanes){
  private val p=Module(new SnappyRawTokenParser(cap,plainCap,lanes,true,true,true))
  private val bytes=RegInit(0.U(log2Ceil(cap+1).W));private val extent=Reg(UInt(log2Ceil(cap+1).W))
  private val decoded=Reg(UInt(io.decodedBytes.getWidth.W));private val done=RegInit(false.B)
  private val bad=RegInit(false.B);private val code=Reg(StreamStatus())
  when(io.start){bytes:=0.U;extent:=io.encodedBytes;decoded:=io.decodedBytes;done:=false.B;bad:=false.B}
  p.io.in<>io.in;p.io.header.ready:=true.B;p.io.done.ready:=true.B;io.out<>p.io.out
  when(io.in.fire){val n=bytes+&1.U;bytes:=n
    when(io.in.bits.nBytes=/=1.U || io.in.bits.frameStart=/=(bytes===0.U) || io.in.bits.frameEnd=/=(n===extent)){
      bad:=true.B;code:=StreamStatus.ProtocolViolation}}
  when(p.io.header.fire && p.io.header.bits.sourceBytes=/=decoded){bad:=true.B;code:=StreamStatus.LengthMismatch}
  when(p.io.error.valid){bad:=true.B;code:=p.io.error.bits}
  when(p.io.done.fire){done:=true.B}
  io.done:=done;io.error.valid:=bad;io.error.bits:=code;io.acceptedBytes:=bytes
}

/** Raw Snappy including its varint length prefix, not an SNI1 or Snappy framed file.
  * Known lengths are commands, not extra payload bytes. As for raw LZ4, consumers
  * discard provisional output if a later record or framing check fails.
  */
class SnappyKnownExtentRawDecoder(val maxBlockBytes:Int=4810,val maxDecodedBytes:Int=4096,val tokenLiteralBytes:Int=8,
    val historyBytes:Int=65536,val moduleId:Int=529,val streamRecords:Boolean=true,val registerHistoryTokens:Boolean=false)
    extends KnownExtentRawLzDecoder(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes,historyBytes,moduleId,registerHistoryTokens,
      if(streamRecords)new SnappyIncrementalBlockParser(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes)
      else new SnappyRetainedExtentParser(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes))
