/*
 * ReMoZ | shared / lz | PackedLzFileDecoder
 * Matched complete, transaction-committed L4I1/SNI1 inverse designs.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{ByteUnpacker,DenseByteCoalescer}
import modularhwcomp.formats.common.{IntCodecContainerReader,StreamingIntCodecContainerReader}
import modularhwcomp.formats.lz4.Lz4IncrementalBlockParser
import modularhwcomp.formats.snappy.{SnappyIncrementalBlockParser,SnappyRawTokenParser}
import modularhwcomp.infrastructure.{CommittedByteFrameReplay,ResidentDenseFrameReplay}
import modularhwcomp.protocol._

/** Matched complete, transaction-committed L4I1/SNI1 inverse designs. The
  * envelope, raw grammar and terminal accounting remain codec-specific where
  * needed. Both formats use the same history choice, dense transport and commit
  * module. Both history choices expose identical four-byte packed transfers,
  * so changing the replay datapath does not require a different user bus.
  * Captured frame size and terminal byte counts are in original stored bytes.
  */
class PackedLzFileDecoder(val format:String="L4I1",val banked:Boolean=true,val overlapReads:Boolean=true,
    val maxDecoded:Int=4096,val literalLanes:Int=8,val moduleId:Int=525,val compactBankAddressing:Boolean=false,
    val streamSnappyRecords:Boolean=false,val streamEnvelope:Boolean=false,val reuseCommittedHistory:Boolean=false,
    val drainRejectedFile:Boolean=false) extends Module {
  def this(format:String,banked:Boolean,overlapReads:Boolean,maxDecoded:Int,literalLanes:Int,moduleId:Int,compact:Boolean,snappy:Boolean,envelope:Boolean,resident:Boolean)=
    this(format,banked,overlapReads,maxDecoded,literalLanes,moduleId,compact,snappy,envelope,resident,false)
  def this(format:String,banked:Boolean,overlapReads:Boolean,maxDecoded:Int,literalLanes:Int,moduleId:Int,compact:Boolean,snappy:Boolean,envelope:Boolean)=
    this(format,banked,overlapReads,maxDecoded,literalLanes,moduleId,compact,snappy,envelope,false)
  def this(format:String,banked:Boolean,overlapReads:Boolean,maxDecoded:Int,literalLanes:Int,moduleId:Int,compact:Boolean,snappy:Boolean)=
    this(format,banked,overlapReads,maxDecoded,literalLanes,moduleId,compact,snappy,false)
  def this(format:String,banked:Boolean,overlapReads:Boolean,maxDecoded:Int,literalLanes:Int,moduleId:Int,compact:Boolean)=
    this(format,banked,overlapReads,maxDecoded,literalLanes,moduleId,compact,false)
  def this(format:String,banked:Boolean,overlapReads:Boolean,maxDecoded:Int,literalLanes:Int,moduleId:Int)=
    this(format,banked,overlapReads,maxDecoded,literalLanes,moduleId,false)
  require(!compactBankAddressing || banked,"compact four-bank addressing needs the banked history implementation")
  require(!reuseCommittedHistory || banked,"resident replay needs an addressable retained frame")
  require(!drainRejectedFile || streamEnvelope,"the retained envelope already consumes rejected files")
  require(!streamSnappyRecords || format=="SNI1","the incremental Snappy grammar requires an SNI1 payload")
  require(Set("L4I1","SNI1").contains(format) && maxDecoded>=8 && maxDecoded<=65536 && isPow2(maxDecoded))
  require(literalLanes>=1 && literalLanes<=maxDecoded && literalLanes<=64 && moduleId>=0 && moduleId<65536)
  private val lz4=format=="L4I1";private val cap=if(lz4)maxDecoded+maxDecoded/255+32 else maxDecoded+maxDecoded/6+32
  private val maxFile=cap+24;private val ow=log2Ceil(maxDecoded+1)
  val io=IO(new Bundle {val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new ByteBeat(4)))
    val out=Decoupled(new ByteBeat(4));val result=Decoupled(new FrameResult(1))})
  private val idle::collect::configure::body::commitVerdict::replay::report::clear::drain::Nil=Enum(9)
  private val phase=RegInit(idle);private val childReset=reset.asBool || phase===clear
  private val unpack=withReset(childReset){Module(new ByteUnpacker(4))}
  private val (envIn,envHeader,envOut,envError,envClosed)=if(streamEnvelope){
    val e=withReset(childReset){Module(new StreamingIntCodecContainerReader(cap,maxDecoded,format.map(_.toInt).toSeq,drainRejectedFile))}
    (e.io.in,e.io.header,e.io.out,e.io.error,e.io.closed)
  }else{
    val e=withReset(childReset){Module(new IntCodecContainerReader(cap,maxDecoded,format.map(_.toInt).toSeq,true,true))}
    (e.io.in,e.io.header,e.io.out,e.io.error,true.B)
  }
  private val lease=WireDefault(false.B);private val alignedRead=WireDefault(false.B)
  private val alignedRow=WireDefault(0.U(log2Ceil(maxDecoded/4).W));private val alignedData=WireDefault(0.U(32.W))
  private val (commitStart,commitIn,commitTerminal,commitDescriptor,commitOut,commitResult)=if(reuseCommittedHistory){
    val c=withReset(childReset){Module(new ResidentDenseFrameReplay(4,maxDecoded))}
    lease:=c.io.lease;alignedRead:=c.io.read;alignedRow:=c.io.row;c.io.data:=alignedData
    (c.io.start,c.io.in,c.io.terminal,c.io.descriptor,c.io.out,c.io.outcome)
  }else{
    val c=withReset(childReset){Module(new CommittedByteFrameReplay(4,maxDecoded/4))}
    (c.io.start,c.io.in,c.io.terminal,c.io.descriptor,c.io.out,c.io.outcome)
  }
  private val cmd=Reg(new FrameCommand);private val encoded=Reg(UInt(log2Ceil(cap+1).W));private val decoded=Reg(UInt(ow.W))
  private val accepted=RegInit(0.U(log2Ceil(maxFile+5).W));private val closed=RegInit(false.B);private val verdict=Reg(StreamStatus())
  private val rec=Reg(new FrameResult(1));private val records=RegInit(0.U(32.W));private val captured=RegInit(0.U(ow.W));private val ended=RegInit(false.B)
  private val parserDone=RegInit(false.B);private val historyDone=RegInit(false.B)
  private def finish(code:StreamStatus.Type,tag:UInt,ib:UInt,ob:UInt,blocks:UInt):Unit={
    rec.status:=code;rec.frameId:=tag;rec.sourceId:=moduleId.U;rec.inputItems:=ib;rec.outputItems(0):=ob;rec.outputBytes(0):=ob;rec.blockCount:=blocks;phase:=report
  }
  io.result.valid:=phase===report;io.result.bits:=rec;io.cfg.ready:=phase===idle
  when(io.cfg.fire){val b=io.cfg.bits;cmd:=b;closed:=false.B;accepted:=0.U;captured:=0.U;ended:=false.B;parserDone:=false.B;historyDone:=false.B;records:=0.U
    val ok=b.contractVersion===ProtocolVersion.current.U && !b.signedData && !b.flags.orR && (b.elementBits===8.U || b.elementBits===16.U || b.elementBits===32.U) &&
      (!b.inputCountKnown || (b.inputItemCount>=25.U && b.inputItemCount<=maxFile.U)) && (!b.sourceCountKnown || b.sourceItemCount<=maxDecoded.U)
    when(ok){phase:=collect}.otherwise{finish(StreamStatus.UnsupportedConfig,b.frameId,0.U,0.U,0.U)}
  }
  private val following=accepted+&io.in.bits.nBytes
  private val protocol=io.in.bits.nBytes.orR && io.in.bits.nBytes<=4.U && io.in.bits.frameStart===(accepted===0.U)
  private val sizeOK= !cmd.inputCountKnown || (following<=cmd.inputItemCount && io.in.bits.frameEnd===(following===cmd.inputItemCount))
  private val validBeat=protocol && sizeOK && following<=maxFile.U
  private val ingest=phase===collect || (streamEnvelope.B && (phase===configure || phase===body || phase===drain))
  private val accepting=ingest && !closed && !envError.valid
  io.in.ready:=accepting && (!validBeat || unpack.io.in.ready);unpack.io.in.bits:=io.in.bits;unpack.io.in.valid:=accepting && io.in.valid && validBeat
  private val received=if(streamEnvelope) Mux(io.in.fire,following,accepted) else accepted
  when(io.in.fire){accepted:=following
    when(!validBeat){finish(Mux(!protocol,StreamStatus.ProtocolViolation,Mux(following>maxFile.U,StreamStatus.CapacityExceeded,StreamStatus.LengthMismatch)),cmd.frameId,following,0.U,0.U)}
      .elsewhen(io.in.bits.frameEnd){closed:=true.B}}
  envIn<>unpack.io.out;envHeader.ready:=phase===collect && !envError.valid
  when(envHeader.fire){val h=envHeader.bits
    when(h.elementBits=/=cmd.elementBits || (cmd.sourceCountKnown && h.sourceBytes=/=cmd.sourceItemCount)){
      if(streamEnvelope){verdict:=StreamStatus.LengthMismatch;phase:=drain}
      else{finish(StreamStatus.LengthMismatch,cmd.frameId,received,0.U,0.U)}}
      .otherwise{encoded:=h.payloadBytes;decoded:=h.sourceBytes;phase:=configure}}
  when(phase===collect && envError.valid){finish(envError.bits,cmd.frameId,accepted,0.U,0.U)}

  private val hc=Wire(Decoupled(new FrameCommand));private val ht=Wire(Decoupled(new LzToken(literalLanes)));private val hr=Wire(Decoupled(new FrameResult(1)))
  private val bytes=Wire(Decoupled(new ByteBeat(4)))
  if(banked){val h=withReset(childReset){Module(new BankedLzHistoryReplay(literalLanes,maxDecoded,maxDecoded,overlapReads,moduleId,compactBankAddressing,reuseCommittedHistory))}
    h.resident.foreach{r=>r.lease:=lease;r.read:=alignedRead;r.row:=alignedRow;alignedData:=r.data}
    h.io.cfg<>hc;h.io.in<>ht;hr<>h.io.result;bytes<>h.io.out
  }else{val h=withReset(childReset){Module(new LzHistoryReplay(literalLanes,maxDecoded,moduleId,useBlockRamHistory=true,overlapTokenHandoff=true))}
    h.io.cfg<>hc;h.io.in<>ht;hr<>h.io.result;bytes.valid:=h.io.out.valid;h.io.out.ready:=bytes.ready
    bytes.bits.data:=h.io.out.bits.data;bytes.bits.nBytes:=h.io.out.bits.nBytes;bytes.bits.frameStart:=h.io.out.bits.frameStart;bytes.bits.frameEnd:=h.io.out.bits.frameEnd}
  private val nonempty=decoded.orR
  hc.bits:=cmd;hc.bits.elementBits:=8.U;hc.bits.sourceCountKnown:=true.B;hc.bits.sourceItemCount:=decoded;hc.bits.inputCountKnown:=false.B;hc.bits.inputItemCount:=0.U
  hc.valid:=phase===configure && (!nonempty || commitStart.ready);commitStart.valid:=phase===configure && nonempty && hc.ready;commitStart.bits:=cmd.frameId
  when(hc.fire){phase:=body}
  private val parseComplete=WireDefault(false.B);private val parseError=Wire(Valid(StreamStatus()));private val numRecords=WireDefault(0.U(32.W))
  if(lz4){val p=withReset(childReset){Module(new Lz4IncrementalBlockParser(cap,maxDecoded,literalLanes))}
    p.io.start:=hc.fire;p.io.encodedBytes:=encoded;p.io.decodedBytes:=decoded
    p.io.in.bits:=envOut.bits;p.io.in.valid:=phase===body && envOut.valid;envOut.ready:=phase===body && p.io.in.ready
    ht.bits:=p.io.out.bits;ht.valid:=phase===body && p.io.out.valid;p.io.out.ready:=phase===body && ht.ready
    parseComplete:=p.io.done;parseError:=p.io.error;numRecords:=1.U
  }else if(streamSnappyRecords){
    val p=withReset(childReset){Module(new SnappyIncrementalBlockParser(cap,maxDecoded,literalLanes))}
    p.io.start:=hc.fire;p.io.encodedBytes:=encoded;p.io.decodedBytes:=decoded
    p.io.in.bits:=envOut.bits;p.io.in.valid:=phase===body && envOut.valid;envOut.ready:=phase===body && p.io.in.ready
    ht.bits:=p.io.out.bits;ht.valid:=phase===body && p.io.out.valid;p.io.out.ready:=phase===body && ht.ready
    parseComplete:=p.io.done;parseError:=p.io.error;numRecords:=p.recordCount
  }else{val p=withReset(childReset){Module(new SnappyRawTokenParser(cap,maxDecoded,literalLanes,true,true,true))}
    p.io.in.bits:=envOut.bits;p.io.in.valid:=phase===body && envOut.valid;envOut.ready:=phase===body && p.io.in.ready
    ht.bits:=p.io.out.bits;ht.valid:=phase===body && p.io.out.valid;p.io.out.ready:=phase===body && ht.ready
    p.io.header.ready:=phase===body;p.io.done.ready:=phase===body
    val mismatch=p.io.header.fire && p.io.header.bits.sourceBytes=/=decoded
    parseComplete:=p.io.done.fire;parseError.valid:=p.io.error.valid || mismatch;parseError.bits:=Mux(mismatch,StreamStatus.LengthMismatch,p.io.error.bits)
    numRecords:=p.io.done.bits.recordCount}
  hr.ready:=phase===body && !historyDone
  private val toPublish=if(reuseCommittedHistory)bytes else {
    val coalesce=withReset(childReset){Module(new DenseByteCoalescer(4))}
    coalesce.io.in.bits:=bytes.bits;coalesce.io.in.valid:=phase===body && bytes.valid;bytes.ready:=phase===body && coalesce.io.in.ready
    coalesce.io.out
  }
  commitIn.bits:=toPublish.bits;commitIn.valid:=phase===body && nonempty && toPublish.valid;toPublish.ready:=phase===body && nonempty && commitIn.ready
  private val wrote=commitIn.fire;private val nextCaptured=captured+Mux(wrote,commitIn.bits.nBytes,0.U);private val nowEnded=ended || (wrote && commitIn.bits.frameEnd)
  when(wrote){captured:=nextCaptured;ended:=nowEnded}
  when(phase===body){
    when(parseComplete){parserDone:=true.B;records:=numRecords};when(hr.fire){historyDone:=true.B}
    val bad= parseError.valid || (hr.fire && hr.bits.status=/=StreamStatus.Success)
    val complete=(parserDone || parseComplete) && (historyDone || hr.fire) && (!nonempty || nowEnded) && envClosed
    when(bad || complete){val code=Mux(bad,Mux(parseError.valid,parseError.bits,hr.bits.status),Mux(nextCaptured===decoded,StreamStatus.Success,StreamStatus.LengthMismatch))
      when(streamEnvelope.B && bad && !envClosed){verdict:=code;phase:=drain}
      .elsewhen(nonempty){verdict:=code;phase:=commitVerdict}.otherwise{finish(code,cmd.frameId,received,0.U,Mux(code===StreamStatus.Success,Mux(parseComplete,numRecords,records),0.U))}}
  }
  commitTerminal.valid:=phase===commitVerdict;commitTerminal.bits:=0.U.asTypeOf(new FrameResult(1));commitTerminal.bits.frameId:=cmd.frameId
  commitTerminal.bits.status:=verdict;commitTerminal.bits.outputBytes(0):=captured;commitTerminal.bits.outputItems(0):=captured
  when(commitTerminal.fire){phase:=replay}
  commitDescriptor.ready:=phase===replay;io.out<>commitOut;commitResult.ready:=phase===replay
  when(commitResult.fire){val e=commitResult.bits;finish(e.status,cmd.frameId,accepted,e.replayedBytes,Mux(e.status===StreamStatus.Success,records,0.U))}
  // Any transport fault dominates speculative decoding. The unexposed private
  // commit buffer is discarded on the normal per-transaction child reset.
  if(streamEnvelope){
    // Even after a raw-grammar error, check the rest of the envelope. This
    // preserves outer malformed-length precedence without retaining the input.
    when(phase===drain){envOut.ready:=true.B;when(envClosed){finish(verdict,cmd.frameId,received,0.U,0.U)}}
    when(ingest && (envError.valid || (io.in.fire && !validBeat))){
      val code=Mux(!protocol,StreamStatus.ProtocolViolation,Mux(following>maxFile.U,StreamStatus.CapacityExceeded,StreamStatus.LengthMismatch))
      finish(Mux(envError.valid,envError.bits,code),cmd.frameId,Mux(io.in.fire,following,accepted),0.U,0.U)
    }
  }
  when(io.result.fire){phase:=clear};when(phase===clear){phase:=idle}
}
