/*
 * ReMoZ | shared / lz | BoundedLzFilePair
 *
 * One frame command, checked internal file edge, and one terminal result.
 * - Definitions: BoundedLzFileProfile.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.experimental.BaseModule
import chisel3.util._
import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{Lz4StoredBitContracts,SnappyStoredBitContracts}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.lz4.Lz4SimpleIntCompressor
import modularhwcomp.pipelines.snappy.SnappySimpleIntCompressor
import modularhwcomp.protocol._

/** A stored-bit (not numeric-conversion) profile. The selected encoder and
  * inverse share a declared file identity and always exchange four-byte beats.
  * This constructor selects implementations; it does not promise timing closure.
  */
final case class BoundedLzFileProfile(format:String,storedFormat:Option[ScalarFormat]=None,
    capacity:Int=4096,compare:LzCompareSchedule=LzCompareSchedule.Serial,
    streamingEnvelope:Boolean=false,residentReplay:Boolean=false) {
  require(Set("L4I1","SNI1").contains(format),"select L4I1 or SNI1; raw blocks are not files")
  require(isPow2(capacity) && capacity>=8 && capacity<=65536,"bounded independent frames require 8--65536 bytes of power-of-two storage")
  storedFormat.foreach(f=>require(Set(8,16,32).contains(ScalarFormatLittleEndian.requireSupported(f))))
  private[lz] val lz4=format=="L4I1"
  private val forward=if(lz4)Lz4StoredBitContracts.compressor(capacity,8,4096,4,true,true,true,true,true,true,true,sourceFormat=storedFormat)
    else SnappyStoredBitContracts.compressor(capacity,8,4096,4,true,true,true,true,true,sourceFormat=storedFormat)
  private val inverse=if(lz4)Lz4StoredBitContracts.decompressor(capacity,8,4,sourceFormat=storedFormat)
    else SnappyStoredBitContracts.decompressor(capacity,8,4,sourceFormat=storedFormat)
  private val scheduleName=compare match {
    case LzCompareSchedule.Serial=>"serial"
    case LzCompareSchedule.RetireIssue=>"retire-issue"
    case LzCompareSchedule.ResponseHandoff=>"response-handoff"
    case LzCompareSchedule.CursorHandoff=>"cursor-handoff"
  }
  val encoderContract:ModuleContract=forward.copy(elaborationParameters=ElaborationParameterBinding.canonical(
    (forward.elaborationParameters.map(p=>p.name->p.value):+("compare-schedule"->scheduleName)): _*))
  val decoderContract:ModuleContract=inverse.copy(
    identity=ModuleIdentity.requireValid("modularhwcomp.pipeline."+format.toLowerCase(java.util.Locale.ROOT)+".packed-inverse"),
    displayName="Execution-committed packed "+format+" inverse",
    ports=inverse.ports.map(p=>if(p.name!="out")p else p.copy(
      payload=p.payload.asInstanceOf[PayloadType.Bytes].copy(bytesPerBeat=4),
      description="up to four exact reconstructed bytes after successful execution")),
    elaborationParameters=ElaborationParameterBinding.canonical("max-decoded-bytes"->capacity.toString,
      "source-format"->storedFormat.map(_.canonicalName).getOrElse("unbound"),"history"->"compact-four-bank-overlap",
      "stream-snappy-records"->(!lz4).toString,"stream-envelope"->streamingEnvelope.toString,
      "resident-history-replay"->residentReplay.toString,"frame-output-guarantee"->"execution-committed"))
}

/** One frame command, checked internal file edge, and one terminal result.
  * inputItems, outputItems and outputBytes count original stored bytes.
  * The passive encoded tap observes accepted internal transfers only.
  * Selective reset may retain the idle encoder's epoch-tagged table on success;
  * a rejected transaction always clears both children.
  */
class BoundedLzFilePair(val profile:BoundedLzFileProfile,val preserveIdleEncoder:Boolean=false,val chainMetadataMiss:Boolean=false,
    val candidateLoad:LzCandidateLoad=LzCandidateLoad.Original) extends Module {
  def this(p:BoundedLzFileProfile,keep:Boolean,chain:Boolean)=this(p,keep,chain,LzCandidateLoad.Original)
  def this(p:BoundedLzFileProfile,keep:Boolean)=this(p,keep,false)
  def this(profile:BoundedLzFileProfile)=this(profile,false)
  private val options=Seq("candidate-miss-issue"->"chained").filter(_=>chainMetadataMiss)++
    Seq("ordered-candidate-lookup"->"pipelined").filter(_=>candidateLoad.pipeline)++
    Seq("window-handoff"->"enabled").filter(_=>candidateLoad.windowHandoff)
  private val encContract=if(options.isEmpty)profile.encoderContract else profile.encoderContract.copy(
    elaborationParameters=ElaborationParameterBinding.canonical((profile.encoderContract.elaborationParameters.map(p=>p.name->p.value)++options):_*))
  val io=IO(new Bundle{
    val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new ByteBeat(1)))
    val out=Decoupled(new ByteBeat(4));val result=Decoupled(new FrameResult(1))
    val encoded=Valid(new ByteBeat(4))
  })
  private val idle::run::report::clear::Nil=Enum(4)
  private val phase=RegInit(idle);private val childReset=reset.asBool || phase===clear
  private val answer=Reg(new FrameResult(1))
  // A successful, retired encoder has no live data but owns an epoch-tagged RAM.
  // Let its next configuration advance the epoch; resetting it triggers a full
  // startup scrub. Never preserve an active child across a rejected transaction.
  private val encoderReset=if(preserveIdleEncoder)reset.asBool || (phase===clear && answer.status=/=StreamStatus.Success) else childReset
  private case class Forward(owner:BaseModule with ContractBoundModule,cfg:DecoupledIO[FrameCommand],
    in:DecoupledIO[ByteBeat],out:DecoupledIO[ByteBeat],result:DecoupledIO[FrameResult])
  private val e=withReset(encoderReset){
    if(profile.lz4){
      val x=Module(new Lz4SimpleIntCompressor(maxFrameBytes=profile.capacity,tokenLiteralBytes=8,tableEntries=4096,outBytes=4,
        useBlockRamCandidateTable=true,useBlockRamCandidateMetadata=true,useRegisteredCompareBoundary=true,useBlockRamSourceStorage=true,
        useBlockRamContainerStorage=true,useDirectTokenBlockSerializer=true,useBlockRamFormatStorage=true,
        sourceFormat=profile.storedFormat,compareSchedule=profile.compare,chainMetadataMiss=chainMetadataMiss,candidateLoad=candidateLoad) with ContractBoundModule{
          override val nativeModuleContract:ModuleContract=encContract})
      Forward(x,x.io.cfg,x.io.in,x.io.out,x.io.result)
    }else{
      val x=Module(new SnappySimpleIntCompressor(maxFrameBytes=profile.capacity,tokenLiteralBytes=8,tableEntries=4096,outBytes=4,
        useBlockRamCandidateTable=true,useBlockRamCandidateMetadata=true,useRegisteredCompareBoundary=true,useBlockRamSourceStorage=true,
        useBlockRamContainerStorage=true,sourceFormat=profile.storedFormat,compareSchedule=profile.compare,chainMetadataMiss=chainMetadataMiss,candidateLoad=candidateLoad) with ContractBoundModule{
          override val nativeModuleContract:ModuleContract=encContract})
      Forward(x,x.io.cfg,x.io.in,x.io.out,x.io.result)
    }
  }
  private val d=withReset(childReset){Module(new PackedLzFileDecoder(format=profile.format,maxDecoded=profile.capacity,
    compactBankAddressing=true,streamSnappyRecords= !profile.lz4,streamEnvelope=profile.streamingEnvelope,
    reuseCommittedHistory=profile.residentReplay) with ContractBoundModule{
      override val nativeModuleContract:ModuleContract=profile.decoderContract})}
  private def entry(k:String,c:ModuleContract)=ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(k,c),c)
  private val ef=entry("encoder",encContract);private val df=entry("decoder",profile.decoderContract)
  private val ledger=new ContractCheckedConnectionLedger(ModuleIdentity.requireValid("modularhwcomp.composition.lz.bounded-file-pair"),Vector(ef,df),
    requireVerifiedPayloadShapes=true)
  ledger.connect(ledger.bindOutput(e.owner,e.out,ef,"out"),ledger.bindInput(d,d.io.in,df,"in"))
  ledger.parentOwnRemaining(ef,"single parent command, original input and encoder verdict")
  ledger.parentOwnRemaining(df,"unknown encoded length, known decoded bound, and execution commit")
  val checkedGraph=ledger.seal()
  io.encoded.valid:=e.out.fire;io.encoded.bits:=e.out.bits
  private val encOK=RegInit(false.B);private val accepted=RegInit(0.U(64.W));private val retired=RegInit(0.U(64.W))
  private val extent=Reg(UInt(64.W));private val tag=Reg(UInt(16.W))
  io.cfg.ready:=phase===idle && e.cfg.ready && d.io.cfg.ready
  e.cfg.valid:=io.cfg.valid && phase===idle && d.io.cfg.ready;e.cfg.bits:=io.cfg.bits
  d.io.cfg.valid:=io.cfg.valid && phase===idle && e.cfg.ready;d.io.cfg.bits:=io.cfg.bits
  d.io.cfg.bits.inputCountKnown:=false.B;d.io.cfg.bits.inputItemCount:=0.U
  when(io.cfg.fire){encOK:=false.B;accepted:=0.U;retired:=0.U;extent:=io.cfg.bits.sourceItemCount;tag:=io.cfg.bits.frameId;phase:=run}
  private val framed=io.in.bits.nBytes===1.U && io.in.bits.frameStart===(accepted===0.U) &&
    io.in.bits.frameEnd===(accepted+1.U===extent)
  e.in.valid:=io.in.valid && phase===run && framed;io.in.ready:=e.in.ready && phase===run;e.in.bits:=io.in.bits
  io.out.bits:=d.io.out.bits;io.out.valid:=phase===run && encOK && d.io.out.valid;d.io.out.ready:=phase===run && encOK && io.out.ready
  private val nextIn=accepted+Mux(io.in.fire,io.in.bits.nBytes,0.U);private val nextOut=retired+Mux(io.out.fire,io.out.bits.nBytes,0.U)
  when(io.in.fire){accepted:=nextIn};when(io.out.fire){retired:=nextOut}
  e.result.ready:=phase===run && !encOK
  d.io.result.ready:=phase===run && (encOK || d.io.result.bits.status=/=StreamStatus.Success)
  when(e.result.fire && e.result.bits.status===StreamStatus.Success){encOK:=true.B}
  private val failedEncoder=e.result.fire && e.result.bits.status=/=StreamStatus.Success
  when(failedEncoder || d.io.result.fire){
    answer:=Mux(failedEncoder,e.result.bits,d.io.result.bits);answer.inputItems:=nextIn
    answer.outputItems(0):=nextOut;answer.outputBytes(0):=nextOut;phase:=report
  }
  when(io.in.fire && !framed){
    answer:=0.U.asTypeOf(new FrameResult(1));answer.status:=StreamStatus.ProtocolViolation;answer.frameId:=tag;answer.sourceId:=526.U
    answer.inputItems:=nextIn;phase:=report
  }
  io.result.bits:=answer;io.result.valid:=phase===report
  when(io.result.fire){phase:=clear};when(phase===clear){phase:=idle}
}
