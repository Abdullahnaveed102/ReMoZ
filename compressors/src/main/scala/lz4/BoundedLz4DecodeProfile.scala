/*
 * ReMoZ | lz4 | BoundedLz4DecodeProfile
 *
 * One configuration owns the instantiated datapath, its byte-format identity, and its
 * output policy.
 * - Methods: byteDecoder, typedDecoder.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.api.{FrameOutputGuarantee,ScalarFormat}
import modularhwcomp.api.FrameOutputGuarantee._
import modularhwcomp.adapters.{ScalarFormatLittleEndian,ScalarFormatLittleEndianParser}
import modularhwcomp.manifest.{Lz4StoredBitContracts,ScalarFormatTransportContracts}
import modularhwcomp.manifest.schema._
import modularhwcomp.manifest.registry._
import modularhwcomp.protocol._

/** One configuration owns the instantiated datapath, its byte-format identity,
  * and its output policy. Width alone does not identify a scalar format.
  * The L4I1 header stores the width, not the signedness or floating-point type;
  * the producer must publish the same stored-bit format as the consumer.
  */
final case class BoundedLz4DecodeProfile(format:ScalarFormat,guarantee:FrameOutputGuarantee,
    maxDecodedBytes:Int=4096,inBytes:Int=4,tokenLiteralBytes:Int=8) {
  val width:Int=ScalarFormatLittleEndian.requireSupported(format)
  require(Set(8,16,32).contains(width),"L4I1 headers support 8, 16 or 32 stored bits")
  require(guarantee!=null && isPow2(maxDecodedBytes) && maxDecodedBytes>=4 && maxDecodedBytes<=65536)
  require(inBytes>=1 && inBytes<=64 && tokenLiteralBytes>=1 && tokenLiteralBytes<=maxDecodedBytes)
  val contract:ModuleContract={
    val base=Lz4StoredBitContracts.decompressor(maxFrameBytes=maxDecodedBytes,tokenLiteralBytes=tokenLiteralBytes,inBytes=inBytes,sourceFormat=Some(format))
    base.copy(identity=ModuleIdentity.requireValid("modularhwcomp.pipeline.lz4.checked-envelope-inverse"),
      displayName="Independently validated bounded L4I1 inverse",elaborationParameters=ElaborationParameterBinding.canonical(
        "frame-output-guarantee"->guarantee.id,"in-bytes"->inBytes.toString,"max-decoded-bytes"->maxDecodedBytes.toString,
        "source-format"->format.canonicalName,"token-literal-bytes"->tokenLiteralBytes.toString))
  }
  /** Call inside Module(...) or a Chisel generator. The raw command still
    * uses byte counts. A typed parent must enforce its declared element width.
    */
  def byteDecoder(minimum:FrameOutputGuarantee,moduleId:Int=521):ContractL4i1ByteDecoder={
    guarantee.requireFor(minimum)
    new ContractL4i1ByteDecoder(this,moduleId)
  }
  def typedDecoder(minimum:FrameOutputGuarantee=InputValidated,moduleId:Int=521):TypedL4i1Decoder=
    new TypedL4i1Decoder(this,minimum,moduleId)
}

class ContractL4i1ByteDecoder(val selected:BoundedLz4DecodeProfile,id:Int)
  extends Lz4ValidatedEnvelopeDecoder(selected.maxDecodedBytes,selected.inBytes,selected.guarantee==ExecutionCommitted,
    selected.tokenLiteralBytes,id,selected.guarantee==InputValidated) with ContractBoundModule {
  override val nativeModuleContract:ModuleContract=selected.contract
}

/** Complete stored-bit L4I1 decoder with a checked byte-to-scalar connection.
  * A success result is not visible until the consumer accepts the last scalar.
  * No numerical conversion is performed. Counts on `cfg` remain byte counts;
  * result.outputItems counts scalars, result.outputBytes counts source bytes.
  */
class TypedL4i1Decoder(val profile:BoundedLz4DecodeProfile,val minimum:FrameOutputGuarantee=InputValidated,
    val moduleId:Int=521) extends Module {
  profile.guarantee.requireFor(minimum)
  profile.guarantee.requireFor(InputValidated) // the scalar consumer cannot roll back a rejected prefix
  val io=IO(new Bundle {
    val cfg=Flipped(Decoupled(new FrameCommand));val in=Flipped(Decoupled(new ByteBeat(profile.inBytes)))
    val out=Decoupled(new SampleBeat(1,profile.width));val result=Decoupled(new FrameResult(1))
  })
  private val decoder=Module(profile.byteDecoder(minimum,moduleId))
  private val resetParser=reset.asBool || (io.result.fire && io.result.bits.status=/=StreamStatus.Success)
  private val parser=withReset(resetParser){Module(new ScalarFormatLittleEndianParser(profile.format) with ContractBoundModule {
    override val nativeModuleContract:ModuleContract=ScalarFormatTransportContracts.parser(profile.format)
  })}
  private def entry(key:String,c:ModuleContract)=ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key,c),c)
  private val d=entry("decoder",profile.contract);private val p=entry("parser",ScalarFormatTransportContracts.parser(profile.format))
  private val wiring=new ContractCheckedConnectionLedger(ModuleIdentity.requireValid("modularhwcomp.composition.lz4.validated-typed-inverse"),
    Vector(d,p),requireVerifiedPayloadShapes=true)
  wiring.connect(wiring.bindOutput(decoder,decoder.io.out,d,"out"),wiring.bindInput(parser,parser.io.in,p,"in"))
  wiring.parentOwnRemaining(d,"parent checks the typed command, supplies L4I1 bytes, and waits for result retirement")
  wiring.parentOwnRemaining(p,"parent retires reconstructed scalars and observes byte-alignment errors")
  val checkedGraph:CheckedPhysicalConnectionGraph=wiring.seal()
  decoder.io.in<>io.in;io.out<>parser.io.out
  decoder.io.cfg<>io.cfg
  // Invalidate an incompatible runtime width using the decoder's existing
  // UnsupportedConfig path (no input is consumed and frameId is retained).
  decoder.io.cfg.bits.elementBits:=Mux(io.cfg.bits.elementBits===profile.width.U,io.cfg.bits.elementBits,0.U)
  private val count=RegInit(0.U(log2Ceil(profile.maxDecodedBytes+1).W))
  when(io.cfg.fire){count:=0.U};when(io.out.fire){count:=count+1.U}
  private val bytes=count << log2Ceil(profile.width/8)
  private val r=decoder.io.result.bits;private val ok=r.status===StreamStatus.Success
  private val retired= !parser.io.out.valid && (!ok || bytes===r.outputBytes(0))
  io.result.valid:=decoder.io.result.valid && retired;decoder.io.result.ready:=io.result.ready && retired
  io.result.bits:=r;io.result.bits.outputItems(0):=count;io.result.bits.outputBytes(0):=bytes
  assert(!parser.io.error.valid,"a validated, width-aligned L4I1 frame cannot end with a partial scalar")
}
