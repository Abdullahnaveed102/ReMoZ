/*
 * ReMoZ | adapters | DenseByteCoalescer
 * Repack arbitrary contiguous low-order byte groups into full beats except at frame end.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.ByteBeat

/** Repack arbitrary contiguous low-order byte groups into full beats except at
  * frame end. There is no cross-frame mixing. A stalled output remains stable
  * while later data enters the second half of the reservoir. Connected parents
  * are responsible for valid input sizes/markers and for clearing an aborted
  * partial frame; no input or output byte count is inferred from padding.
  */
class DenseByteCoalescer(val lanes:Int=4) extends Module {
  require(lanes>=2 && lanes<=16 && isPow2(lanes))
  val io=IO(new Bundle {val in=Flipped(Decoupled(new ByteBeat(lanes)));val out=Decoupled(new ByteBeat(lanes))})
  private val buf=RegInit(0.U((16*lanes).W));private val used=RegInit(0.U(log2Ceil(2*lanes+1).W))
  private val closed=RegInit(false.B);private val firstOut=RegInit(true.B);private val firstIn=RegInit(true.B)
  private val n=Mux(used>=lanes.U,lanes.U,used)
  io.out.valid:=used>=lanes.U || (closed && used=/=0.U)
  io.out.bits.data:=buf(8*lanes-1,0);io.out.bits.nBytes:=n;io.out.bits.frameStart:=firstOut;io.out.bits.frameEnd:=closed && used<=lanes.U
  private val after=Mux(io.out.fire,used-n,used);private val rem=Mux(io.out.fire,buf>>(8*lanes),buf)
  io.in.ready:= !closed && after<=lanes.U
  private val clean=VecInit((0 until lanes).map(i=>Mux(i.U<io.in.bits.nBytes,io.in.bits.data(8*i+7,8*i),0.U(8.W)))).asUInt
  when(io.in.fire){
    assert(io.in.bits.nBytes>0.U && io.in.bits.nBytes<=lanes.U && io.in.bits.frameStart===firstIn)
    firstIn:=false.B;when(io.in.bits.frameEnd){closed:=true.B}
    used:=after+io.in.bits.nBytes;buf:=rem | (clean << (after<<3))
  }.elsewhen(io.out.fire){used:=after;buf:=rem}
  when(io.out.fire){
    firstOut:=false.B
    when(io.out.bits.frameEnd){firstOut:=true.B;firstIn:=true.B;closed:=false.B;buf:=0.U;used:=0.U}
  }
}
