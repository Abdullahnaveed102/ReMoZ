/*
 * ReMoZ | shared / lz | KnownExtentLzParser
 *
 * - Inputs: start (Bool), encodedBytes (UInt), decodedBytes (UInt), in (ByteBeat).
 * - Outputs: out (LzToken), done (Bool), error (StreamStatus), acceptedBytes (UInt).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Known command extents, byte-wise ingress and checked LZ tokens. The owner
  * clears parser-private queues after every terminal result, including errors.
  */
abstract class KnownExtentLzParser(encodedCapacity:Int,decodedCapacity:Int,literalLanes:Int) extends Module {
  require(encodedCapacity>=1 && decodedCapacity>=1 && literalLanes>=1 && literalLanes<=decodedCapacity)
  private val bw=math.max(1,log2Ceil(encodedCapacity+1))
  private val dw=math.max(5,log2Ceil(decodedCapacity+1))
  val io = IO(new Bundle {
    val start = Input(Bool())
    val encodedBytes = Input(UInt(bw.W))
    val decodedBytes = Input(UInt(dw.W))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new LzToken(literalLanes))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
    val acceptedBytes = Output(UInt(bw.W))
  })
}
