/*
 * ReMoZ | storage | ElasticBuffer
 *
 * Buffer transactions without a combinational data bypass.
 * - Input: in accepts an item when space is available.
 * - Output: out holds the oldest item until the consumer accepts it.
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._

/**
  * Small reusable Decoupled buffer used to cut ready/valid timing paths.
  *
  * The default pipelined-full mode permits replacement of the last occupied
  * slot. Set `isolateReady` to remove the consumer-to-producer ready path; two
  * entries retain one-transfer-per-cycle operation while partly occupied.
  * `flow` stays disabled so input valid/data never bypass the registers.
  */
class ElasticBuffer[T <: Data](
    gen: T,
    entries: Int = 2,
    isolateReady: Boolean = false
) extends Module {
  require(entries >= 1, "ElasticBuffer entries must be positive")
  require(!isolateReady || entries >= 2,
    "ready isolation needs two entries to retain steady-state throughput")

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(gen))
    val out = Decoupled(gen)
  })

  private val queue = Module(new Queue(
    gen, entries = entries, pipe = !isolateReady, flow = false))
  queue.io.enq <> io.in
  io.out <> queue.io.deq
}
