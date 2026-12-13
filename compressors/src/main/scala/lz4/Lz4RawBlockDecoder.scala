/*
 * ReMoZ | lz4 | Lz4RawBlockDecoder
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult), parserDone (Bool), parserError
 *   (StreamStatus).
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.families.lz.LzHistoryReplay
import modularhwcomp.formats.lz4.Lz4BlockTokenParser
import modularhwcomp.protocol._

/**
  * Raw standard-LZ4 block decoder boundary used for matched baseline studies.
  *
  * Unlike `Lz4SimpleIntDecompressor`, this boundary deliberately omits the
  * project L4I1 container. A caller supplies the decoded byte count through the
  * ordinary frame command and sends exactly one framed raw LZ4 block. The same
  * reusable parser-to-token and token-to-history path remains intact, making
  * the I/O boundary comparable to byte-wide external LZ4 decoder baselines.
  *
  * Parser failures are exposed independently because a parser cannot safely
  * manufacture a successful history result. The matched R4 comparison uses
  * valid raw blocks; complete pipeline wrappers retain their own coordinated
  * error/recovery policy.
  */
class Lz4RawBlockDecoder(
    val maxBlockBytes: Int = 4144,
    val maxDecodedBytes: Int = 4096,
    val tokenLiteralBytes: Int = 8,
    val historyBytes: Int = 65536,
    val moduleId: Int = 523,
    val useBlockRamStorage: Boolean = true,
    val useBlockRamHistory: Boolean = true,
    val forwardFormatRamResponse: Boolean = false,
    val overlapHistoryTokenHandoff: Boolean = false
) extends Module {
  require(maxBlockBytes >= 1)
  require(maxDecodedBytes >= 1)
  require(historyBytes >= maxDecodedBytes && isPow2(historyBytes))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
    val parserDone = Output(Bool())
    val parserError = Valid(StreamStatus())
  })

  val parser = Module(new Lz4BlockTokenParser(
    maxBlockBytes = maxBlockBytes,
    maxDecodedBytes = maxDecodedBytes,
    tokenLiteralBytes = tokenLiteralBytes,
    useBlockRamStorage = useBlockRamStorage,
    forwardRamResponse = forwardFormatRamResponse))
  val history = Module(new LzHistoryReplay(
    maxLiteralBytes = tokenLiteralBytes,
    historyBytes = historyBytes,
    moduleId = moduleId,
    useBlockRamHistory = useBlockRamHistory,
    overlapTokenHandoff = overlapHistoryTokenHandoff))

  parser.io.in <> io.in
  // The external input count is a byte count, whereas the replay engine's
  // input domain is the parser's variable number of LZ tokens. Preserve the
  // original decoded extent but intentionally mark the token count unknown.
  history.io.cfg.valid := io.cfg.valid
  history.io.cfg.bits := io.cfg.bits
  history.io.cfg.bits.inputCountKnown := false.B
  history.io.cfg.bits.inputItemCount := 0.U
  io.cfg.ready := history.io.cfg.ready
  history.io.in <> parser.io.out
  io.out <> history.io.out
  io.result <> history.io.result
  io.parserDone := parser.io.done
  io.parserError := parser.io.error

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(cap: Int, decoded: Int, lanes: Int, history: Int, id: Int, rb: Boolean, rh: Boolean) =
    this(cap, decoded, lanes, history, id, rb, rh, false, false)
  def this(cap: Int, decoded: Int, lanes: Int, history: Int, id: Int, rb: Boolean, rh: Boolean, forward: Boolean) =
    this(cap, decoded, lanes, history, id, rb, rh, forward, false)
}

object EmitLz4RawBlockDecoderU280R4 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4RawBlockDecoder(),
    Array("--target-dir", "build/lz4_raw_block_decoder_u280_r4"))
}
