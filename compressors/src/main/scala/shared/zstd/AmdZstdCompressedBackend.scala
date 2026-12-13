/*
 * ReMoZ | shared / zstd | AmdZstdCompressedBackend
 *
 * Location and provenance of the two externally generated, V80-qualified RTL tops.
 * - Method: desiredName.
 */

package modularhwcomp.formats.zstd

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/**
  * Location and provenance of the two externally generated, V80-qualified RTL
  * tops. The generated Verilog is intentionally not copied into the Chisel
  * source tree: integrators add these retained files to the same Vivado source
  * set as the emitted wrapper.
  */
object AmdZstdQualifiedRtl {
  val SourceTag = "v2022.1_update3"
  val SourceCommit = "1204c74cf86ff1e54e0933849328cb9ef7ae7fa6"
  val EncoderTop = "amdZstdCompressCore"
  val DecoderTop = "amdZstdDecompressCore"
  val EncoderProject =
    "vivado_hardware_module_test/hls/amd_zstd_compress/" +
      "zstd_compress_ii2_synth.prj/sol1/syn/verilog"
  val EncoderHuffmanIi4Project =
    "vivado_hardware_module_test/hls/amd_zstd_compress/" +
      "zstd_compress_huffman_ii4_synth.prj/sol1/syn/verilog"
  val DecoderProject =
    "vivado_hardware_module_test/hls/amd_zstd_decompress/" +
      "zstd_decompress_registered_recurrences_synth.prj/sol1/syn/verilog"
}

/** Exact port declaration of the retained AMD compressed-Zstd encoder top. */
private[zstd] class AmdZstdCompressCoreBlackBox extends BlackBox {
  override def desiredName: String = AmdZstdQualifiedRtl.EncoderTop

  val io = IO(new Bundle {
    val ap_clk = Input(Clock())
    val ap_rst = Input(Bool())
    val ap_start = Input(Bool())
    val ap_done = Output(Bool())
    val ap_idle = Output(Bool())
    val ap_ready = Output(Bool())
    val inStream_dout = Input(UInt(9.W))
    val inStream_empty_n = Input(Bool())
    val inStream_read = Output(Bool())
    val outStream_din = Output(UInt(35.W))
    val outStream_full_n = Input(Bool())
    val outStream_write = Output(Bool())
  })
}

/** Exact port declaration of the retained AMD compressed-Zstd decoder top. */
private[zstd] class AmdZstdDecompressCoreBlackBox extends BlackBox {
  override def desiredName: String = AmdZstdQualifiedRtl.DecoderTop

  val io = IO(new Bundle {
    val ap_clk = Input(Clock())
    val ap_rst = Input(Bool())
    val ap_start = Input(Bool())
    val ap_done = Output(Bool())
    val ap_idle = Output(Bool())
    val ap_ready = Output(Bool())
    val inStream_dout = Input(UInt(32.W))
    val inStream_empty_n = Input(Bool())
    val inStream_read = Output(Bool())
    val inStrobe_dout = Input(UInt(4.W))
    val inStrobe_empty_n = Input(Bool())
    val inStrobe_read = Output(Bool())
    val outStream_din = Output(UInt(72.W))
    val outStream_full_n = Input(Bool())
    val outStream_write = Output(Bool())
  })
}

/**
  * Canonical scalar-byte boundary around the selected AMD Zstandard encoder.
  *
  * The wrapper changes only physical stream widths and lifecycle signaling.
  * LZ77 matching, Huffman coding, FSE sequence coding, raw/compressed block
  * selection, and RFC 8878 frame generation remain in the pinned upstream HLS
  * core. A malformed public frame aborts and resets the active core; no output
  * from that transaction is reported as a successful canonical frame.
  */
class AmdZstdCompressedFrameEncoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val inputAdapter = Module(new AmdZstdEncoderInputAdapter)
  private val outputAdapter = Module(new AmdZstdEncoderOutputAdapter)
  private val core = Module(new AmdZstdCompressCoreBlackBox)

  private val runningReg = RegInit(false.B)
  private val startHoldReg = RegInit(false.B)
  private val coreDoneSeenReg = RegInit(false.B)
  private val outputDoneSeenReg = RegInit(false.B)

  io.in <> inputAdapter.io.in
  io.out <> outputAdapter.io.out

  private val adapterFault =
    inputAdapter.io.error.valid || outputAdapter.io.error.valid
  private val backendReset = reset.asBool || adapterFault
  inputAdapter.io.abort := adapterFault
  outputAdapter.io.abort := adapterFault

  core.io.ap_clk := clock
  core.io.ap_rst := backendReset
  core.io.ap_start := startHoldReg

  core.io.inStream_dout := inputAdapter.io.out.bits
  core.io.inStream_empty_n := runningReg && inputAdapter.io.out.valid
  inputAdapter.io.out.ready := runningReg && core.io.inStream_read

  outputAdapter.io.in.valid := runningReg && core.io.outStream_write
  outputAdapter.io.in.bits := core.io.outStream_din
  core.io.outStream_full_n := runningReg && outputAdapter.io.in.ready

  io.error.valid := adapterFault
  io.error.bits := Mux(
    inputAdapter.io.error.valid,
    inputAdapter.io.error.bits,
    outputAdapter.io.error.bits
  )
  io.busy := runningReg || startHoldReg

  private val legalFirstByte =
    io.in.bits.nBytes === 1.U && io.in.bits.frameStart
  private val requestStart =
    !runningReg && io.in.valid && legalFirstByte && !adapterFault
  private val transactionComplete =
    (coreDoneSeenReg || core.io.ap_done) &&
      (outputDoneSeenReg || outputAdapter.io.done)

  when(requestStart) {
    runningReg := true.B
    startHoldReg := true.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
  when(startHoldReg && core.io.ap_ready) {
    startHoldReg := false.B
  }
  when(core.io.ap_done) {
    coreDoneSeenReg := true.B
  }
  when(outputAdapter.io.done) {
    outputDoneSeenReg := true.B
  }
  when(transactionComplete) {
    runningReg := false.B
    startHoldReg := false.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
  when(adapterFault) {
    runningReg := false.B
    startHoldReg := false.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
}

/**
  * Canonical reciprocal boundary around the selected AMD Zstandard decoder.
  *
  * The public input is restricted to one complete frame emitted by the paired
  * encoder. Canonical framing faults are detected locally. The AMD decoder has
  * no malformed-bitstream status port, so this wrapper deliberately does not
  * claim recovery for arbitrary corrupted RFC 8878 input.
  */
class AmdZstdCompressedFrameDecoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val inputAdapter = Module(new AmdZstdDecoderInputAdapter)
  private val outputAdapter = Module(new AmdZstdDecoderOutputAdapter)
  private val core = Module(new AmdZstdDecompressCoreBlackBox)

  private val runningReg = RegInit(false.B)
  private val startHoldReg = RegInit(false.B)
  private val coreDoneSeenReg = RegInit(false.B)
  private val outputDoneSeenReg = RegInit(false.B)

  io.in <> inputAdapter.io.in
  io.out <> outputAdapter.io.out

  private val adapterFault =
    inputAdapter.io.error.valid || outputAdapter.io.error.valid
  private val backendReset = reset.asBool || adapterFault
  inputAdapter.io.abort := adapterFault
  outputAdapter.io.abort := adapterFault

  // The AMD parser may consume several byte-count records before reading the
  // corresponding data words. Treating each pair as one lock-stepped record
  // therefore deadlocks a legal stream. These bounded, order-preserving queues
  // fork every adapter record atomically while allowing the HLS channels to
  // advance independently. Eight entries cover the measured parser skew.
  private val dataQueue = withReset(backendReset) {
    Module(new Queue(UInt(32.W), entries = 8))
  }
  private val strobeQueue = withReset(backendReset) {
    Module(new Queue(UInt(4.W), entries = 8))
  }
  private val forkValid = runningReg && inputAdapter.io.out.valid
  inputAdapter.io.out.ready := runningReg &&
    dataQueue.io.enq.ready && strobeQueue.io.enq.ready
  dataQueue.io.enq.valid := forkValid && strobeQueue.io.enq.ready
  dataQueue.io.enq.bits := inputAdapter.io.out.bits.data
  strobeQueue.io.enq.valid := forkValid && dataQueue.io.enq.ready
  strobeQueue.io.enq.bits := inputAdapter.io.out.bits.nBytes

  core.io.ap_clk := clock
  core.io.ap_rst := backendReset
  core.io.ap_start := startHoldReg
  core.io.inStream_dout := dataQueue.io.deq.bits
  core.io.inStream_empty_n := runningReg && dataQueue.io.deq.valid
  dataQueue.io.deq.ready := runningReg && core.io.inStream_read
  core.io.inStrobe_dout := strobeQueue.io.deq.bits
  core.io.inStrobe_empty_n := runningReg && strobeQueue.io.deq.valid
  strobeQueue.io.deq.ready := runningReg && core.io.inStrobe_read

  outputAdapter.io.in.valid := runningReg && core.io.outStream_write
  outputAdapter.io.in.bits := core.io.outStream_din
  core.io.outStream_full_n := runningReg && outputAdapter.io.in.ready

  io.error.valid := adapterFault
  io.error.bits := Mux(
    inputAdapter.io.error.valid,
    inputAdapter.io.error.bits,
    outputAdapter.io.error.bits
  )
  io.busy := runningReg || startHoldReg || dataQueue.io.deq.valid ||
    strobeQueue.io.deq.valid

  private val legalFirstByte =
    io.in.bits.nBytes === 1.U && io.in.bits.frameStart
  private val requestStart =
    !runningReg && io.in.valid && legalFirstByte && !adapterFault
  private val transactionComplete =
    (coreDoneSeenReg || core.io.ap_done) &&
      (outputDoneSeenReg || outputAdapter.io.done)

  when(requestStart) {
    runningReg := true.B
    startHoldReg := true.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
  when(startHoldReg && core.io.ap_ready) {
    startHoldReg := false.B
  }
  when(core.io.ap_done) {
    coreDoneSeenReg := true.B
  }
  when(outputAdapter.io.done) {
    outputDoneSeenReg := true.B
  }
  when(transactionComplete) {
    runningReg := false.B
    startHoldReg := false.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
  when(adapterFault) {
    runningReg := false.B
    startHoldReg := false.B
    coreDoneSeenReg := false.B
    outputDoneSeenReg := false.B
  }
}

object EmitAmdZstdCompressedFrameEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AmdZstdCompressedFrameEncoder,
    Array("--target-dir", "build/amd_zstd_compressed_frame_encoder")
  )
}

object EmitAmdZstdCompressedFrameDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AmdZstdCompressedFrameDecoder,
    Array("--target-dir", "build/amd_zstd_compressed_frame_decoder")
  )
}
