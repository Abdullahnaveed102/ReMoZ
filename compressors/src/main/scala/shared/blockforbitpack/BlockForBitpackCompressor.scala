/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackCompressor
 *
 * - Inputs: cfg (BlockForBitpackCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.blockforbitpack

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  BytePacker,
  ScalarSampleLittleEndianSerializer
}
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.coding.BlockOffsetEncoder
import modularhwcomp.formats.blockforbitpack.{
  BlockForBitpackHeader,
  BlockForBitpackHeaderSerializer,
  BlockForBitpackOffsetBlockSerializer
}
import modularhwcomp.infrastructure.SynchronousScalarFifo
import modularhwcomp.protocol._
import modularhwcomp.statistics.{BitWidthDetector, SequentialBlockMinMax}

/**
  * Exact BFP1 block-min FOR/bitpack compressor with whole-frame raw fallback.
  *
  * Proven reusable stages schedule and collect 64-value blocks, find each
  * minimum, detect its exact range width, and form nonnegative offsets. The
  * BFP1 serializer writes candidate block bytes into bounded synchronous
  * storage while a second store retains the raw samples. Once the exact
  * candidate byte count is known, the strict-smaller rule selects one store
  * for replay and drains the other.
  *
  * Storing already serialized candidate bytes avoids retaining a second wide
  * block record or rebuilding a dynamic packer during replay. The only
  * BFP1-specific logic is header construction, block-byte ordering, and the
  * frame-level fallback decision.
  */
class BlockForBitpackCompressor(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val blockSize: Int = 64,
    val outBytes: Int = 4,
    val useExplicitBlockRam: Boolean = true,
    val moduleId: Int = 646
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(blockSize >= 1 && blockSize <= 255)
  require((blockSize & (blockSize - 1)) == 0)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val sampleBytes = sampleBits / 8
  private val maxBlocks =
    (maxFrameSamples + blockSize - 1) / blockSize
  private val maxCandidateBytes =
    maxFrameSamples * sampleBytes + maxBlocks * (sampleBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockForBitpackCodecConfig(blockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val scheduler =
    Module(new BlockScheduler(sampleBits, blockSize))
  private val collector =
    Module(new BlockCollector(sampleBits, blockSize))
  private val minMax = Module(new SequentialBlockMinMax(
    sampleBits, blockSize, signedData = false))
  private val bitWidth =
    Module(new BitWidthDetector(sampleBits, blockSize))
  private val offsetEncoder =
    Module(new BlockOffsetEncoder(sampleBits, blockSize))
  private val candidateSerializer =
    Module(new BlockForBitpackOffsetBlockSerializer(sampleBits, blockSize))
  private val rawStore = Module(new SynchronousScalarFifo(
    maxFrameSamples, sampleBits, useExplicitBlockRam = useExplicitBlockRam))
  private val candidateStore = Module(new SynchronousScalarFifo(
    maxCandidateBytes, 8, useExplicitBlockRam = useExplicitBlockRam))
  private val header = Module(new BlockForBitpackHeaderSerializer(
    sampleBits, maxFrameSamples, blockSize, validateInput = false))
  private val rawBytes =
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  private val bytePacker = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  minMax.io.in <> collector.io.out
  bitWidth.io.in <> minMax.io.out
  offsetEncoder.io.in <> bitWidth.io.out
  candidateSerializer.io.in <> offsetEncoder.io.out
  io.out <> bytePacker.io.out

  object State extends ChiselEnum {
    val idle, analyze, header, rawReplay, candidateReplay, drain = Value
  }
  val stateReg = RegInit(State.idle)
  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val completionPendingReg = RegInit(false.B)
  val schedulerCfgPendingReg = RegInit(false.B)
  val headerPendingReg = RegInit(false.B)
  val configReg = Reg(new BlockForBitpackCodecConfig(blockSize))
  val decisionReg = Reg(new BlockForBitpackHeader)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val candidateBytesReg = RegInit(0.U(32.W))
  val entropyBitsReg = RegInit(0.U(32.W))
  val blockCountReg = RegInit(0.U(32.W))
  val rawReplayIndexReg = RegInit(0.U(32.W))
  val candidateReplayIndexReg = RegInit(0.U(32.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready :=
    stateReg === State.idle && !activeReg && !resultValidReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  scheduler.io.cfg.valid := schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := blockSize.U
  when(scheduler.io.cfg.fire) {
    schedulerCfgPendingReg := false.B
  }

  val inputEnabled =
    activeReg && stateReg === State.analyze &&
      !schedulerCfgPendingReg && expectedItemsReg =/= 0.U
  scheduler.io.in.valid :=
    inputEnabled && io.in.valid && rawStore.io.enq.ready
  scheduler.io.in.bits := io.in.bits
  rawStore.io.enq.valid :=
    inputEnabled && io.in.valid && scheduler.io.in.ready
  rawStore.io.enq.bits := io.in.bits.samples(0)
  io.in.ready :=
    inputEnabled && scheduler.io.in.ready && rawStore.io.enq.ready

  candidateStore.io.enq.valid :=
    activeReg && stateReg === State.analyze &&
      candidateSerializer.io.out.valid
  candidateStore.io.enq.bits :=
    candidateSerializer.io.out.bits.data(7, 0)
  candidateSerializer.io.out.ready :=
    activeReg && stateReg === State.analyze &&
      candidateStore.io.enq.ready

  header.io.in.valid := headerPendingReg
  header.io.in.bits := decisionReg
  when(header.io.in.fire) {
    headerPendingReg := false.B
  }

  rawBytes.io.in.valid :=
    stateReg === State.rawReplay && rawStore.io.deq.valid
  rawBytes.io.in.bits.samples(0) := rawStore.io.deq.bits
  rawBytes.io.in.bits.nSamples := 1.U
  rawBytes.io.in.bits.frameStart := rawReplayIndexReg === 0.U
  rawBytes.io.in.bits.frameEnd :=
    rawReplayIndexReg + 1.U === decisionReg.sampleCount
  when(rawBytes.io.in.fire) {
    rawReplayIndexReg := rawReplayIndexReg + 1.U
  }

  val scalarByte = Wire(Decoupled(new ByteBeat(1)))
  scalarByte.valid := false.B
  scalarByte.bits.data := 0.U
  scalarByte.bits.nBytes := 1.U
  scalarByte.bits.frameStart := false.B
  scalarByte.bits.frameEnd := false.B

  header.io.out.ready := false.B
  rawBytes.io.out.ready := false.B

  switch(stateReg) {
    is(State.header) {
      scalarByte.valid := header.io.out.valid
      scalarByte.bits := header.io.out.bits
      scalarByte.bits.frameEnd :=
        header.io.out.bits.frameEnd &&
          decisionReg.sampleCount === 0.U
      header.io.out.ready := scalarByte.ready
    }
    is(State.rawReplay) {
      scalarByte.valid := rawBytes.io.out.valid
      scalarByte.bits := rawBytes.io.out.bits
      scalarByte.bits.frameStart := false.B
      rawBytes.io.out.ready := scalarByte.ready
    }
    is(State.candidateReplay) {
      scalarByte.valid := candidateStore.io.deq.valid
      scalarByte.bits.data := candidateStore.io.deq.bits
      scalarByte.bits.nBytes := 1.U
      scalarByte.bits.frameStart := false.B
      scalarByte.bits.frameEnd :=
        candidateReplayIndexReg + 1.U ===
          decisionReg.payloadByteCount
    }
  }

  bytePacker.io.in <> scalarByte

  val drainRaw =
    (stateReg === State.header && !decisionReg.raw) ||
      stateReg === State.candidateReplay ||
      stateReg === State.drain
  val useRaw =
    stateReg === State.rawReplay
  rawStore.io.deq.ready :=
    Mux(useRaw, rawBytes.io.in.ready, drainRaw)

  val drainCandidate =
    (stateReg === State.header && decisionReg.raw) ||
      stateReg === State.rawReplay ||
      stateReg === State.drain
  candidateStore.io.deq.ready := Mux(
    stateReg === State.candidateReplay,
    scalarByte.ready,
    drainCandidate
  )

  when(stateReg === State.candidateReplay && scalarByte.fire) {
    candidateReplayIndexReg := candidateReplayIndexReg + 1.U
  }

  when(io.cfg.fire) {
    val frameCount = io.cfg.bits.frame.sourceItemCount
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.frame.inputCountKnown &&
        io.cfg.bits.frame.sourceCountKnown &&
        io.cfg.bits.frame.inputItemCount === frameCount &&
        frameCount <= maxFrameSamples.U &&
        io.cfg.bits.frame.elementBits === sampleBits.U &&
        !io.cfg.bits.frame.signedData &&
        io.cfg.bits.frame.flags === 0.U &&
        io.cfg.bits.blockSize === blockSize.U

    configReg := io.cfg.bits
    expectedItemsReg := frameCount
    inputItemsReg := 0.U
    candidateBytesReg := 0.U
    entropyBitsReg := 0.U
    blockCountReg := 0.U
    rawReplayIndexReg := 0.U
    candidateReplayIndexReg := 0.U
    outputBytesReg := 0.U
    schedulerCfgPendingReg := false.B
    headerPendingReg := false.B
    completionPendingReg := false.B

    when(supported) {
      activeReg := true.B
      when(frameCount === 0.U) {
        decisionReg.raw := true.B
        decisionReg.sampleBytes := sampleBytes.U
        decisionReg.blockSize := blockSize.U
        decisionReg.sampleCount := 0.U
        decisionReg.blockCount := 0.U
        decisionReg.leafCount := 0.U
        decisionReg.treeBytes := 0.U
        decisionReg.entropyBitCount := 0.U
        decisionReg.payloadByteCount := 0.U
        headerPendingReg := true.B
        stateReg := State.header
      }.otherwise {
        schedulerCfgPendingReg := true.B
        stateReg := State.analyze
      }
    }.otherwise {
      activeReg := false.B
      stateReg := State.idle
      resultReg.frameId := io.cfg.bits.frame.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "BFP1 compressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "BFP1 compressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "BFP1 compressor: input exceeds the configured sample count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "BFP1 compressor: frameEnd disagrees with the configured count")
    inputItemsReg := nextItems
  }

  when(candidateSerializer.io.in.fire) {
    val blockBits =
      candidateSerializer.io.in.bits.tag.itemCount *
        candidateSerializer.io.in.bits.bitWidth
    entropyBitsReg := entropyBitsReg + blockBits
    blockCountReg := blockCountReg + 1.U
  }

  when(candidateSerializer.io.out.fire) {
    val nextCandidateBytes = candidateBytesReg + 1.U
    candidateBytesReg := nextCandidateBytes
    when(candidateSerializer.io.out.bits.frameEnd) {
      val rawPayloadBytes = expectedItemsReg * sampleBytes.U
      val useCompressed =
        expectedItemsReg =/= 0.U &&
          nextCandidateBytes < rawPayloadBytes
      assert(inputItemsReg === expectedItemsReg,
        "BFP1 compressor: candidate ended before all input samples arrived")
      decisionReg.raw := !useCompressed
      decisionReg.sampleBytes := sampleBytes.U
      decisionReg.blockSize := blockSize.U
      decisionReg.sampleCount := expectedItemsReg
      decisionReg.blockCount :=
        Mux(useCompressed, blockCountReg, 0.U)
      decisionReg.leafCount := 0.U
      decisionReg.treeBytes := 0.U
      decisionReg.entropyBitCount :=
        Mux(useCompressed, entropyBitsReg, 0.U)
      decisionReg.payloadByteCount :=
        Mux(useCompressed, nextCandidateBytes, rawPayloadBytes)
      headerPendingReg := true.B
      stateReg := State.header
    }
  }

  when(stateReg === State.header && header.io.out.fire &&
      header.io.out.bits.frameEnd) {
    when(decisionReg.sampleCount === 0.U) {
      stateReg := State.drain
    }.elsewhen(decisionReg.raw) {
      stateReg := State.rawReplay
    }.otherwise {
      stateReg := State.candidateReplay
    }
  }

  when(stateReg === State.rawReplay &&
      rawBytes.io.out.fire && rawBytes.io.out.bits.frameEnd) {
    stateReg := State.drain
  }
  when(stateReg === State.candidateReplay &&
      scalarByte.fire && scalarByte.bits.frameEnd) {
    stateReg := State.drain
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      completionPendingReg := true.B
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
    }
  }

  // Hold the frame result and next configuration until both bounded stores
  // report empty on a clock boundary; this makes consecutive frames safe.
  when(stateReg === State.drain && completionPendingReg &&
      rawStore.io.count === 0.U &&
      candidateStore.io.count === 0.U) {
    activeReg := false.B
    stateReg := State.idle
    completionPendingReg := false.B
    resultValidReg := true.B
  }

  when(header.io.error.valid || rawBytes.io.error.valid) {
    stateReg := State.drain
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := Mux(
      header.io.error.valid,
      header.io.error.bits,
      rawBytes.io.error.bits
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := blockCountReg
    completionPendingReg := true.B
  }
}

object EmitBlockForBitpackCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockForBitpackCompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      blockSize = 64,
      outBytes = 4,
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/block_for_bitpack_compressor_uint16")
  )
}

