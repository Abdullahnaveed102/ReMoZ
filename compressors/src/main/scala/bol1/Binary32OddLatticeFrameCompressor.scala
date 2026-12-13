/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameCompressor
 *
 * - Inputs: cfg (Binary32OddLatticeFrameCompressionConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.formats.binary32oddlattice.{
  Binary32OddLatticeFrameHeader,
  Binary32OddLatticeFrameHeaderSerializer
}
import modularhwcomp.protocol._
import modularhwcomp.manifest.Bol1PhysicalComposition
import modularhwcomp.manifest.registry.ContractBoundModule
import modularhwcomp.manifest.schema.{ModuleIdentity, PortDirection}

/**
  * Complete streaming forward path for the exact scalar-byte BOL1 grammar.
  *
  * The wrapper validates all frame metadata before exposing a byte, emits the
  * fixed 20-byte header, and then schedules one independently tagged block at
  * a time through the addressed block compressor. Source samples are not
  * retained at frame scope: the external stream is backpressured while the
  * current block is analyzed, serialized, and releases its private owners.
  * This keeps storage bounded by `maxBlockSize` regardless of frame length.
  *
  * Every successful block completion is checked against the exact tag and the
  * number of bytes observed at this boundary. The terminal FrameResult is held
  * until accepted and is the authoritative frame commit status. A failed block
  * may follow already transferred header or earlier-block bytes; in that case
  * no frame-end marker is invented and the consumer must discard the failed
  * frame according to the returned non-Success status.
  */
class Binary32OddLatticeFrameCompressor(
    val maxBlockSize: Int = 64,
    val moduleId: Int = 740,
    val checkPhysicalConnections: Boolean = true
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 frame compressor block capacity must be in [1, 64]"
  )
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 20

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new Binary32OddLatticeFrameCompressionConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private object State extends ChiselEnum {
    val idle, header, emptyFrameCommit, blockPrepare, blockCommand,
      blockInput, blockRun, blockCommit = Value
  }

  private val stateReg = RegInit(State.idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val wiring = new Bol1PhysicalComposition.Wiring(
    ModuleIdentity.requireValid("modularhwcomp.composition.bol1-frame-forward-child-boundaries"),
    Bol1PhysicalComposition.frameEntries(maxBlockSize, inverse = false), maxBlockSize,
    checkPhysicalConnections)
  private val headerSerializer = withReset(childReset) {
    Module(new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize)
        with ContractBoundModule {
      override val nativeModuleContract = wiring.instance("header").contract
      override def desiredName: String = "Binary32OddLatticeFrameHeaderSerializer"
    })
  }
  private val blockCompressor = withReset(childReset) {
    Module(new Binary32OddLatticeBlockCompressorAddressed(maxBlockSize,
      checkPhysicalConnections) with ContractBoundModule {
      override val nativeModuleContract = wiring.instance("block").contract
      override def desiredName: String = "Binary32OddLatticeBlockCompressorAddressed"
    })
  }
  wiring.parentIn(headerSerializer, headerSerializer.io.in, "header", "in", "validated frame config constructs header")
  wiring.parentOut(headerSerializer, headerSerializer.io.out, "header", "out", "header/block phase mux and markers")
  wiring.account("header", PortDirection.Output, "error", "parent propagates header failure and resets children")
  wiring.inapplicable("header", PortDirection.Output, "done", "parent counts committed header bytes instead")
  wiring.parentIn(blockCompressor, blockCompressor.io.command, "block", "command", "parent derives count/tag/bound per block")
  wiring.parentIn(blockCompressor, blockCompressor.io.in, "block", "in", "parent validates frame markers and bounded block input")
  wiring.parentOut(blockCompressor, blockCompressor.io.out, "block", "out", "header/block phase mux and committed byte count")
  wiring.parentOut(blockCompressor, blockCompressor.io.completion, "block", "completion", "parent validates exact tag and byte count before frame commit")
  wiring.inapplicable("block", PortDirection.Output, "error", "durable completion is authoritative")
  wiring.inapplicable("block", PortDirection.Output, "busy", "parent schedules from completion, not diagnostic busy")
  private[modularhwcomp] val checkedPhysicalComposition = wiring.seal()
  private[modularhwcomp] val checkedBlockComposition = blockCompressor.checkedPhysicalComposition

  private val configReg = Reg(
    new Binary32OddLatticeFrameCompressionConfig(maxBlockSize))
  private val currentTagReg = Reg(new BlockTag)
  private val expectedItemsReg = RegInit(0.U(64.W))
  private val inputItemsReg = RegInit(0.U(64.W))
  private val remainingInputItemsReg = RegInit(0.U(64.W))
  private val expectedInputStartReg = RegInit(true.B)
  private val emptyFrameReg = RegInit(false.B)
  private val outputBytesReg = RegInit(0.U(64.W))
  private val blockIndexReg = RegInit(0.U(32.W))
  private val currentBlockCountReg = RegInit(0.U(32.W))
  private val currentBlockInputReg = RegInit(0.U(32.W))
  private val currentBlockBytesReg = RegInit(0.U(64.W))
  private val blockCountReg = RegInit(0.U(32.W))
  private val headerByteIndexReg =
    RegInit(0.U(log2Ceil(HeaderBytes).W))
  private val blockEndSeenReg = RegInit(false.B)
  private val headerPendingReg = RegInit(false.B)
  private val completionReg =
    Reg(new Binary32OddLatticeBlockCommitResult)
  private val resultReg = Reg(new FrameResult(1))
  private val resultValidReg = RegInit(false.B)

  resetChildrenReg := false.B

  io.cfg.ready :=
    stateReg === State.idle && !activeReg && !resultValidReg &&
      !resetChildrenReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  private def positiveFiniteNonzeroBinary32(bits: UInt): Bool =
    !bits(31) && bits(30, 23) =/= "hff".U && bits(30, 0).orR

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  /**
    * `FrameResult.blockCount` is UInt32, so a successful frame may contain at
    * most 2^32-1 blocks even though UInt32 block indices can name 2^32
    * distinct positions. Keep that result-accounting limit separate from the
    * slightly wider BOL1 header grammar.
    */
  private def blockCountFitsResult(count: UInt, blockSize: UInt): Bool = {
    val lastReportableHighWord = (blockSize - 1.U).pad(32)
    val lastReportableLowWord = ~lastReportableHighWord
    val highWord = count(63, 32)
    val lowWord = count(31, 0)
    highWord < lastReportableHighWord ||
      (highWord === lastReportableHighWord &&
        lowWord <= lastReportableLowWord)
  }

  private def finish(
      status: StreamStatus.Type,
      inputItems: UInt,
      outputBytes: UInt,
      blocks: UInt
  ): Unit = {
    activeReg := false.B
    stateReg := State.idle
    headerPendingReg := false.B
    resetChildrenReg := true.B
    resultReg.frameId := configReg.frame.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItems
    resultReg.outputItems(0) := outputBytes
    resultReg.outputBytes(0) := outputBytes
    resultReg.blockCount := blocks
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    val count = io.cfg.bits.frame.sourceItemCount
    val blockSizeValid =
      io.cfg.bits.blockSize =/= 0.U &&
        io.cfg.bits.blockSize <= maxBlockSize.U
    val blockCountRepresentable =
      blockCountFitsResult(count, io.cfg.bits.blockSize)
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.frame.inputCountKnown &&
        io.cfg.bits.frame.sourceCountKnown &&
        io.cfg.bits.frame.inputItemCount === count &&
        io.cfg.bits.frame.elementBits === 32.U &&
        !io.cfg.bits.frame.signedData &&
        io.cfg.bits.frame.flags === 0.U &&
        blockSizeValid && blockCountRepresentable &&
        positiveFiniteNonzeroBinary32(io.cfg.bits.errorBoundBits)

    configReg := io.cfg.bits
    expectedItemsReg := count
    inputItemsReg := 0.U
    remainingInputItemsReg := count
    expectedInputStartReg := true.B
    emptyFrameReg := count === 0.U
    outputBytesReg := 0.U
    blockIndexReg := 0.U
    currentBlockCountReg := 0.U
    currentBlockInputReg := 0.U
    currentBlockBytesReg := 0.U
    blockCountReg := 0.U
    headerByteIndexReg := 0.U
    blockEndSeenReg := false.B
    headerPendingReg := false.B

    when(supported) {
      activeReg := true.B
      stateReg := State.header
      headerPendingReg := true.B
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

  headerSerializer.io.in.valid := activeReg && headerPendingReg
  headerSerializer.io.in.bits.blockSize := configReg.blockSize
  headerSerializer.io.in.bits.errorBoundBits := configReg.errorBoundBits
  headerSerializer.io.in.bits.sourceItemCount := expectedItemsReg
  when(headerSerializer.io.in.fire) {
    headerPendingReg := false.B
  }

  private val remainingItems = remainingInputItemsReg
  private val configuredBlockSize = configReg.blockSize.pad(64)
  private val nextBlockCount = Mux(
    remainingItems > configuredBlockSize,
    configuredBlockSize,
    remainingItems)
  private val nextBlockLast = remainingItems <= configuredBlockSize

  // Materialize the full child command before asserting its valid signal.
  // This isolates remaining-count comparison from the child capture boundary.
  when(activeReg && stateReg === State.blockPrepare) {
    currentTagReg.frameId := configReg.frame.frameId
    currentTagReg.blockIndex := blockIndexReg
    currentTagReg.itemCount := nextBlockCount(31, 0)
    currentTagReg.lastBlock := nextBlockLast
    currentBlockCountReg := nextBlockCount(31, 0)
    stateReg := State.blockCommand
  }

  blockCompressor.io.command.valid :=
    activeReg && stateReg === State.blockCommand
  blockCompressor.io.command.bits.tag := currentTagReg
  blockCompressor.io.command.bits.errorBoundBits := configReg.errorBoundBits

  when(blockCompressor.io.command.fire) {
    currentBlockInputReg := 0.U
    currentBlockBytesReg := 0.U
    blockEndSeenReg := false.B
    stateReg := State.blockInput
  }

  private val prospectiveInputItems = inputItemsReg + 1.U
  private val prospectiveBlockInput = currentBlockInputReg + 1.U
  private val inputCanonical =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === expectedInputStartReg &&
      remainingInputItemsReg =/= 0.U &&
      io.in.bits.frameEnd ===
        (remainingInputItemsReg === 1.U) &&
      prospectiveBlockInput <= currentBlockCountReg
  private val inputMalformed = io.in.valid && !inputCanonical
  private val inputEnabled = activeReg && stateReg === State.blockInput

  blockCompressor.io.in.valid :=
    inputEnabled && io.in.valid && !inputMalformed
  blockCompressor.io.in.bits := io.in.bits
  io.in.ready := inputEnabled && Mux(
    inputMalformed,
    true.B,
    blockCompressor.io.in.ready)

  private val headerOutputCanonical =
    headerSerializer.io.out.bits.nBytes === 1.U &&
      headerSerializer.io.out.bits.frameStart ===
        (headerByteIndexReg === 0.U) &&
      headerSerializer.io.out.bits.frameEnd ===
        (emptyFrameReg &&
          headerByteIndexReg === (HeaderBytes - 1).U)
  private val blockOutputCanonical =
    blockCompressor.io.out.bits.nBytes === 1.U &&
      !blockCompressor.io.out.bits.frameStart &&
      !blockEndSeenReg &&
      (!blockCompressor.io.out.bits.frameEnd || currentTagReg.lastBlock)
  private val selectedOutputValid = Mux(
    stateReg === State.header,
    headerSerializer.io.out.valid,
    Mux(
      stateReg === State.blockRun,
      blockCompressor.io.out.valid,
      false.B))
  private val selectedOutputBits = Mux(
    stateReg === State.header,
    headerSerializer.io.out.bits,
    blockCompressor.io.out.bits)
  private val selectedOutputCanonical = Mux(
    stateReg === State.header,
    headerOutputCanonical,
    blockOutputCanonical)
  private val selectedOutputMalformed =
    activeReg && selectedOutputValid && !selectedOutputCanonical

  io.out.valid :=
    activeReg && selectedOutputValid && selectedOutputCanonical
  io.out.bits := selectedOutputBits
  headerSerializer.io.out.ready :=
    activeReg && stateReg === State.header && Mux(
      selectedOutputMalformed,
      true.B,
      io.out.ready)
  blockCompressor.io.out.ready :=
    activeReg && stateReg === State.blockRun && Mux(
      selectedOutputMalformed,
      true.B,
      io.out.ready)
  blockCompressor.io.completion.ready :=
    activeReg && stateReg === State.blockRun

  private val blockByteFire =
    io.out.fire && stateReg === State.blockRun
  private val nextCurrentBlockBytes =
    currentBlockBytesReg + blockByteFire.asUInt
  private val nextOutputBytes = outputBytesReg + io.out.fire.asUInt

  when(activeReg) {
    when(headerSerializer.io.error.valid) {
      finish(
        headerSerializer.io.error.bits,
        inputItemsReg,
        outputBytesReg,
        blockCountReg)
    }.elsewhen(selectedOutputMalformed) {
      finish(
        StreamStatus.InternalError,
        inputItemsReg,
        outputBytesReg,
        blockCountReg)
    }.elsewhen(io.in.fire && inputMalformed) {
      // Only the active lane count contributes to inputItems. With one lane,
      // a consumed zero-sample malformed beat contributes no source item.
      finish(
        StreamStatus.ProtocolViolation,
        inputItemsReg + io.in.bits.nSamples,
        outputBytesReg,
        blockCountReg)
    }.otherwise {
      when(io.in.fire) {
        inputItemsReg := prospectiveInputItems
        remainingInputItemsReg := remainingInputItemsReg - 1.U
        expectedInputStartReg := false.B
        currentBlockInputReg := prospectiveBlockInput
        when(prospectiveBlockInput === currentBlockCountReg) {
          stateReg := State.blockRun
        }
      }

      when(io.out.fire) {
        outputBytesReg := nextOutputBytes
        when(stateReg === State.header) {
          when(headerByteIndexReg === (HeaderBytes - 1).U) {
            when(emptyFrameReg) {
              stateReg := State.emptyFrameCommit
            }.otherwise {
              stateReg := State.blockPrepare
            }
          }.otherwise {
            headerByteIndexReg := headerByteIndexReg + 1.U
          }
        }.elsewhen(stateReg === State.blockRun) {
          currentBlockBytesReg := nextCurrentBlockBytes
          when(blockCompressor.io.out.bits.frameEnd) {
            blockEndSeenReg := true.B
          }
        }
      }

      when(stateReg === State.emptyFrameCommit) {
        finish(
          StreamStatus.Success,
          0.U,
          outputBytesReg,
          0.U)
      }

      when(blockCompressor.io.completion.fire) {
        completionReg := blockCompressor.io.completion.bits
        stateReg := State.blockCommit
      }

      when(stateReg === State.blockCommit) {
        val completion = completionReg
        val identityValid =
          tagsMatch(completion.rawTag, currentTagReg) &&
            tagsMatch(completion.candidateTag, currentTagReg)
        val success = completion.status === StreamStatus.Success
        val successCanonical =
          success && completion.serialized &&
            completion.rawOwnerReleased &&
            completion.committedByteCount === currentBlockBytesReg &&
            Mux(currentTagReg.lastBlock,
              blockEndSeenReg,
              !blockEndSeenReg)
        // A successful raw fallback may have no candidate artifact to release,
        // in which case candidateOwnerReleased is canonically false. The child
        // publishes completion only after every advertised live owner has
        // released; raw ownership is mandatory for every serializable choice.
        val failureCanonical =
          !success && !completion.serialized &&
            completion.committedByteCount === 0.U

        when(!identityValid || !(successCanonical || failureCanonical)) {
          finish(
            StreamStatus.InternalError,
            inputItemsReg,
            outputBytesReg,
            blockCountReg)
        }.elsewhen(!success) {
          finish(
            completion.status,
            inputItemsReg,
            outputBytesReg,
            blockCountReg)
        }.otherwise {
          val nextBlocks = blockCountReg + 1.U
          blockCountReg := nextBlocks
          when(currentTagReg.lastBlock) {
            val frameCountsValid =
              remainingInputItemsReg === 0.U && blockEndSeenReg
            finish(
              Mux(frameCountsValid,
                StreamStatus.Success,
                StreamStatus.InternalError),
              inputItemsReg,
              outputBytesReg,
              nextBlocks)
          }.otherwise {
            blockIndexReg := blockIndexReg + 1.U
            stateReg := State.blockPrepare
          }
        }
      }
    }
  }

  // The block diagnostic is advisory; its durable completion token is the
  // authoritative success/failure outcome and may legally describe raw
  // fallback after a candidate-path failure.
  dontTouch(blockCompressor.io.error)
}

/** Emits the complete scalar-byte, block-64 BOL1 compressor. */
object EmitBinary32OddLatticeFrameCompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeFrameCompressor(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_frame_compressor64"
    )
  )
}
