/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.formats.binary32oddlattice.{
  Binary32OddLatticeFrameHeader,
  Binary32OddLatticeFrameHeaderParser
}
import modularhwcomp.protocol._
import modularhwcomp.manifest.Bol1PhysicalComposition
import modularhwcomp.manifest.registry.ContractBoundModule
import modularhwcomp.manifest.schema.{ModuleIdentity, PortDirection}

/**
  * Complete streaming inverse for the exact scalar-byte BOL1 frame grammar.
  *
  * The fixed header is parsed first and supplies the authoritative block size,
  * positive binary32 absolute-error bound, and source extent.  This controller
  * then derives one full BlockTag at a time and reuses the strict addressed
  * block-payload inverse.  Blocks are deliberately serialized: a following
  * block cannot overwrite the parser's private artifact until the preceding
  * reconstructed block has replayed and returned its exact release.
  *
  * Each block is atomic, so malformed payload bytes cannot leak a partial
  * block.  Earlier successful blocks may already have streamed when a later
  * block fails; the terminal FrameResult is therefore the authoritative frame
  * commit status.  On any header, payload, ownership, or external-envelope
  * failure all children are reset before another command is accepted.
  */
class Binary32OddLatticeFrameDecompressor(
    val maxBlockSize: Int = 64,
    val moduleId: Int = 741,
    val checkPhysicalConnections: Boolean = true
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 frame decompressor block capacity must be in [1, 64]"
  )
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 20

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  private object State extends ChiselEnum {
    val idle, header, blockCommand, blockDecision, blockOutput,
      blockReleaseWait = Value
  }

  private val stateReg = RegInit(State.idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val wiring = new Bol1PhysicalComposition.Wiring(
    ModuleIdentity.requireValid("modularhwcomp.composition.bol1-frame-inverse-child-boundaries"),
    Bol1PhysicalComposition.frameEntries(maxBlockSize, inverse = true), maxBlockSize,
    checkPhysicalConnections)
  private val headerParser = withReset(childReset) {
    Module(new Binary32OddLatticeFrameHeaderParser(maxBlockSize)
        with ContractBoundModule {
      override val nativeModuleContract = wiring.instance("header").contract
      override def desiredName: String = "Binary32OddLatticeFrameHeaderParser"
    })
  }
  private val blockInverse = withReset(childReset) {
    Module(new Binary32OddLatticeBlockPayloadDecompressorAddressed(
      maxBlockSize, checkPhysicalConnections) with ContractBoundModule {
      override val nativeModuleContract = wiring.instance("block").contract
      override def desiredName: String = "Binary32OddLatticeBlockPayloadDecompressorAddressed"
    })
  }
  wiring.parentIn(headerParser, headerParser.io.in, "header", "in", "parent validates envelope and routes header phase")
  wiring.parentOut(headerParser, headerParser.io.out, "header", "out", "parent derives authoritative block tags and bound")
  wiring.account("header", PortDirection.Output, "error", "parent aborts frame and resets children")
  wiring.parentIn(blockInverse, blockInverse.io.command, "block", "command", "parent derives authoritative block tags and bound")
  wiring.parentIn(blockInverse, blockInverse.io.in, "block", "in", "parent routes bounded payload and validates byte count")
  wiring.parentOut(blockInverse, blockInverse.io.decision, "block", "decision", "parent validates atomic outcome before sample release")
  wiring.parentOut(blockInverse, blockInverse.io.reconstructed, "block", "reconstructed", "parent validates sample counts and terminal markers")
  wiring.account("block", PortDirection.Output, "error", "parent aborts frame and resets children")
  wiring.account("block", PortDirection.Output, "busy", "parent waits for block-owner release before next block")
  private[modularhwcomp] val checkedPhysicalComposition = wiring.seal()
  private[modularhwcomp] val checkedBlockComposition = blockInverse.checkedPhysicalComposition

  private val commandReg = Reg(new FrameCommand)
  private val headerReg = Reg(new Binary32OddLatticeFrameHeader(maxBlockSize))
  private val inputBytesReg = RegInit(0.U(64.W))
  private val remainingInputBytesReg = RegInit(0.U(64.W))
  private val expectedFrameStartReg = RegInit(true.B)
  // For a known physical byte extent, keep the live child-valid cone on
  // registered one-bit witnesses. The wide countdown remains authoritative
  // accounting state, but it no longer drives byte acceptance or terminal
  // completion directly.
  private val expectedFrameEndReg = RegInit(false.B)
  private val knownInputExhaustedReg = RegInit(false.B)
  private val inputEndedReg = RegInit(false.B)
  private val outputItemsReg = RegInit(0.U(64.W))
  private val blockIndexReg = RegInit(0.U(32.W))
  private val currentBlockCountReg = RegInit(0.U(32.W))
  private val currentBlockOutputReg = RegInit(0.U(32.W))
  private val blockCountReg = RegInit(0.U(32.W))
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

  private def finish(
      status: StreamStatus.Type,
      inputBytes: UInt,
      outputItems: UInt,
      blocks: UInt
  ): Unit = {
    activeReg := false.B
    stateReg := State.idle
    resetChildrenReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytes
    resultReg.outputItems(0) := outputItems
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blocks
    resultValidReg := true.B
  }

  /** See the paired compressor: FrameResult cannot encode 2^32 blocks. */
  private def blockCountFitsResult(count: UInt, blockSize: UInt): Bool = {
    val lastReportableHighWord = (blockSize - 1.U).pad(32)
    val lastReportableLowWord = ~lastReportableHighWord
    val highWord = count(63, 32)
    val lowWord = count(31, 0)
    highWord < lastReportableHighWord ||
      (highWord === lastReportableHighWord &&
        lowWord <= lastReportableLowWord)
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.elementBits === 32.U &&
        !io.cfg.bits.signedData &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount >= HeaderBytes.U)

    commandReg := io.cfg.bits
    inputBytesReg := 0.U
    remainingInputBytesReg := io.cfg.bits.inputItemCount
    expectedFrameStartReg := true.B
    expectedFrameEndReg := io.cfg.bits.inputCountKnown &&
      io.cfg.bits.inputItemCount === 1.U
    knownInputExhaustedReg := false.B
    inputEndedReg := false.B
    outputItemsReg := 0.U
    blockIndexReg := 0.U
    currentBlockCountReg := 0.U
    currentBlockOutputReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      activeReg := true.B
      stateReg := State.header
    }.otherwise {
      activeReg := false.B
      stateReg := State.idle
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  private val physicalNextBytes = inputBytesReg +& io.in.bits.nBytes
  // Keep the child-valid path independent of the 64-bit byte countdown. The
  // registered start/end/exhausted witnesses express the known-envelope
  // decision using only one-bit comparisons; the countdown updates those
  // witnesses after an accepted canonical beat.
  private val physicalMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedFrameStartReg ||
      inputEndedReg ||
      (commandReg.inputCountKnown &&
        (knownInputExhaustedReg ||
          io.in.bits.frameEnd =/= expectedFrameEndReg))

  headerParser.io.in.valid :=
    activeReg && stateReg === State.header && io.in.valid &&
      !physicalMalformed
  headerParser.io.in.bits := io.in.bits
  headerParser.io.out.ready := activeReg && stateReg === State.header

  blockInverse.io.command.valid :=
    activeReg && stateReg === State.blockCommand
  private val remainingItems = headerReg.sourceItemCount - outputItemsReg
  private val configuredBlockSize = headerReg.blockSize.pad(64)
  private val nextBlockCount = Mux(
    remainingItems > configuredBlockSize,
    configuredBlockSize,
    remainingItems)
  blockInverse.io.command.bits.tag.frameId := commandReg.frameId
  blockInverse.io.command.bits.tag.blockIndex := blockIndexReg
  blockInverse.io.command.bits.tag.itemCount := nextBlockCount(31, 0)
  blockInverse.io.command.bits.tag.lastBlock :=
    remainingItems <= configuredBlockSize
  blockInverse.io.command.bits.errorBoundBits := headerReg.errorBoundBits

  blockInverse.io.in.valid :=
    activeReg && stateReg === State.blockDecision && io.in.valid &&
      !physicalMalformed
  blockInverse.io.in.bits := io.in.bits
  blockInverse.io.decision.ready :=
    activeReg && stateReg === State.blockDecision

  private val prospectiveOutputItems = outputItemsReg + 1.U
  private val prospectiveBlockOutput = currentBlockOutputReg + 1.U
  private val expectedOutputStart = outputItemsReg === 0.U
  private val expectedOutputEnd =
    prospectiveOutputItems === headerReg.sourceItemCount
  private val childOutputCanonical =
    blockInverse.io.reconstructed.bits.nSamples === 1.U &&
      blockInverse.io.reconstructed.bits.frameStart === expectedOutputStart &&
      blockInverse.io.reconstructed.bits.frameEnd === expectedOutputEnd &&
      prospectiveBlockOutput <= currentBlockCountReg
  private val childOutputMalformed =
    activeReg && stateReg === State.blockOutput &&
      blockInverse.io.reconstructed.valid && !childOutputCanonical

  io.out.valid :=
    activeReg && stateReg === State.blockOutput &&
      blockInverse.io.reconstructed.valid && childOutputCanonical
  io.out.bits := blockInverse.io.reconstructed.bits
  blockInverse.io.reconstructed.ready :=
    activeReg && stateReg === State.blockOutput && Mux(
      childOutputMalformed,
      true.B,
      io.out.ready)

  // A terminal condition can coincide with a fully validated public output
  // transfer. Preserve ordinary Decoupled hold behavior and account that
  // transfer atomically in the terminal result instead of retiring stale
  // pre-transfer counters.
  private val terminalOutputItems = Mux(
    io.out.fire,
    prospectiveOutputItems,
    outputItemsReg)
  private val terminalBlockCount = Mux(
    io.out.fire && prospectiveBlockOutput === currentBlockCountReg,
    blockCountReg + 1.U,
    blockCountReg)

  private val selectedInputReady = Mux(
    stateReg === State.header,
    headerParser.io.in.ready,
    Mux(
      stateReg === State.blockDecision,
      blockInverse.io.in.ready,
      false.B))
  private val childErrorValid =
    headerParser.io.error.valid || blockInverse.io.error.valid
  private val childErrorStatus = Mux(
    blockInverse.io.error.valid,
    blockInverse.io.error.bits,
    headerParser.io.error.bits)

  io.in.ready := activeReg && !childErrorValid && !childOutputMalformed && Mux(
    physicalMalformed,
    true.B,
    selectedInputReady)

  when(activeReg) {
    when(childErrorValid) {
      finish(
        childErrorStatus,
        inputBytesReg,
        terminalOutputItems,
        terminalBlockCount)
    }.elsewhen(childOutputMalformed) {
      finish(
        StreamStatus.InternalError,
        inputBytesReg,
        outputItemsReg,
        blockCountReg)
    }.elsewhen(io.in.valid && physicalMalformed) {
      // A malformed beat is intentionally accepted as the transaction's
      // terminal observation, so the reported input count includes it.
      finish(
        StreamStatus.ProtocolViolation,
        physicalNextBytes,
        terminalOutputItems,
        terminalBlockCount)
    }.otherwise {
      when(io.in.fire) {
        inputBytesReg := physicalNextBytes
        expectedFrameStartReg := false.B
        when(commandReg.inputCountKnown) {
          remainingInputBytesReg := remainingInputBytesReg - 1.U
          knownInputExhaustedReg := expectedFrameEndReg
          expectedFrameEndReg := remainingInputBytesReg === 2.U
        }
        when(io.in.bits.frameEnd) {
          inputEndedReg := true.B
        }
      }

      when(headerParser.io.out.fire) {
        val sourceMismatch = commandReg.sourceCountKnown &&
          commandReg.sourceItemCount =/=
            headerParser.io.out.bits.sourceItemCount
        val resultCountRepresentable = blockCountFitsResult(
          headerParser.io.out.bits.sourceItemCount,
          headerParser.io.out.bits.blockSize)
        headerReg := headerParser.io.out.bits
        when(sourceMismatch) {
          finish(
            StreamStatus.LengthMismatch,
            inputBytesReg,
            0.U,
            0.U)
        }.elsewhen(!resultCountRepresentable) {
          // The byte grammar is valid, but this complete-frame implementation
          // cannot report the required 2^32 blocks in FrameResult.blockCount.
          finish(
            StreamStatus.CapacityExceeded,
            inputBytesReg,
            0.U,
            0.U)
        }.elsewhen(headerParser.io.out.bits.sourceItemCount === 0.U) {
          val envelopeComplete = inputEndedReg &&
            (!commandReg.inputCountKnown ||
              knownInputExhaustedReg)
          finish(
            Mux(envelopeComplete,
              StreamStatus.Success,
              StreamStatus.LengthMismatch),
            inputBytesReg,
            0.U,
            0.U)
        }.otherwise {
          stateReg := State.blockCommand
        }
      }

      when(blockInverse.io.command.fire) {
        currentBlockCountReg := nextBlockCount(31, 0)
        currentBlockOutputReg := 0.U
        stateReg := State.blockDecision
      }

      when(blockInverse.io.decision.fire) {
        val decisionValid =
          blockInverse.io.decision.bits.reconstructedAvailable &&
            blockInverse.io.decision.bits.reconstructionStatus ===
              StreamStatus.Success
        when(decisionValid) {
          stateReg := State.blockOutput
        }.otherwise {
          finish(
            blockInverse.io.decision.bits.reconstructionStatus,
            inputBytesReg,
            outputItemsReg,
            blockCountReg)
        }
      }

      when(io.out.fire) {
        outputItemsReg := prospectiveOutputItems
        currentBlockOutputReg := prospectiveBlockOutput
        when(prospectiveBlockOutput === currentBlockCountReg) {
          blockCountReg := blockCountReg + 1.U
          stateReg := State.blockReleaseWait
        }
      }

      when(stateReg === State.blockReleaseWait && !blockInverse.io.busy) {
        when(outputItemsReg === headerReg.sourceItemCount) {
          val envelopeComplete = inputEndedReg &&
            (!commandReg.inputCountKnown ||
              knownInputExhaustedReg)
          finish(
            Mux(envelopeComplete,
              StreamStatus.Success,
              StreamStatus.LengthMismatch),
            inputBytesReg,
            outputItemsReg,
            blockCountReg)
        }.otherwise {
          blockIndexReg := blockIndexReg + 1.U
          stateReg := State.blockCommand
        }
      }
    }
  }
}

/** Emits the scalar-byte, block-64 complete BOL1 frame inverse. */
object EmitBinary32OddLatticeFrameDecompressor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_frame_decompressor64"
    )
  )
}
