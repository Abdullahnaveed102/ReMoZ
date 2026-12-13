/*
 * ReMoZ | szx | SzxFp32Compressor
 *
 * - Inputs: cfg (SzxFp32CodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.RawBlockBinary32NumericView
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.families.szx.{
  SzxFp32BlockStatisticsSpine,
  SzxFp32PrecisionSelector,
  SzxFp32ResidualEncoder,
  SzxFp32ResidualSymbolToFragment
}
import modularhwcomp.formats.szx.SzxFp32BlockedStreamSerializer
import modularhwcomp.manifest.SzxFp32ResidualInstanceGraphs
import modularhwcomp.manifest.registry.{ContractBoundModule, ContractCheckedConnectionLedger}
import modularhwcomp.protocol._
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32ExactAbsoluteErrorChecker
}
import modularhwcomp.storage.RawBlockArtifactStoreAddressed

/**
  * Complete forward path for the selected upstream SZx 1.1 FP32 profile.
  *
  * The generic scheduler and collector form exact 128-sample blocks. Each
  * block is retained in the generic addressed raw owner while the compact
  * floating min/max spine and SZx arithmetic choose constant or retained-
  * precision encoding. Nonconstant blocks replay the same raw artifact through
  * the upstream residual encoder; the exact format serializer buffers the
  * resulting descriptors/fragments and emits the upstream serial LP64 stream.
  *
  * Only one raw block is live at a time. This correctness-first scheduler
  * intentionally stalls between blocks instead of duplicating frame-wide raw
  * storage, while preserving every public ready/valid and artifact contract.
  */
class SzxFp32Compressor(
    val maxFrameSamples: Int = 4096,
    val moduleId: Int = 0x535a
) extends Module {
  require(maxFrameSamples >= 128 && maxFrameSamples <= 4096,
    "SZx FP32 compressor capacity must be in [128,4096]")
  require(maxFrameSamples % 128 == 0,
    "SZx FP32 compressor capacity must be a multiple of 128")
  require(moduleId >= 0 && moduleId < (1 << 16),
    "SZx FP32 compressor moduleId must fit in 16 bits")

  private val BlockSize = 128
  private val SampleCountBits = log2Ceil(maxFrameSamples + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzxFp32CodecConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val residualContractInstances =
    SzxFp32ResidualInstanceGraphs.instances(BlockSize)

  private val scheduler = Module(new BlockScheduler(32, BlockSize))
  private val collector = Module(new BlockCollector(32, BlockSize))
  private val rawStore = Module(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, BlockSize) with ContractBoundModule {
    override val nativeModuleContract = residualContractInstances.rawStore.contract
  })
  private val statistics = Module(new SzxFp32BlockStatisticsSpine(BlockSize))
  private val precision = Module(new SzxFp32PrecisionSelector(BlockSize))
  private val numericView = Module(new RawBlockBinary32NumericView(BlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = residualContractInstances.numericView.contract
  })
  private val residual = Module(new SzxFp32ResidualEncoder(BlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = residualContractInstances.residual.contract
  })
  private val bridge = Module(new SzxFp32ResidualSymbolToFragment(BlockSize))
  private val serializer =
    Module(new SzxFp32BlockedStreamSerializer(maxFrameSamples))

  statistics.io.in <> collector.io.out
  precision.io.in <> statistics.io.out
  // The generic retained-raw owner, explicit binary32 numeric view, and SZx
  // residual core are connected and recorded by one elaboration-time API.
  private val residualPhysicalConnections =
    new ContractCheckedConnectionLedger(
      SzxFp32ResidualInstanceGraphs.identity,
      residualContractInstances.entries)
  residualPhysicalConnections.connect(
    residualPhysicalConnections.bindOutput(
      rawStore, rawStore.io.readOut, residualContractInstances.rawStore, "read_out"),
    residualPhysicalConnections.bindInput(
      numericView, numericView.io.in, residualContractInstances.numericView, "in"))
  residualPhysicalConnections.connect(
    residualPhysicalConnections.bindOutput(
      numericView, numericView.io.out, residualContractInstances.numericView, "out"),
    residualPhysicalConnections.bindInput(
      residual, residual.io.in, residualContractInstances.residual, "in"))
  residualPhysicalConnections.parentOwnRemaining(
    residualContractInstances.rawStore,
    "surrounding SZx block controller owns capture, descriptor, addressed reads, release and status")
  residualPhysicalConnections.parentOwnRemaining(
    residualContractInstances.residual,
    "surrounding SZx block controller owns residual configuration, result forwarding and status")
  private[modularhwcomp] val checkedPhysicalResidualPath =
    residualPhysicalConnections.seal()
  io.out <> serializer.io.out

  private val activeReg = RegInit(false.B)
  private val configReg = Reg(new SzxFp32CodecConfig)
  private val expectedSamplesReg = RegInit(0.U(SampleCountBits.W))
  private val inputSamplesReg = RegInit(0.U(SampleCountBits.W))
  private val currentBlockReg = RegInit(0.U(32.W))
  private val blockCountReg = RegInit(0.U(32.W))
  private val schedulerCfgPendingReg = RegInit(false.B)
  private val precisionCfgPendingReg = RegInit(false.B)
  private val serializerCfgPendingReg = RegInit(false.B)
  private val rawCfgPendingReg = RegInit(false.B)
  private val rawDescriptorSeenReg = RegInit(false.B)
  private val rawDescriptorAvailableReg = RegInit(false.B)
  private val residualCfgPendingReg = RegInit(false.B)
  private val residualActiveReg = RegInit(false.B)
  private val releasePendingReg = RegInit(false.B)
  private val readPositionReg = RegInit(0.U(7.W))
  private val allReadsIssuedReg = RegInit(false.B)
  private val precisionReg = Reg(new SzxFp32PrecisionSummary)
  private val localResultValidReg = RegInit(false.B)
  private val localResultReg = Reg(new FrameResult(1))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  // Complete-codec strict-bound gate. The reusable residual encoder remains
  // byte-identical to the upstream symbol rule. This parent reconstructs the
  // final stored word and proves its exact dyadic error before a symbol enters
  // the whole-frame serializer.
  private object ResidualProofState extends ChiselEnum {
    val Idle, LaunchReconstruction, WaitReconstruction,
        LaunchProof, WaitProof, Output = Value
  }
  import ResidualProofState._
  private val residualProofStateReg = RegInit(Idle)
  private val residualInputBitsReg = RegInit(0.U(32.W))
  private val proofOriginalBitsReg = RegInit(0.U(32.W))
  private val proofReconstructedBitsReg = RegInit(0.U(32.W))
  private val proofSymbolReg = Reg(new SzxFp32ResidualSymbol(BlockSize))
  private val verifiedSymbolReg = Reg(new SzxFp32ResidualSymbol(BlockSize))
  private val reconstruction = Module(new Binary32AddSubRneIterative)
  private val exactProof = Module(new Binary32ExactAbsoluteErrorChecker)
  private val residualProofFailure = WireDefault(false.B)
  private val residualProofFailureStatus = WireDefault(
    StreamStatus.ErrorBoundViolation)

  reconstruction.io.in.valid := false.B
  reconstruction.io.in.bits.lhsBits := 0.U
  reconstruction.io.in.bits.rhsBits := 0.U
  reconstruction.io.in.bits.subtract := false.B
  reconstruction.io.out.ready := false.B
  exactProof.io.in.valid := false.B
  exactProof.io.in.bits.originalBits := 0.U
  exactProof.io.in.bits.reconstructedBits := 0.U
  exactProof.io.in.bits.errorBoundBits := configReg.errorBoundBits
  exactProof.io.out.ready := false.B

  residual.io.out.ready := residualProofStateReg === Idle
  when(residual.io.out.fire) {
    proofSymbolReg := residual.io.out.bits
    proofOriginalBitsReg := residualInputBitsReg
    residualProofStateReg := LaunchReconstruction
  }

  private val proofRemainder = precisionReg.requiredBits(2, 0)
  private val proofRightShift = Mux(
    proofRemainder === 0.U, 0.U, 8.U - proofRemainder)
  when(residualProofStateReg === LaunchReconstruction) {
    reconstruction.io.in.valid := true.B
    reconstruction.io.in.bits.lhsBits :=
      (proofSymbolReg.truncatedWord << proofRightShift)(31, 0)
    reconstruction.io.in.bits.rhsBits := precisionReg.storedMedianBits
    when(reconstruction.io.in.fire) {
      residualProofStateReg := WaitReconstruction
    }
  }
  when(residualProofStateReg === WaitReconstruction) {
    reconstruction.io.out.ready := true.B
    when(reconstruction.io.out.fire) {
      proofReconstructedBitsReg := reconstruction.io.out.bits.storedBits
      residualProofStateReg := LaunchProof
    }
  }
  when(residualProofStateReg === LaunchProof) {
    exactProof.io.in.valid := true.B
    exactProof.io.in.bits.originalBits := proofOriginalBitsReg
    exactProof.io.in.bits.reconstructedBits := proofReconstructedBitsReg
    when(exactProof.io.in.fire) {
      residualProofStateReg := WaitProof
    }
  }
  when(residualProofStateReg === WaitProof) {
    exactProof.io.out.ready := true.B
    when(exactProof.io.out.fire) {
      when(exactProof.io.out.bits.proofValid && exactProof.io.out.bits.pass) {
        verifiedSymbolReg := proofSymbolReg
        residualProofStateReg := Output
      }.otherwise {
        residualProofFailure := true.B
        residualProofFailureStatus := Mux(
          exactProof.io.out.bits.proofValid,
          StreamStatus.ErrorBoundViolation,
          exactProof.io.out.bits.status)
        residualProofStateReg := Idle
        residualActiveReg := false.B
        releasePendingReg := true.B
      }
    }
  }

  bridge.io.in.valid := residualProofStateReg === Output
  bridge.io.in.bits := verifiedSymbolReg
  when(bridge.io.in.fire) {
    residualProofStateReg := Idle
  }

  serializer.io.residual <> bridge.io.out
  residual.io.abort := residualProofFailure

  private def positiveFinite(word: UInt): Bool =
    !word(31) && word(30, 23) =/= 255.U && word(30, 0).orR

  private def currentItemCount: UInt = Mux(
    currentBlockReg + 1.U === blockCountReg,
    expectedSamplesReg - (currentBlockReg << 7),
    BlockSize.U)

  private def currentTag: BlockTag = {
    val tag = Wire(new BlockTag)
    tag.frameId := configReg.frame.frameId
    tag.blockIndex := currentBlockReg
    tag.itemCount := currentItemCount
    tag.lastBlock := currentBlockReg + 1.U === blockCountReg
    tag
  }

  private def publishLocalFailure(status: StreamStatus.Type): Unit = {
    localResultReg := 0.U.asTypeOf(new FrameResult(1))
    localResultReg.frameId := io.cfg.bits.frame.frameId
    localResultReg.status := status
    localResultReg.sourceId := moduleId.U
    localResultValidReg := true.B
    activeReg := false.B
  }

  errorValidReg := false.B
  io.cfg.ready := !activeReg && !localResultValidReg &&
    !serializer.io.result.valid

  scheduler.io.cfg.valid := activeReg && schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := BlockSize.U
  when(scheduler.io.cfg.fire) { schedulerCfgPendingReg := false.B }

  precision.io.cfg.valid := activeReg && precisionCfgPendingReg
  precision.io.cfg.bits.frameId := configReg.frame.frameId
  precision.io.cfg.bits.errorBoundBits := configReg.errorBoundBits
  when(precision.io.cfg.fire) { precisionCfgPendingReg := false.B }

  serializer.io.cfg.valid := activeReg && serializerCfgPendingReg
  serializer.io.cfg.bits := configReg.frame
  serializer.io.cfg.bits.inputCountKnown := false.B
  serializer.io.cfg.bits.inputItemCount := 0.U
  serializer.io.cfg.bits.flags := 0.U
  when(serializer.io.cfg.fire) { serializerCfgPendingReg := false.B }

  rawStore.io.cfg.valid := activeReg && rawCfgPendingReg
  rawStore.io.cfg.bits := currentTag
  when(rawStore.io.cfg.fire) { rawCfgPendingReg := false.B }

  private val frameConfigured = activeReg &&
    !schedulerCfgPendingReg && !precisionCfgPendingReg &&
    !serializerCfgPendingReg
  private val captureEnabled = frameConfigured &&
    !rawCfgPendingReg && !rawDescriptorSeenReg &&
    !residualCfgPendingReg && !residualActiveReg &&
    !releasePendingReg

  scheduler.io.in.valid := activeReg && frameConfigured && io.in.valid
  scheduler.io.in.bits := io.in.bits

  // Atomic two-consumer fork from the reusable scheduler into the block
  // collector and the durable raw owner.
  scheduler.io.out.ready := captureEnabled &&
    collector.io.in.ready && rawStore.io.in.ready
  collector.io.in.valid := captureEnabled && scheduler.io.out.valid &&
    rawStore.io.in.ready
  collector.io.in.bits := scheduler.io.out.bits
  rawStore.io.in.valid := captureEnabled && scheduler.io.out.valid &&
    collector.io.in.ready
  rawStore.io.in.bits.samples(0) := scheduler.io.out.bits.sample
  rawStore.io.in.bits.nSamples := 1.U
  rawStore.io.in.bits.frameStart := scheduler.io.out.bits.frameStart
  rawStore.io.in.bits.frameEnd := scheduler.io.out.bits.frameEnd
  io.in.ready := activeReg && frameConfigured && scheduler.io.in.ready

  rawStore.io.descriptor.ready := activeReg && !rawDescriptorSeenReg
  when(rawStore.io.descriptor.fire) {
    rawDescriptorSeenReg := true.B
    rawDescriptorAvailableReg :=
      rawStore.io.descriptor.bits.artifactAvailable
  }

  private val precisionFailure = precision.io.out.valid &&
    (!precision.io.out.bits.isValid ||
      precision.io.out.bits.status =/= StreamStatus.Success) &&
    rawDescriptorSeenReg && rawDescriptorAvailableReg &&
    !residualCfgPendingReg && !residualActiveReg && !releasePendingReg
  serializer.io.block.valid := precision.io.out.valid && !precisionFailure &&
    rawDescriptorSeenReg && rawDescriptorAvailableReg &&
    !residualCfgPendingReg && !residualActiveReg && !releasePendingReg
  serializer.io.block.bits := precision.io.out.bits
  precision.io.out.ready := Mux(
    precisionFailure,
    true.B,
    serializer.io.block.ready &&
      rawDescriptorSeenReg && rawDescriptorAvailableReg &&
      !residualCfgPendingReg && !residualActiveReg && !releasePendingReg)

  serializer.io.abort.valid := precisionFailure || residualProofFailure
  serializer.io.abort.bits := Mux(
    precisionFailure,
    precision.io.out.bits.status,
    residualProofFailureStatus)

  when(precision.io.out.fire) {
    precisionReg := precision.io.out.bits
    when(!precision.io.out.bits.isValid ||
        precision.io.out.bits.status =/= StreamStatus.Success) {
      releasePendingReg := true.B
    }.elsewhen(precision.io.out.bits.constantBlock) {
      releasePendingReg := true.B
    }.otherwise {
      residualCfgPendingReg := true.B
      readPositionReg := 0.U
      allReadsIssuedReg := false.B
    }
  }

  residual.io.cfg.valid := activeReg && residualCfgPendingReg
  residual.io.cfg.bits.tag := precisionReg.tag
  residual.io.cfg.bits.requiredBits := precisionReg.requiredBits
  residual.io.cfg.bits.storedMedianBits := precisionReg.storedMedianBits
  when(residual.io.cfg.fire) {
    residualCfgPendingReg := false.B
    residualActiveReg := true.B
  }

  rawStore.io.read.valid :=
    activeReg && residualActiveReg && !allReadsIssuedReg
  rawStore.io.read.bits.tag := precisionReg.tag
  rawStore.io.read.bits.position := readPositionReg
  when(rawStore.io.read.fire) {
    when(readPositionReg.pad(32) + 1.U >= precisionReg.tag.itemCount) {
      allReadsIssuedReg := true.B
    }.otherwise {
      readPositionReg := readPositionReg + 1.U
    }
  }

  // The encoder accepts at most one source while its symbol is pending. Keep
  // that source word until the matching residual symbol enters the proof gate.
  when(residual.io.in.fire) {
    residualInputBitsReg := residual.io.in.bits.storedBits
  }

  when(serializer.io.residual.fire &&
      serializer.io.residual.bits.position.pad(32) + 1.U ===
        serializer.io.residual.bits.tag.itemCount) {
    residualActiveReg := false.B
    releasePendingReg := true.B
  }

  rawStore.io.release.valid := activeReg && releasePendingReg
  rawStore.io.release.bits.tag := precisionReg.tag
  when(rawStore.io.release.fire) {
    releasePendingReg := false.B
    rawDescriptorSeenReg := false.B
    rawDescriptorAvailableReg := false.B
    when(!precisionReg.tag.lastBlock) {
      currentBlockReg := currentBlockReg + 1.U
      rawCfgPendingReg := true.B
    }
  }

  io.result.valid := localResultValidReg || serializer.io.result.valid
  io.result.bits := Mux(
    localResultValidReg, localResultReg, serializer.io.result.bits)
  serializer.io.result.ready := io.result.ready && !localResultValidReg
  when(localResultValidReg && io.result.ready) {
    localResultValidReg := false.B
  }
  when(serializer.io.result.fire) {
    activeReg := false.B
  }

  when(io.cfg.fire) {
    val frame = io.cfg.bits.frame
    val supported =
      frame.contractVersion === ProtocolVersion.current.U &&
        frame.inputCountKnown && frame.sourceCountKnown &&
        frame.inputItemCount === frame.sourceItemCount &&
        frame.sourceItemCount >= 1.U &&
        frame.sourceItemCount <= maxFrameSamples.U &&
        frame.elementBits === 32.U && frame.flags === 0.U &&
        positiveFinite(io.cfg.bits.errorBoundBits)
    configReg := io.cfg.bits
    expectedSamplesReg :=
      frame.sourceItemCount(SampleCountBits - 1, 0)
    blockCountReg := (frame.sourceItemCount + 127.U) >> 7
    inputSamplesReg := 0.U
    currentBlockReg := 0.U
    rawDescriptorSeenReg := false.B
    rawDescriptorAvailableReg := false.B
    residualCfgPendingReg := false.B
    residualActiveReg := false.B
    releasePendingReg := false.B
    allReadsIssuedReg := false.B
    when(supported) {
      activeReg := true.B
      schedulerCfgPendingReg := true.B
      precisionCfgPendingReg := true.B
      serializerCfgPendingReg := true.B
      rawCfgPendingReg := true.B
    }.otherwise {
      publishLocalFailure(StreamStatus.UnsupportedConfig)
    }
  }

  when(io.in.fire) {
    val next = inputSamplesReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "SZx FP32 compressor requires one active sample per beat")
    assert(io.in.bits.frameStart === (inputSamplesReg === 0.U),
      "SZx FP32 compressor frameStart disagrees with configured extent")
    assert(io.in.bits.frameEnd === (next === expectedSamplesReg),
      "SZx FP32 compressor frameEnd disagrees with configured extent")
    inputSamplesReg := next
  }

  private val childErrorValid =
    rawStore.io.error.valid || statistics.io.error.valid ||
      precision.io.cfgError.valid || residual.io.cfgError.valid ||
      bridge.io.error.valid || serializer.io.error.valid
  private val childErrorStatus = MuxCase(StreamStatus.InternalError, Seq(
    serializer.io.error.valid -> serializer.io.error.bits,
    bridge.io.error.valid -> bridge.io.error.bits,
    residual.io.cfgError.valid -> residual.io.cfgError.bits,
    precision.io.cfgError.valid -> precision.io.cfgError.bits,
    statistics.io.error.valid -> statistics.io.error.bits,
    rawStore.io.error.valid -> rawStore.io.error.bits))
  when(childErrorValid) {
    errorValidReg := true.B
    errorStatusReg := childErrorStatus
  }
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || localResultValidReg || serializer.io.busy
}

object EmitSzxFp32Compressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32Compressor(4096),
    Array("--target-dir", "build/szx_fp32_compressor_4096")
  )
}
