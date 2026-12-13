/*
 * ReMoZ | alp | AlpFp32FrameCompressor4096
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.alp

import chisel3._
import chisel3.util._
import modularhwcomp.families.alp._
import modularhwcomp.formats.alp._
import modularhwcomp.protocol._

/**
  * Complete fixed-row-group compressor for the pinned ALP FP32 profile.
  *
  * One canonical 4,096-value binary32 frame is retained in an addressed memory.
  * Values 0,32,...,992 form the exact upstream first-level 32-value probe. The
  * resulting decimal-ALP or ALP-RD state is shared by all four 1,024-value
  * vectors. Each vector then composes the selected-value encoder, addressed
  * vector artifact store/analyzer, generic LSB packing, and exact ALP1 vector
  * serializer. The frame header and vector records form one byte stream.
  *
  * The fixed extent intentionally makes this the first bounded production
  * profile rather than a universal ALP front end. No frame-wide mapped-value
  * register exists: raw patterns occupy one memory and the selected vector
  * artifact is reused and released before the following vector is processed.
  */
class AlpFp32FrameCompressor4096(
    val moduleId: Int = 780,
    val usePipelinedArithmetic: Boolean = false,
    val usePipelinedAddSubtract: Boolean = false,
    val useFusedRdBoundary: Boolean = false,
    val useStreamedRdBoundary: Boolean = false) extends Module {
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val FrameSamples = 4096
  private val VectorSamples = 1024
  private val VectorCount = 4

  private object State extends ChiselEnum {
    val idle, capture, selectionWait, headerSend, headerEmit,
      storeConfig, encoderConfig, rawIssue, rawWait, rawSend,
      descriptorCommand, serialize, release = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
  })

  private val stateReg = RegInit(State.idle)
  private val activeReg = RegInit(false.B)
  private val resetChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || resetChildrenReg

  private val selector = withReset(childReset) {
    Module(new AlpFp32RowGroupSelector(
      usePipelinedArithmetic,
      usePipelinedAddSubtract))
  }
  private val header = withReset(childReset) {
    Module(new AlpFp32FrameHeaderSerializer)
  }
  private val encoder = withReset(childReset) {
    Module(new AlpFp32SelectedValueEncoder(
      usePipelinedArithmetic,
      usePipelinedAddSubtract,
      useFusedRdBoundary,
      useStreamedRdBoundary))
  }
  private val store = withReset(childReset) {
    Module(new AlpFp32VectorArtifactStoreAddressed)
  }
  private val serializer = withReset(childReset) {
    Module(new AlpFp32VectorPayloadSerializerAddressed)
  }
  private val rawMemory = SyncReadMem(FrameSamples, UInt(32.W))

  private val commandReg = Reg(new FrameCommand)
  private val selectionReg = Reg(new AlpFp32RowGroupSelection)
  private val inputPositionReg = RegInit(0.U(12.W))
  private val selectorSampleIndexReg = RegInit(0.U(6.W))
  private val vectorIndexReg = RegInit(0.U(2.W))
  private val vectorPositionReg = RegInit(0.U(10.W))
  private val rawValueReg = Reg(UInt(32.W))
  private val outputBytesReg = RegInit(0.U(64.W))
  private val currentVectorBytesReg = RegInit(0.U(16.W))
  private val completedVectorsReg = RegInit(0.U(3.W))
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
      inputItems: UInt,
      outputBytes: UInt,
      vectors: UInt): Unit = {
    activeReg := false.B
    stateReg := State.idle
    resetChildrenReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItems
    resultReg.outputItems(0) := outputBytes
    resultReg.outputBytes(0) := outputBytes
    resultReg.blockCount := vectors
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.inputCountKnown &&
        io.cfg.bits.sourceCountKnown &&
        io.cfg.bits.inputItemCount === FrameSamples.U &&
        io.cfg.bits.sourceItemCount === FrameSamples.U &&
        io.cfg.bits.elementBits === 32.U &&
        !io.cfg.bits.signedData &&
        io.cfg.bits.flags === 0.U

    commandReg := io.cfg.bits
    inputPositionReg := 0.U
    selectorSampleIndexReg := 0.U
    vectorIndexReg := 0.U
    vectorPositionReg := 0.U
    outputBytesReg := 0.U
    currentVectorBytesReg := 0.U
    completedVectorsReg := 0.U
    when(supported) {
      activeReg := true.B
      stateReg := State.capture
    }.otherwise {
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

  private val needsSelectorSample =
    inputPositionReg < VectorSamples.U &&
      inputPositionReg(4, 0) === 0.U
  private val inputCanonical =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === (inputPositionReg === 0.U) &&
      io.in.bits.frameEnd === (inputPositionReg === (FrameSamples - 1).U)

  selector.io.in.valid :=
    activeReg && stateReg === State.capture && io.in.valid &&
      inputCanonical && needsSelectorSample
  selector.io.in.bits.storedBits := io.in.bits.samples(0)
  selector.io.in.bits.frameStart := selectorSampleIndexReg === 0.U
  selector.io.in.bits.frameEnd := selectorSampleIndexReg === 31.U
  selector.io.in.bits.isValid := true.B
  selector.io.out.ready :=
    activeReg && stateReg === State.selectionWait

  io.in.ready := activeReg && stateReg === State.capture && Mux(
    !inputCanonical,
    true.B,
    !needsSelectorSample || selector.io.in.ready)

  when(activeReg && stateReg === State.capture && io.in.fire) {
    when(!inputCanonical) {
      finish(
        StreamStatus.ProtocolViolation,
        inputPositionReg + io.in.bits.nSamples,
        0.U,
        0.U)
    }.otherwise {
      rawMemory.write(inputPositionReg, io.in.bits.samples(0))
      when(needsSelectorSample) {
        selectorSampleIndexReg := selectorSampleIndexReg + 1.U
      }
      when(inputPositionReg === (FrameSamples - 1).U) {
        stateReg := State.selectionWait
      }.otherwise {
        inputPositionReg := inputPositionReg + 1.U
      }
    }
  }

  when(activeReg && stateReg === State.selectionWait &&
      selector.io.out.fire) {
    when(!selector.io.out.bits.isValid) {
      finish(
        StreamStatus.InternalError,
        FrameSamples.U,
        0.U,
        0.U)
    }.otherwise {
      selectionReg := selector.io.out.bits
      stateReg := State.headerSend
    }
  }

  header.io.in.valid := activeReg && stateReg === State.headerSend
  header.io.in.bits.schemeRd := selectionReg.schemeRd
  header.io.in.bits.sampleCount := FrameSamples.U
  header.io.in.bits.vectorCount := VectorCount.U
  header.io.in.bits.rightBitWidth := selectionReg.rightBitWidth
  header.io.in.bits.leftBitWidth := selectionReg.leftBitWidth
  header.io.in.bits.dictionarySize := selectionReg.dictionarySize
  header.io.in.bits.dictionary := selectionReg.dictionary
  header.io.in.bits.isValid := selectionReg.isValid
  when(activeReg && stateReg === State.headerSend && header.io.in.fire) {
    stateReg := State.headerEmit
  }

  store.io.cfg.valid := activeReg && stateReg === State.storeConfig
  store.io.cfg.bits.frameId := commandReg.frameId
  store.io.cfg.bits.vectorIndex := vectorIndexReg
  store.io.cfg.bits.selection := selectionReg
  when(activeReg && stateReg === State.storeConfig && store.io.cfg.fire) {
    stateReg := State.encoderConfig
  }

  encoder.io.cfg.valid := activeReg && stateReg === State.encoderConfig
  encoder.io.cfg.bits := selectionReg
  when(activeReg && stateReg === State.encoderConfig &&
      encoder.io.cfg.fire) {
    vectorPositionReg := 0.U
    stateReg := State.rawIssue
  }

  private val rawAddress = Cat(vectorIndexReg, vectorPositionReg)
  private val rawReadData =
    rawMemory.read(rawAddress, activeReg && stateReg === State.rawIssue)
  when(activeReg && stateReg === State.rawIssue) {
    stateReg := State.rawWait
  }
  when(activeReg && stateReg === State.rawWait) {
    rawValueReg := rawReadData
    stateReg := State.rawSend
  }

  encoder.io.in.valid := activeReg && stateReg === State.rawSend
  encoder.io.in.bits.storedBits := rawValueReg
  encoder.io.in.bits.frameStart := vectorPositionReg === 0.U
  encoder.io.in.bits.frameEnd := vectorPositionReg === (VectorSamples - 1).U
  encoder.io.in.bits.isValid := true.B
  when(activeReg && stateReg === State.rawSend && encoder.io.in.fire) {
    when(vectorPositionReg === (VectorSamples - 1).U) {
      stateReg := State.descriptorCommand
    }.otherwise {
      vectorPositionReg := vectorPositionReg + 1.U
      stateReg := State.rawIssue
    }
  }

  store.io.in <> encoder.io.out

  serializer.io.command.valid :=
    activeReg && stateReg === State.descriptorCommand &&
      store.io.descriptor.valid
  serializer.io.command.bits := store.io.descriptor.bits
  store.io.descriptor.ready :=
    activeReg && stateReg === State.descriptorCommand &&
      serializer.io.command.ready
  when(activeReg && stateReg === State.descriptorCommand &&
      serializer.io.command.fire) {
    currentVectorBytesReg := 0.U
    stateReg := State.serialize
  }

  store.io.read <> serializer.io.read
  serializer.io.readOut <> store.io.readOut

  store.io.release.valid := activeReg && stateReg === State.release
  store.io.release.bits.frameId := commandReg.frameId
  store.io.release.bits.vectorIndex := vectorIndexReg

  private val headerSelected = stateReg === State.headerEmit
  private val vectorSelected = stateReg === State.serialize
  private val selectedOutputValid = Mux(
    headerSelected,
    header.io.out.valid,
    Mux(vectorSelected, serializer.io.out.valid, false.B))
  private val selectedOutputBits = Mux(
    headerSelected,
    header.io.out.bits,
    serializer.io.out.bits)
  private val headerOutputCanonical =
    header.io.out.bits.nBytes === 1.U &&
      header.io.out.bits.frameStart === (outputBytesReg === 0.U)
  private val vectorOutputCanonical =
    serializer.io.out.bits.nBytes === 1.U &&
      serializer.io.out.bits.frameStart ===
        (currentVectorBytesReg === 0.U)

  io.out.valid := activeReg && selectedOutputValid && Mux(
    headerSelected, headerOutputCanonical, vectorOutputCanonical)
  io.out.bits.data := selectedOutputBits.data
  io.out.bits.nBytes := selectedOutputBits.nBytes
  io.out.bits.frameStart :=
    headerSelected && header.io.out.bits.frameStart
  io.out.bits.frameEnd :=
    vectorSelected && vectorIndexReg === (VectorCount - 1).U &&
      serializer.io.out.bits.frameEnd

  header.io.out.ready :=
    activeReg && headerSelected && io.out.ready && headerOutputCanonical
  serializer.io.out.ready :=
    activeReg && vectorSelected && io.out.ready && vectorOutputCanonical
  serializer.io.result.ready := activeReg && stateReg === State.serialize

  when(activeReg && io.out.fire) {
    outputBytesReg := outputBytesReg + 1.U
    when(vectorSelected) {
      currentVectorBytesReg := currentVectorBytesReg + 1.U
    }
    when(headerSelected && header.io.out.bits.frameEnd) {
      stateReg := State.storeConfig
    }
  }

  when(activeReg && stateReg === State.serialize &&
      serializer.io.result.fire) {
    val resultMatches =
      serializer.io.result.bits.frameId === commandReg.frameId &&
        serializer.io.result.bits.vectorIndex === vectorIndexReg &&
        serializer.io.result.bits.byteCount === currentVectorBytesReg
    when(!serializer.io.result.bits.committed ||
        serializer.io.result.bits.status =/= StreamStatus.Success) {
      finish(
        serializer.io.result.bits.status,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }.elsewhen(!resultMatches) {
      finish(
        StreamStatus.InternalError,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }.otherwise {
      stateReg := State.release
    }
  }

  when(activeReg && stateReg === State.release && store.io.release.fire) {
    val nextCompleted = completedVectorsReg + 1.U
    completedVectorsReg := nextCompleted
    when(vectorIndexReg === (VectorCount - 1).U) {
      finish(
        StreamStatus.Success,
        FrameSamples.U,
        outputBytesReg,
        nextCompleted)
    }.otherwise {
      vectorIndexReg := vectorIndexReg + 1.U
      vectorPositionReg := 0.U
      stateReg := State.storeConfig
    }
  }

  when(activeReg) {
    when(header.io.error.valid) {
      finish(
        header.io.error.bits,
        inputPositionReg,
        outputBytesReg,
        completedVectorsReg)
    }.elsewhen(encoder.io.cfgError || store.io.error.valid) {
      finish(
        StreamStatus.InternalError,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }.elsewhen(serializer.io.error.valid) {
      finish(
        serializer.io.error.bits,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }.elsewhen(headerSelected && header.io.out.valid &&
        !headerOutputCanonical) {
      finish(
        StreamStatus.InternalError,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }.elsewhen(vectorSelected && serializer.io.out.valid &&
        !vectorOutputCanonical) {
      finish(
        StreamStatus.InternalError,
        FrameSamples.U,
        outputBytesReg,
        completedVectorsReg)
    }
  }
}

object EmitAlpFp32FrameCompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32FrameCompressor4096,
    Array("--target-dir", "build/alp_fp32_frame_compressor_4096"))
}

/** Emits the compatible low-latency multiply alternative selected by R5. */
object EmitAlpFp32FrameCompressor4096PipelinedMultiplyR5 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32FrameCompressor4096(
      usePipelinedArithmetic = true,
      usePipelinedAddSubtract = false),
    Array(
      "--target-dir",
      "build/alp_fp32_frame_compressor_4096_pipelined_multiply_r5"))
}
