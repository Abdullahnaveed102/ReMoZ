/*
 * ReMoZ | protocol | StoredBitCodecRoundTripController
 * Codec-neutral lifecycle controller for an exact scalar -> byte codec -> scalar
 * composition.
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ScalarFormatLittleEndian
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._

/**
  * Codec-neutral lifecycle controller for an exact scalar -> byte codec ->
  * scalar composition.
  *
  * The public command counts scalars while the two codec children count bytes.
  * This controller owns that conversion, independently delivers commands to
  * both children and both frame guards, and joins child completion with final
  * scalar-sink acceptance. It contains no LZ4, Snappy, or payload arithmetic.
  *
  * minimumEncodedBytes, expectedInverseBlockCount, and the optional matching
  * rule describe the selected byte-container contract. They are elaboration-
  * time structural checks rather than runtime codec policy.
  */
class StoredBitCodecRoundTripController(
    val scalarFormat: ScalarFormat,
    val maxFrameBytes: Int = 64,
    val minimumEncodedBytes: Int = 25,
    val expectedInverseBlockCount: Int = 1,
    val inverseBlockCountMatchesCompressor: Boolean = false,
    val moduleId: Int = 522
) extends Module {
  private val storageBits =
    ScalarFormatLittleEndian.requireSupported(scalarFormat)
  private val bytesPerScalar = storageBits / 8
  private val maxFrameScalars = maxFrameBytes / bytesPerScalar
  private val publicSignedData = ScalarFormat.signedData(scalarFormat)

  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(maxFrameBytes % bytesPerScalar == 0)
  require(minimumEncodedBytes >= 1)
  require(expectedInverseBlockCount >= 0)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val ingressCfg = Decoupled(new FramedSampleGuardCommand)
    val egressCfg = Decoupled(new FramedSampleGuardCommand)
    val compressorCfg = Decoupled(new FrameCommand)
    val decompressorCfg = Decoupled(new FrameCommand)
    val compressorResult = Flipped(Decoupled(new FrameResult(1)))
    val decompressorResult = Flipped(Decoupled(new FrameResult(1)))
    val ingressError = Flipped(Valid(StreamStatus()))
    val sourceError = Flipped(Valid(StreamStatus()))
    val parserError = Flipped(Valid(StreamStatus()))
    val sinkError = Flipped(Valid(StreamStatus()))
    val sinkDone = Flipped(Valid(new FramedSampleCompletion))
    val result = Decoupled(new FrameResult(1))
    val abort = Output(Bool())
    val ingressClear = Output(Bool())
    val egressClear = Output(Bool())
    val publicDataEnable = Output(Bool())
  })

  val activeReg = RegInit(false.B)
  val compressorCfgPendingReg = RegInit(false.B)
  val ingressCfgPendingReg = RegInit(false.B)
  val egressCfgPendingReg = RegInit(false.B)
  val decompressorCfgPendingReg = RegInit(false.B)
  val compressorDoneReg = RegInit(false.B)
  val decompressorDoneReg = RegInit(false.B)
  val sinkDoneReg = RegInit(false.B)
  val scalarCountReg = RegInit(0.U(64.W))
  val byteCountReg = RegInit(0.U(64.W))
  val frameIdReg = RegInit(0.U(16.W))
  val compressorBlockCountReg = RegInit(0.U(32.W))
  val compressorOutputBytesReg = RegInit(0.U(64.W))
  val resultValidReg = RegInit(false.B)
  val resultReg = Reg(new FrameResult(1))
  val abortReg = RegInit(false.B)

  abortReg := false.B
  io.abort := abortReg

  io.cfg.ready := !activeReg && !resultValidReg &&
    !compressorCfgPendingReg && !decompressorCfgPendingReg &&
    !ingressCfgPendingReg && !egressCfgPendingReg

  private def childCommand(inputKnown: Bool, inputItems: UInt): FrameCommand = {
    val command = Wire(new FrameCommand)
    command.contractVersion := ProtocolVersion.current.U
    command.frameId := frameIdReg
    command.inputCountKnown := inputKnown
    command.inputItemCount := inputItems
    command.sourceCountKnown := true.B
    command.sourceItemCount := byteCountReg
    command.elementBits := storageBits.U
    command.signedData := false.B
    command.flags := 0.U
    command
  }

  io.ingressCfg.valid := ingressCfgPendingReg
  io.ingressCfg.bits.expectedSamples := scalarCountReg
  when(io.ingressCfg.fire) {
    ingressCfgPendingReg := false.B
  }

  io.egressCfg.valid := egressCfgPendingReg
  io.egressCfg.bits.expectedSamples := scalarCountReg
  when(io.egressCfg.fire) {
    egressCfgPendingReg := false.B
  }

  io.compressorCfg.valid := compressorCfgPendingReg
  io.compressorCfg.bits := childCommand(true.B, byteCountReg)
  when(io.compressorCfg.fire) {
    compressorCfgPendingReg := false.B
  }

  io.decompressorCfg.valid := decompressorCfgPendingReg
  io.decompressorCfg.bits := childCommand(false.B, 0.U)
  when(io.decompressorCfg.fire) {
    decompressorCfgPendingReg := false.B
  }

  io.compressorResult.ready := activeReg && !compressorDoneReg
  io.decompressorResult.ready := activeReg && !decompressorDoneReg

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  io.ingressClear := abortReg || io.result.fire
  io.egressClear := abortReg || io.result.fire
  when(io.result.fire) {
    resultValidReg := false.B
  }

  private def publishResult(status: StreamStatus.Type): Unit = {
    activeReg := false.B
    compressorCfgPendingReg := false.B
    ingressCfgPendingReg := false.B
    egressCfgPendingReg := false.B
    decompressorCfgPendingReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := scalarCountReg
    resultReg.outputItems(0) := Mux(
      status === StreamStatus.Success, scalarCountReg, 0.U)
    resultReg.outputBytes(0) := Mux(
      status === StreamStatus.Success, byteCountReg, 0.U)
    resultReg.blockCount := Mux(
      status === StreamStatus.Success, compressorBlockCountReg, 0.U)
    resultValidReg := true.B
  }

  when(io.cfg.fire) {
    val countsAgree = io.cfg.bits.inputItemCount ===
      io.cfg.bits.sourceItemCount
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown && io.cfg.bits.sourceCountKnown &&
      countsAgree &&
      io.cfg.bits.sourceItemCount <= maxFrameScalars.U &&
      io.cfg.bits.elementBits === storageBits.U &&
      io.cfg.bits.signedData === publicSignedData.B && io.cfg.bits.flags === 0.U
    val byteCount = io.cfg.bits.sourceItemCount * bytesPerScalar.U

    frameIdReg := io.cfg.bits.frameId
    scalarCountReg := io.cfg.bits.sourceItemCount
    byteCountReg := byteCount
    compressorDoneReg := false.B
    decompressorDoneReg := false.B
    sinkDoneReg := io.cfg.bits.sourceItemCount === 0.U
    compressorBlockCountReg := 0.U
    compressorOutputBytesReg := 0.U

    when(supported) {
      activeReg := true.B
      compressorCfgPendingReg := true.B
      ingressCfgPendingReg := true.B
      egressCfgPendingReg := true.B
      decompressorCfgPendingReg := true.B
    }.otherwise {
      activeReg := false.B
      compressorCfgPendingReg := false.B
      decompressorCfgPendingReg := false.B
      ingressCfgPendingReg := false.B
      egressCfgPendingReg := false.B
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

  val currentCompressorOutputBytes = Mux(
    io.compressorResult.valid &&
      io.compressorResult.bits.status === StreamStatus.Success,
    io.compressorResult.bits.outputBytes(0),
    compressorOutputBytesReg)
  val compressorResultMismatch = io.compressorResult.valid &&
    io.compressorResult.bits.status === StreamStatus.Success && (
      io.compressorResult.bits.frameId =/= frameIdReg ||
      io.compressorResult.bits.inputItems =/= byteCountReg ||
      io.compressorResult.bits.outputItems(0) =/=
        io.compressorResult.bits.outputBytes(0) ||
      io.compressorResult.bits.outputBytes(0) < minimumEncodedBytes.U)
  val compressorResultAvailable = compressorDoneReg ||
    (io.compressorResult.valid &&
      io.compressorResult.bits.status === StreamStatus.Success &&
      !compressorResultMismatch)
  val currentCompressorBlockCount = Mux(
    io.compressorResult.valid &&
      io.compressorResult.bits.status === StreamStatus.Success,
    io.compressorResult.bits.blockCount, compressorBlockCountReg)
  val decompressorResultMismatch = io.decompressorResult.valid &&
    io.decompressorResult.bits.status === StreamStatus.Success && (
      io.decompressorResult.bits.frameId =/= frameIdReg ||
      !compressorResultAvailable ||
      io.decompressorResult.bits.inputItems =/= currentCompressorOutputBytes ||
      io.decompressorResult.bits.outputItems(0) =/= byteCountReg ||
      io.decompressorResult.bits.outputBytes(0) =/= byteCountReg ||
      io.decompressorResult.bits.blockCount =/= Mux(
        inverseBlockCountMatchesCompressor.B,
        currentCompressorBlockCount,
        expectedInverseBlockCount.U))

  val childResultError = io.compressorResult.valid &&
    io.compressorResult.bits.status =/= StreamStatus.Success
  val inverseResultError = io.decompressorResult.valid &&
    io.decompressorResult.bits.status =/= StreamStatus.Success
  val terminalError = activeReg && (
    io.ingressError.valid || io.sourceError.valid || io.parserError.valid ||
    io.sinkError.valid || childResultError || inverseResultError ||
    compressorResultMismatch || decompressorResultMismatch)
  val terminalStatus = Mux(io.ingressError.valid, io.ingressError.bits,
    Mux(io.sourceError.valid, io.sourceError.bits,
      Mux(io.parserError.valid, io.parserError.bits,
        Mux(io.sinkError.valid, io.sinkError.bits,
          Mux(childResultError, io.compressorResult.bits.status,
            Mux(inverseResultError, io.decompressorResult.bits.status,
              StreamStatus.LengthMismatch))))))

  io.publicDataEnable := activeReg && !resultValidReg && !abortReg &&
    !terminalError && !compressorCfgPendingReg && !decompressorCfgPendingReg &&
    !ingressCfgPendingReg && !egressCfgPendingReg

  when(terminalError) {
    publishResult(terminalStatus)
    abortReg := true.B
    compressorDoneReg := false.B
    decompressorDoneReg := false.B
    sinkDoneReg := false.B
  }.elsewhen(activeReg) {
    when(io.compressorResult.fire) {
      compressorDoneReg := true.B
      compressorBlockCountReg := io.compressorResult.bits.blockCount
      compressorOutputBytesReg := io.compressorResult.bits.outputBytes(0)
    }
    when(io.decompressorResult.fire) {
      decompressorDoneReg := true.B
    }
    when(io.sinkDone.valid) {
      sinkDoneReg := true.B
    }

    val compressorDoneNext =
      compressorDoneReg || io.compressorResult.fire
    val decompressorDoneNext =
      decompressorDoneReg || io.decompressorResult.fire
    val sinkDoneNext = sinkDoneReg || io.sinkDone.valid
    when(compressorDoneNext && decompressorDoneNext && sinkDoneNext) {
      activeReg := false.B
      compressorCfgPendingReg := false.B
      decompressorCfgPendingReg := false.B
      resultReg.frameId := frameIdReg
      ingressCfgPendingReg := false.B
      egressCfgPendingReg := false.B
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := scalarCountReg
      resultReg.outputItems(0) := scalarCountReg
      resultReg.outputBytes(0) := byteCountReg
      resultReg.blockCount := Mux(
        io.compressorResult.fire,
        io.compressorResult.bits.blockCount,
        compressorBlockCountReg)
      resultValidReg := true.B
    }
  }
}
