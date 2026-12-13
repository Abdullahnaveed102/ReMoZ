/*
 * ReMoZ | sperr | SperrSpeck2dUInt16Encoder16x16
 *
 * - Input: in (SperrQuantizedCoefficient).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Fixed-capacity set descriptor used by the 16x16 SPECK scheduler. */
private final class SperrSpeck2dSet extends Bundle {
  val startX = UInt(4.W)
  val startY = UInt(4.W)
  val lengthX = UInt(5.W)
  val lengthY = UInt(5.W)
  val level = UInt(3.W)
  val valid = Bool()
}

/**
  * Reference-faithful SPERR v0.8.5 SPECK2D encoder for a 16x16 uint16 tile.
  *
  * The bounded controller implements the official LIP, level-ordered LIS,
  * Type-I, and refinement passes. Significant sets are partitioned depth-first
  * in QccPack order (BR, BL, TR, TL), while the Type-I complement uses the
  * official BR, TR, BL order. Decisions and signs are appended LSB-first; the
  * resulting nine-byte SPECK header contains the bit-plane count and little-
  * endian useful-bit count before the retained payload bytes.
  *
  * This first exact profile accepts the uint16 width selected by SPERR for the
  * retained 16x16 PWE workload. Arithmetic-free one-bit-per-cycle traversal is
  * intentionally conservative and separates coding correctness from later
  * parallelization.
  */
class SperrSpeck2dUInt16Encoder16x16 extends Module {
  private val MaxSets = 96
  private val MaxPayloadBytes = 4096

  private object State extends ChiselEnum {
    val Load, Initialize, LipScan, PixelDecision, PixelEvaluate,
        PixelAfterDecision, PixelSign, LisScan, SetScan, SetEvaluate,
        SetEmitDecision, SetHandle, StackProcess, IScan, IEvaluate,
        IEmitDecision, IChildren, RefineScan, RefineEvaluate,
        Finish, Header, PayloadIssue, PayloadWait, PayloadOutput = Value
  }
  private object Source extends ChiselEnum {
    val TopLip, TopLis, StackChild, IChild = Value
  }
  import Source._
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SperrQuantizedCoefficient))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val magnitudes = Reg(Vec(256, UInt(16.W)))
  private val signsReg = RegInit(0.U(256.W))
  private val lipMaskReg = RegInit(0.U(256.W))
  private val lspMaskReg = RegInit(0.U(256.W))
  private val lspNewMaskReg = RegInit(0.U(256.W))
  private val list = Reg(Vec(MaxSets, new SperrSpeck2dSet))
  private val stackSet = Reg(Vec(4, new SperrSpeck2dSet))
  private val stackChild = Reg(Vec(4, UInt(3.W)))
  private val stackCounter = Reg(Vec(4, UInt(3.W)))
  private val payload = SyncReadMem(MaxPayloadBytes, UInt(8.W))

  private val stateReg = RegInit(Load)
  private val loadIndexReg = RegInit(0.U(8.W))
  private val maximumReg = RegInit(0.U(16.W))
  private val numBitplanesReg = RegInit(0.U(5.W))
  private val planeReg = RegInit(0.U(4.W))
  private val lipIndexReg = RegInit(0.U(9.W))
  private val refineIndexReg = RegInit(0.U(9.W))
  private val listCountReg = RegInit(0.U(7.W))
  private val listLevelReg = RegInit(4.U(3.W))
  private val listScanReg = RegInit(0.U(7.W))
  private val stackDepthReg = RegInit(0.U(3.W))
  private val rootReturnsToIReg = RegInit(false.B)
  private val iActiveReg = RegInit(true.B)
  private val iScanIndexReg = RegInit(0.U(9.W))
  private val iSignificantReg = RegInit(false.B)
  private val iChildReg = RegInit(0.U(2.W))

  private val decisionSetReg = Reg(new SperrSpeck2dSet)
  private val decisionListIndexReg = Reg(UInt(7.W))
  private val decisionSourceReg = Reg(Source())
  private val decisionSignificantReg = RegInit(false.B)
  private val scanXReg = Reg(UInt(4.W))
  private val scanYReg = Reg(UInt(4.W))
  private val pixelIndexReg = Reg(UInt(8.W))
  private val pixelSourceReg = Reg(Source())
  private val pixelSignificantReg = RegInit(false.B)
  private val magnitudeReg = Reg(UInt(16.W))
  private val complementReg = Reg(Bool())

  private val totalBitsReg = RegInit(0.U(16.W))
  private val payloadByteIndexReg = RegInit(0.U(13.W))
  private val payloadBitIndexReg = RegInit(0.U(3.W))
  private val payloadByteReg = RegInit(0.U(8.W))
  private val payloadBytesReg = RegInit(0.U(13.W))
  private val headerIndexReg = RegInit(0.U(4.W))
  private val outputPayloadIndexReg = RegInit(0.U(13.W))
  private val outputPayloadByteReg = Reg(UInt(8.W))

  private val threshold = (1.U(16.W) << planeReg)(15, 0)
  private val payloadRead = payload.read(
    outputPayloadIndexReg, stateReg === PayloadIssue)

  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Header || stateReg === PayloadOutput
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === Header && headerIndexReg === 0.U
  io.out.bits.frameEnd :=
    (stateReg === Header && headerIndexReg === 8.U && payloadBytesReg === 0.U) ||
      (stateReg === PayloadOutput &&
        outputPayloadIndexReg + 1.U === payloadBytesReg)
  private val usefulShift = (headerIndexReg - 1.U) << 3
  private val headerByte = Mux(
    headerIndexReg === 0.U,
    numBitplanesReg,
    (totalBitsReg >> usefulShift)(7, 0))
  io.out.bits.data := Mux(
    stateReg === Header, headerByte, outputPayloadByteReg)
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  private def appendBit(value: Bool): Unit = {
    val updated = payloadByteReg | (value.asUInt << payloadBitIndexReg)
    assert(totalBitsReg < (MaxPayloadBytes * 8).U,
      "bounded SPECK2D payload capacity exceeded")
    totalBitsReg := totalBitsReg + 1.U
    when(payloadBitIndexReg === 7.U) {
      payload.write(payloadByteIndexReg, updated)
      payloadByteIndexReg := payloadByteIndexReg + 1.U
      payloadBitIndexReg := 0.U
      payloadByteReg := 0.U
    }.otherwise {
      payloadBitIndexReg := payloadBitIndexReg + 1.U
      payloadByteReg := updated
    }
  }

  private def returnFromPixel(): Unit = {
    switch(pixelSourceReg) {
      is(TopLip) { stateReg := LipScan }
      is(StackChild) { stateReg := StackProcess }
      is(IChild) { stateReg := IChildren }
      is(TopLis) { stateReg := LisScan }
    }
  }

  private def returnFromSet(): Unit = {
    switch(decisionSourceReg) {
      is(TopLis) { stateReg := LisScan }
      is(StackChild) { stateReg := StackProcess }
      is(IChild) { stateReg := IChildren }
      is(TopLip) { stateReg := LipScan }
    }
  }

  when(io.in.fire) {
    val shapeValid = io.in.bits.frameStart === (loadIndexReg === 0.U) &&
      io.in.bits.frameEnd === (loadIndexReg === 255.U)
    val magnitudeValid = io.in.bits.magnitude <= 65535.U
    val canonicalZero = io.in.bits.magnitude.orR || io.in.bits.nonnegative
    when(!shapeValid || !magnitudeValid || !canonicalZero) {
      io.error.valid := true.B
      io.error.bits := Mux(
        !magnitudeValid,
        StreamStatus.UnsupportedConfig,
        StreamStatus.ProtocolViolation)
      loadIndexReg := 0.U
      maximumReg := 0.U
    }.otherwise {
      magnitudes(loadIndexReg) := io.in.bits.magnitude(15, 0)
      signsReg := signsReg.bitSet(loadIndexReg, io.in.bits.nonnegative)
      when(io.in.bits.magnitude > maximumReg) {
        maximumReg := io.in.bits.magnitude(15, 0)
      }
      when(loadIndexReg === 255.U) {
        loadIndexReg := 0.U
        stateReg := Initialize
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  when(stateReg === Initialize) {
    val leadingZeros = PriorityEncoder(Reverse(maximumReg))
    val width = Mux(maximumReg === 0.U, 0.U, 16.U - leadingZeros)
    numBitplanesReg := width
    planeReg := Mux(width === 0.U, 0.U, width - 1.U)
    lipMaskReg := 0.U
    lspMaskReg := 0.U
    lspNewMaskReg := 0.U
    list(0).startX := 0.U
    list(0).startY := 0.U
    list(0).lengthX := 8.U
    list(0).lengthY := 8.U
    list(0).level := 1.U
    list(0).valid := true.B
    listCountReg := 1.U
    stackDepthReg := 0.U
    iActiveReg := true.B
    totalBitsReg := 0.U
    payloadByteIndexReg := 0.U
    payloadBitIndexReg := 0.U
    payloadByteReg := 0.U
    lipIndexReg := 0.U
    stateReg := Mux(width === 0.U, Finish, LipScan)
  }

  when(stateReg === LipScan) {
    when(lipIndexReg === 256.U) {
      listLevelReg := 4.U
      listScanReg := 0.U
      stateReg := LisScan
    }.elsewhen(lipMaskReg(lipIndexReg)) {
      pixelIndexReg := lipIndexReg(7, 0)
      pixelSourceReg := TopLip
      lipIndexReg := lipIndexReg + 1.U
      stateReg := PixelDecision
    }.otherwise {
      lipIndexReg := lipIndexReg + 1.U
    }
  }

  when(stateReg === PixelDecision) {
    magnitudeReg := magnitudes(pixelIndexReg)
    stateReg := PixelEvaluate
  }
  when(stateReg === PixelEvaluate) {
    val significant = magnitudeReg >= threshold
    appendBit(significant)
    pixelSignificantReg := significant
    stateReg := PixelAfterDecision
  }
  when(stateReg === PixelAfterDecision) {
    when(pixelSignificantReg) {
      stateReg := PixelSign
    }.otherwise {
      returnFromPixel()
    }
  }
  when(stateReg === PixelSign) {
    appendBit(signsReg(pixelIndexReg))
    lspNewMaskReg := lspNewMaskReg.bitSet(pixelIndexReg, true.B)
    lipMaskReg := lipMaskReg.bitSet(pixelIndexReg, false.B)
    when(pixelSourceReg === StackChild) {
      val parent = stackDepthReg - 1.U
      stackCounter(parent) := stackCounter(parent) + 1.U
    }
    returnFromPixel()
  }

  when(stateReg === LisScan) {
    when(listScanReg < listCountReg) {
      val entry = list(listScanReg)
      when(entry.valid && entry.level === listLevelReg) {
        decisionSetReg := entry
        decisionListIndexReg := listScanReg
        decisionSourceReg := TopLis
        scanXReg := entry.startX
        scanYReg := entry.startY
        listScanReg := listScanReg + 1.U
        stateReg := SetScan
      }.otherwise {
        listScanReg := listScanReg + 1.U
      }
    }.elsewhen(listLevelReg =/= 0.U) {
      listLevelReg := listLevelReg - 1.U
      listScanReg := 0.U
    }.otherwise {
      iScanIndexReg := 0.U
      iSignificantReg := false.B
      stateReg := Mux(iActiveReg, IScan, RefineScan)
      refineIndexReg := 0.U
    }
  }

  when(stateReg === SetScan) {
    val sampleIndex = Cat(scanYReg, scanXReg)
    magnitudeReg := magnitudes(sampleIndex)
    stateReg := SetEvaluate
  }
  when(stateReg === SetEvaluate) {
    val significant = magnitudeReg >= threshold
    val lastX = (scanXReg +& 1.U) ===
      (decisionSetReg.startX +& decisionSetReg.lengthX)
    val lastY = (scanYReg +& 1.U) ===
      (decisionSetReg.startY +& decisionSetReg.lengthY)
    when(significant) {
      decisionSignificantReg := true.B
      stateReg := SetEmitDecision
    }.elsewhen(lastX && lastY) {
      decisionSignificantReg := false.B
      stateReg := SetEmitDecision
    }.elsewhen(lastX) {
      scanXReg := decisionSetReg.startX
      scanYReg := scanYReg + 1.U
      stateReg := SetScan
    }.otherwise {
      scanXReg := scanXReg + 1.U
      stateReg := SetScan
    }
  }
  when(stateReg === SetEmitDecision) {
    appendBit(decisionSignificantReg)
    stateReg := SetHandle
  }
  when(stateReg === SetHandle) {
    when(decisionSignificantReg) {
      list(decisionListIndexReg).valid := false.B
      when(decisionSourceReg === StackChild) {
        val parent = stackDepthReg - 1.U
        stackCounter(parent) := stackCounter(parent) + 1.U
      }
      when(decisionSourceReg === TopLis) {
        rootReturnsToIReg := false.B
      }.elsewhen(decisionSourceReg === IChild) {
        rootReturnsToIReg := true.B
      }
      stackSet(stackDepthReg) := decisionSetReg
      stackChild(stackDepthReg) := 0.U
      stackCounter(stackDepthReg) := 0.U
      stackDepthReg := stackDepthReg + 1.U
      stateReg := StackProcess
    }.otherwise {
      returnFromSet()
    }
  }

  when(stateReg === StackProcess) {
    val top = stackDepthReg - 1.U
    val parent = stackSet(top)
    val childNumber = stackChild(top)
    when(childNumber === 4.U) {
      stackDepthReg := stackDepthReg - 1.U
      when(stackDepthReg === 1.U) {
        stateReg := Mux(rootReturnsToIReg, IChildren, LisScan)
      }
    }.otherwise {
      val detailX = parent.lengthX >> 1
      val detailY = parent.lengthY >> 1
      val approxX = parent.lengthX - detailX
      val approxY = parent.lengthY - detailY
      val child = Wire(new SperrSpeck2dSet)
      child.startX := Mux(
        childNumber === 0.U || childNumber === 2.U,
        parent.startX + approxX,
        parent.startX)
      child.startY := Mux(
        childNumber === 0.U || childNumber === 1.U,
        parent.startY + approxY,
        parent.startY)
      child.lengthX := Mux(
        childNumber === 0.U || childNumber === 2.U,
        detailX, approxX)
      child.lengthY := Mux(
        childNumber === 0.U || childNumber === 1.U,
        detailY, approxY)
      child.level := parent.level + 1.U
      child.valid := true.B
      val needDecision = stackCounter(top) =/= 0.U || childNumber =/= 3.U
      stackChild(top) := childNumber + 1.U
      when(child.lengthX === 1.U && child.lengthY === 1.U) {
        val pixel = Cat(child.startY, child.startX)
        pixelIndexReg := pixel
        pixelSourceReg := StackChild
        lipMaskReg := lipMaskReg.bitSet(pixel, true.B)
        when(needDecision) {
          stateReg := PixelDecision
        }.otherwise {
          stateReg := PixelSign
        }
      }.otherwise {
        assert(listCountReg < MaxSets.U,
          "bounded SPECK2D set worklist capacity exceeded")
        list(listCountReg) := child
        decisionSetReg := child
        decisionListIndexReg := listCountReg
        decisionSourceReg := StackChild
        listCountReg := listCountReg + 1.U
        when(needDecision) {
          scanXReg := child.startX
          scanYReg := child.startY
          stateReg := SetScan
        }.otherwise {
          decisionSignificantReg := true.B
          stateReg := SetHandle
        }
      }
    }
  }

  when(stateReg === IScan) {
    when(iScanIndexReg === 256.U) {
      stateReg := IEmitDecision
    }.otherwise {
      val x = iScanIndexReg(3, 0)
      val y = iScanIndexReg(7, 4)
      complementReg := x >= 8.U || y >= 8.U
      magnitudeReg := magnitudes(iScanIndexReg(7, 0))
      stateReg := IEvaluate
    }
  }
  when(stateReg === IEvaluate) {
    when(complementReg && magnitudeReg >= threshold) {
      iSignificantReg := true.B
      stateReg := IEmitDecision
    }.otherwise {
      iScanIndexReg := iScanIndexReg + 1.U
      stateReg := IScan
    }
  }
  when(stateReg === IEmitDecision) {
    appendBit(iSignificantReg)
    when(iSignificantReg) {
      iActiveReg := false.B
      iChildReg := 0.U
      stateReg := IChildren
    }.otherwise {
      refineIndexReg := 0.U
      stateReg := RefineScan
    }
  }

  when(stateReg === IChildren) {
    when(iChildReg === 3.U) {
      refineIndexReg := 0.U
      stateReg := RefineScan
    }.otherwise {
      val child = Wire(new SperrSpeck2dSet)
      child.startX := Mux(iChildReg === 2.U, 0.U, 8.U)
      child.startY := Mux(iChildReg === 1.U, 0.U, 8.U)
      child.lengthX := 8.U
      child.lengthY := 8.U
      child.level := 1.U
      child.valid := true.B
      assert(listCountReg < MaxSets.U,
        "bounded SPECK2D set worklist capacity exceeded")
      list(listCountReg) := child
      decisionSetReg := child
      decisionListIndexReg := listCountReg
      decisionSourceReg := IChild
      listCountReg := listCountReg + 1.U
      iChildReg := iChildReg + 1.U
      scanXReg := child.startX
      scanYReg := child.startY
      stateReg := SetScan
    }
  }

  when(stateReg === RefineScan) {
    when(refineIndexReg === 256.U) {
      lspMaskReg := lspMaskReg | lspNewMaskReg
      lspNewMaskReg := 0.U
      when(planeReg === 0.U) {
        stateReg := Finish
      }.otherwise {
        planeReg := planeReg - 1.U
        lipIndexReg := 0.U
        stateReg := LipScan
      }
    }.elsewhen(lspMaskReg(refineIndexReg)) {
      magnitudeReg := magnitudes(refineIndexReg(7, 0))
      stateReg := RefineEvaluate
    }.otherwise {
      refineIndexReg := refineIndexReg + 1.U
    }
  }
  when(stateReg === RefineEvaluate) {
    appendBit((magnitudeReg & threshold).orR)
    refineIndexReg := refineIndexReg + 1.U
    stateReg := RefineScan
  }

  when(stateReg === Finish) {
    when(payloadBitIndexReg =/= 0.U) {
      payload.write(payloadByteIndexReg, payloadByteReg)
      payloadBytesReg := payloadByteIndexReg + 1.U
    }.otherwise {
      payloadBytesReg := payloadByteIndexReg
    }
    headerIndexReg := 0.U
    stateReg := Header
  }

  when(stateReg === Header && io.out.fire) {
    when(headerIndexReg === 8.U) {
      when(payloadBytesReg === 0.U) {
        stateReg := Load
        maximumReg := 0.U
      }.otherwise {
        outputPayloadIndexReg := 0.U
        stateReg := PayloadIssue
      }
    }.otherwise {
      headerIndexReg := headerIndexReg + 1.U
    }
  }
  when(stateReg === PayloadIssue) {
    stateReg := PayloadWait
  }
  when(stateReg === PayloadWait) {
    outputPayloadByteReg := payloadRead
    stateReg := PayloadOutput
  }
  when(stateReg === PayloadOutput && io.out.fire) {
    when(outputPayloadIndexReg + 1.U === payloadBytesReg) {
      stateReg := Load
      maximumReg := 0.U
      signsReg := 0.U
    }.otherwise {
      outputPayloadIndexReg := outputPayloadIndexReg + 1.U
      stateReg := PayloadIssue
    }
  }
}

object EmitSperrSpeck2dUInt16Encoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrSpeck2dUInt16Encoder16x16,
    Array("--target-dir", "build/sperr_speck2d_uint16_encoder16x16")
  )
}
