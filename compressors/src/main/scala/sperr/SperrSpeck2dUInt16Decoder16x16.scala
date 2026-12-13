/*
 * ReMoZ | sperr | SperrSpeck2dUInt16Decoder16x16
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (SperrQuantizedCoefficient), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Fixed-capacity set descriptor used by the exact 16x16 SPECK inverse. */
private final class SperrSpeck2dDecodeSet extends Bundle {
  val startX = UInt(4.W)
  val startY = UInt(4.W)
  val lengthX = UInt(5.W)
  val lengthY = UInt(5.W)
  val level = UInt(3.W)
  val valid = Bool()
}

/**
  * Reference-faithful inverse of SPERR v0.8.5's 16x16 uint16 SPECK2D stream.
  *
  * The parser consumes the official nine-byte header and retained LSB-first
  * payload.  Its bounded controller mirrors the upstream LIP, level-ordered
  * LIS, Type-I, and refinement passes.  Newly significant coefficients are
  * reconstructed at the same lower midpoint chosen by the official decoder,
  * so this is progressive SPECK reconstruction rather than an identity path
  * for the encoder's input magnitudes.
  *
  * The profile is deliberately fixed to one complete 16x16 tile and uint16
  * coefficients.  Malformed framing, unsupported bit-plane counts, truncated
  * payloads, and non-canonical header lengths are rejected before traversal.
  */
class SperrSpeck2dUInt16Decoder16x16 extends Module {
  private val MaxSets = 96
  private val MaxPayloadBytes = 4096

  private object State extends ChiselEnum {
    val Load, Initialize, LipScan, PixelDecision, PixelAfterDecision,
        PixelSign, LisScan, SetDecision, SetHandle, StackProcess,
        IDecision, IChildren, RefineScan, RefineReadBit, RefineApply,
        InitializeNew, Output = Value
  }
  private object Source extends ChiselEnum {
    val TopLip, TopLis, StackChild, IChild = Value
  }
  import Source._
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SperrQuantizedCoefficient)
    val error = Valid(StreamStatus())
  })

  private val payload = Mem(MaxPayloadBytes, UInt(8.W))
  private val magnitudes = RegInit(VecInit(Seq.fill(256)(0.U(16.W))))
  private val signsReg = RegInit(Fill(256, 1.U(1.W)))
  private val lipMaskReg = RegInit(0.U(256.W))
  private val lspMaskReg = RegInit(0.U(256.W))
  private val lspNewMaskReg = RegInit(0.U(256.W))
  private val list = Reg(Vec(MaxSets, new SperrSpeck2dDecodeSet))
  private val stackSet = Reg(Vec(4, new SperrSpeck2dDecodeSet))
  private val stackChild = Reg(Vec(4, UInt(3.W)))
  private val stackCounter = Reg(Vec(4, UInt(3.W)))

  private val stateReg = RegInit(Load)
  private val inputByteIndexReg = RegInit(0.U(13.W))
  private val numBitplanesReg = RegInit(0.U(5.W))
  private val totalBitsReg = RegInit(0.U(16.W))
  private val headerHighNonzeroReg = RegInit(false.B)
  private val bitCursorReg = RegInit(0.U(16.W))
  private val planeReg = RegInit(0.U(4.W))
  private val lipIndexReg = RegInit(0.U(9.W))
  private val refineIndexReg = RegInit(0.U(9.W))
  private val initializeIndexReg = RegInit(0.U(9.W))
  private val outputIndexReg = RegInit(0.U(8.W))
  private val listCountReg = RegInit(0.U(7.W))
  private val listLevelReg = RegInit(4.U(3.W))
  private val listScanReg = RegInit(0.U(7.W))
  private val stackDepthReg = RegInit(0.U(3.W))
  private val rootReturnsToIReg = RegInit(false.B)
  private val iActiveReg = RegInit(true.B)
  private val iChildReg = RegInit(0.U(2.W))

  private val decisionSetReg = Reg(new SperrSpeck2dDecodeSet)
  private val decisionListIndexReg = Reg(UInt(7.W))
  private val decisionSourceReg = Reg(Source())
  private val decisionSignificantReg = RegInit(false.B)
  private val pixelIndexReg = Reg(UInt(8.W))
  private val pixelSourceReg = Reg(Source())
  private val pixelSignificantReg = RegInit(false.B)
  private val refineBitReg = Reg(Bool())
  private val refineMagnitudeReg = Reg(UInt(16.W))

  private val threshold = (1.U(16.W) << planeReg)(15, 0)
  private val payloadByte = payload(bitCursorReg(14, 3))
  private val currentBit = (payloadByte >> bitCursorReg(2, 0))(0)

  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.magnitude := magnitudes(outputIndexReg)
  io.out.bits.nonnegative := signsReg(outputIndexReg)
  io.out.bits.exceptionFlags := 0.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 255.U
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  private def abort(status: StreamStatus.Type): Unit = {
    io.error.valid := true.B
    io.error.bits := status
    inputByteIndexReg := 0.U
    stateReg := Load
  }

  private def consumeBit(): Bool = {
    assert(bitCursorReg < totalBitsReg,
      "SPECK2D decoder consumed beyond the declared useful bit count")
    bitCursorReg := bitCursorReg + 1.U
    currentBit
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
    val markerValid = io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart === (inputByteIndexReg === 0.U)
    val payloadIndex = inputByteIndexReg - 9.U
    when(!markerValid || inputByteIndexReg >= (MaxPayloadBytes + 9).U) {
      abort(Mux(inputByteIndexReg >= (MaxPayloadBytes + 9).U,
        StreamStatus.UnsupportedConfig, StreamStatus.ProtocolViolation))
    }.otherwise {
      when(inputByteIndexReg === 0.U) {
        numBitplanesReg := io.in.bits.data
        totalBitsReg := 0.U
        headerHighNonzeroReg := false.B
      }.elsewhen(inputByteIndexReg === 1.U) {
        totalBitsReg := io.in.bits.data
      }.elsewhen(inputByteIndexReg === 2.U) {
        totalBitsReg := totalBitsReg | (io.in.bits.data.asUInt << 8)
      }.elsewhen(inputByteIndexReg <= 8.U) {
        headerHighNonzeroReg := headerHighNonzeroReg || io.in.bits.data.orR
      }.otherwise {
        payload(payloadIndex) := io.in.bits.data
      }

      when(io.in.bits.frameEnd) {
        val completedHigh = headerHighNonzeroReg ||
          (inputByteIndexReg >= 3.U && inputByteIndexReg <= 8.U &&
            io.in.bits.data.orR)
        val payloadBytes = (totalBitsReg + 7.U) >> 3
        val lengthValid = inputByteIndexReg >= 8.U &&
          inputByteIndexReg + 1.U === payloadBytes + 9.U
        val planeValid = numBitplanesReg <= 16.U && !completedHigh &&
          ((numBitplanesReg === 0.U) === (totalBitsReg === 0.U))
        when(!lengthValid || !planeValid) {
          abort(Mux(!planeValid,
            StreamStatus.UnsupportedConfig, StreamStatus.ProtocolViolation))
        }.otherwise {
          inputByteIndexReg := 0.U
          stateReg := Initialize
        }
      }.otherwise {
        inputByteIndexReg := inputByteIndexReg + 1.U
      }
    }
  }

  when(stateReg === Initialize) {
    magnitudes.foreach(_ := 0.U)
    signsReg := Fill(256, 1.U(1.W))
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
    bitCursorReg := 0.U
    planeReg := Mux(numBitplanesReg === 0.U, 0.U,
      numBitplanesReg - 1.U)
    lipIndexReg := 0.U
    outputIndexReg := 0.U
    stateReg := Mux(numBitplanesReg === 0.U, Output, LipScan)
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
    pixelSignificantReg := consumeBit()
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
    signsReg := signsReg.bitSet(pixelIndexReg, consumeBit())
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
        listScanReg := listScanReg + 1.U
        decisionSignificantReg := consumeBit()
        stateReg := SetHandle
      }.otherwise {
        listScanReg := listScanReg + 1.U
      }
    }.elsewhen(listLevelReg =/= 0.U) {
      listLevelReg := listLevelReg - 1.U
      listScanReg := 0.U
    }.otherwise {
      stateReg := Mux(iActiveReg, IDecision, RefineScan)
      refineIndexReg := 0.U
    }
  }

  when(stateReg === SetDecision) {
    decisionSignificantReg := consumeBit()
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
      val child = Wire(new SperrSpeck2dDecodeSet)
      child.startX := Mux(childNumber === 0.U || childNumber === 2.U,
        parent.startX + approxX, parent.startX)
      child.startY := Mux(childNumber === 0.U || childNumber === 1.U,
        parent.startY + approxY, parent.startY)
      child.lengthX := Mux(childNumber === 0.U || childNumber === 2.U,
        detailX, approxX)
      child.lengthY := Mux(childNumber === 0.U || childNumber === 1.U,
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
          pixelSignificantReg := true.B
          stateReg := PixelSign
        }
      }.otherwise {
        assert(listCountReg < MaxSets.U,
          "bounded SPECK2D decode worklist capacity exceeded")
        list(listCountReg) := child
        decisionSetReg := child
        decisionListIndexReg := listCountReg
        decisionSourceReg := StackChild
        listCountReg := listCountReg + 1.U
        when(needDecision) {
          stateReg := SetDecision
        }.otherwise {
          decisionSignificantReg := true.B
          stateReg := SetHandle
        }
      }
    }
  }

  when(stateReg === IDecision) {
    when(consumeBit()) {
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
      val child = Wire(new SperrSpeck2dDecodeSet)
      child.startX := Mux(iChildReg === 2.U, 0.U, 8.U)
      child.startY := Mux(iChildReg === 1.U, 0.U, 8.U)
      child.lengthX := 8.U
      child.lengthY := 8.U
      child.level := 1.U
      child.valid := true.B
      assert(listCountReg < MaxSets.U,
        "bounded SPECK2D decode worklist capacity exceeded")
      list(listCountReg) := child
      decisionSetReg := child
      decisionListIndexReg := listCountReg
      decisionSourceReg := IChild
      listCountReg := listCountReg + 1.U
      iChildReg := iChildReg + 1.U
      stateReg := SetDecision
    }
  }

  when(stateReg === RefineScan) {
    when(refineIndexReg === 256.U) {
      initializeIndexReg := 0.U
      stateReg := InitializeNew
    }.elsewhen(lspMaskReg(refineIndexReg)) {
      refineMagnitudeReg := magnitudes(refineIndexReg)
      stateReg := RefineReadBit
    }.otherwise {
      refineIndexReg := refineIndexReg + 1.U
    }
  }
  when(stateReg === RefineReadBit) {
    refineBitReg := consumeBit()
    stateReg := RefineApply
  }
  when(stateReg === RefineApply) {
    val half = threshold >> 1
    when(threshold >= 2.U) {
      magnitudes(refineIndexReg) := Mux(refineBitReg,
        refineMagnitudeReg + half, refineMagnitudeReg - half)
    }.otherwise {
      when(refineBitReg) {
        magnitudes(refineIndexReg) := refineMagnitudeReg + 1.U
      }
    }
    refineIndexReg := refineIndexReg + 1.U
    stateReg := RefineScan
  }

  when(stateReg === InitializeNew) {
    when(initializeIndexReg === 256.U) {
      lspMaskReg := lspMaskReg | lspNewMaskReg
      lspNewMaskReg := 0.U
      when(planeReg === 0.U) {
        assert(bitCursorReg === totalBitsReg,
          "complete SPECK2D stream must consume its declared useful bits")
        outputIndexReg := 0.U
        stateReg := Output
      }.otherwise {
        planeReg := planeReg - 1.U
        lipIndexReg := 0.U
        stateReg := LipScan
      }
    }.otherwise {
      when(lspNewMaskReg(initializeIndexReg)) {
        val init = (threshold << 1) - (threshold >> 1) - 1.U
        magnitudes(initializeIndexReg) := init
      }
      initializeIndexReg := initializeIndexReg + 1.U
    }
  }

  when(stateReg === Output && io.out.fire) {
    when(outputIndexReg === 255.U) {
      outputIndexReg := 0.U
      totalBitsReg := 0.U
      stateReg := Load
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }
}

object EmitSperrSpeck2dUInt16Decoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrSpeck2dUInt16Decoder16x16,
    Array("--target-dir", "build/sperr_speck2d_uint16_decoder16x16")
  )
}
