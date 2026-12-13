/*
 * ReMoZ | sperr | SperrSpeck1dUInt8Decoder256
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (SperrQuantizedCoefficient), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

private final class SperrSpeck1dDecodeSet extends Bundle {
  val start = UInt(8.W)
  val length = UInt(9.W)
  val level = UInt(4.W)
  val valid = Bool()
}

/**
  * Exact inverse for SPERR v0.8.5's 256-position uint8 SPECK1D stream.
  *
  * The decoder mirrors the official two-child significance inference and
  * lower-midpoint progressive reconstruction.  It accepts one complete
  * canonical nine-byte-header plus LSB-first payload frame and emits all 256
  * reconstructed sign/magnitude positions, including zeros used by the
  * outlier-correction field.
  */
class SperrSpeck1dUInt8Decoder256 extends Module {
  private val MaxSets = 256
  private val MaxPayloadBytes = 1024

  private object State extends ChiselEnum {
    val Load, ClearMagnitudes, Initialize, LipScan,
        PixelDecision, PixelAfterDecision,
        PixelSign, LisScan, SetDecision, SetHandle, StackProcess,
        RefineScan, RefineReadWait, RefineUpdate, InitializeNew,
        OutputRead, OutputWait, Output = Value
  }
  private object Source extends ChiselEnum {
    val TopLip, TopLis, StackChild = Value
  }
  import Source._
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SperrQuantizedCoefficient)
    val error = Valid(StreamStatus())
  })

  private val payload = Mem(MaxPayloadBytes, UInt(8.W))
  private val magnitudeMemory = Module(new ExplicitBlockRam1R1W(256, 8))
  private val signsReg = RegInit(Fill(256, 1.U(1.W)))
  private val lipMaskReg = RegInit(0.U(256.W))
  private val lspMaskReg = RegInit(0.U(256.W))
  private val lspNewMaskReg = RegInit(0.U(256.W))
  private val list = Reg(Vec(MaxSets, new SperrSpeck1dDecodeSet))
  private val stackSet = Reg(Vec(8, new SperrSpeck1dDecodeSet))
  private val stackChild = Reg(Vec(8, UInt(2.W)))
  private val stackCounter = Reg(Vec(8, UInt(2.W)))

  private val stateReg = RegInit(Load)
  private val inputByteIndexReg = RegInit(0.U(11.W))
  private val numBitplanesReg = RegInit(0.U(4.W))
  private val totalBitsReg = RegInit(0.U(13.W))
  private val headerHighNonzeroReg = RegInit(false.B)
  private val bitCursorReg = RegInit(0.U(13.W))
  private val planeReg = RegInit(0.U(3.W))
  private val lipIndexReg = RegInit(0.U(9.W))
  private val refineIndexReg = RegInit(0.U(9.W))
  private val initializeIndexReg = RegInit(0.U(9.W))
  private val outputIndexReg = RegInit(0.U(8.W))
  private val clearIndexReg = RegInit(0.U(8.W))
  private val magnitudeReadReg = RegInit(0.U(8.W))
  private val listCountReg = RegInit(0.U(9.W))
  private val listLevelReg = RegInit(8.U(4.W))
  private val listScanReg = RegInit(0.U(9.W))
  private val stackDepthReg = RegInit(0.U(4.W))

  private val decisionSetReg = Reg(new SperrSpeck1dDecodeSet)
  private val decisionListIndexReg = Reg(UInt(8.W))
  private val decisionSourceReg = Reg(Source())
  private val decisionSignificantReg = RegInit(false.B)
  private val pixelIndexReg = Reg(UInt(8.W))
  private val pixelSourceReg = Reg(Source())
  private val pixelSignificantReg = RegInit(false.B)

  private val threshold = (1.U(8.W) << planeReg)(7, 0)
  private val payloadByte = payload(bitCursorReg(12, 3))
  private val currentBit = (payloadByte >> bitCursorReg(2, 0))(0)

  magnitudeMemory.io.clock := clock
  magnitudeMemory.io.readEnable := false.B
  magnitudeMemory.io.readAddress := 0.U
  magnitudeMemory.io.writeEnable := false.B
  magnitudeMemory.io.writeAddress := 0.U
  magnitudeMemory.io.writeData := 0.U

  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Output
  io.out.bits.magnitude := magnitudeReadReg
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
    totalBitsReg := 0.U
    headerHighNonzeroReg := false.B
    stateReg := Load
  }

  private def consumeBit(): Bool = {
    assert(bitCursorReg < totalBitsReg,
      "SPECK1D decoder consumed beyond the declared useful bit count")
    bitCursorReg := bitCursorReg + 1.U
    currentBit
  }

  private def returnFromPixel(): Unit = {
    switch(pixelSourceReg) {
      is(TopLip) { stateReg := LipScan }
      is(StackChild) { stateReg := StackProcess }
      is(TopLis) { stateReg := LisScan }
    }
  }
  private def returnFromSet(): Unit = {
    switch(decisionSourceReg) {
      is(TopLis) { stateReg := LisScan }
      is(StackChild) { stateReg := StackProcess }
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
        val planeValid = numBitplanesReg <= 8.U && !completedHigh &&
          ((numBitplanesReg === 0.U) === (totalBitsReg === 0.U))
        when(!lengthValid || !planeValid) {
          abort(Mux(!planeValid,
            StreamStatus.UnsupportedConfig, StreamStatus.ProtocolViolation))
        }.otherwise {
          inputByteIndexReg := 0.U
          clearIndexReg := 0.U
          stateReg := ClearMagnitudes
        }
      }.otherwise {
        inputByteIndexReg := inputByteIndexReg + 1.U
      }
    }
  }

  when(stateReg === ClearMagnitudes) {
    magnitudeMemory.io.writeEnable := true.B
    magnitudeMemory.io.writeAddress := clearIndexReg
    magnitudeMemory.io.writeData := 0.U
    when(clearIndexReg === 255.U) {
      clearIndexReg := 0.U
      stateReg := Initialize
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  when(stateReg === Initialize) {
    signsReg := Fill(256, 1.U(1.W))
    lipMaskReg := 0.U
    lspMaskReg := 0.U
    lspNewMaskReg := 0.U
    list(0).start := 0.U
    list(0).length := 128.U
    list(0).level := 1.U
    list(0).valid := true.B
    list(1).start := 128.U
    list(1).length := 128.U
    list(1).level := 1.U
    list(1).valid := true.B
    listCountReg := 2.U
    stackDepthReg := 0.U
    bitCursorReg := 0.U
    planeReg := Mux(numBitplanesReg === 0.U, 0.U,
      numBitplanesReg - 1.U)
    lipIndexReg := 0.U
    outputIndexReg := 0.U
    stateReg := Mux(numBitplanesReg === 0.U, OutputRead, LipScan)
  }

  when(stateReg === LipScan) {
    when(lipIndexReg === 256.U) {
      listLevelReg := 8.U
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
    when(pixelSignificantReg) { stateReg := PixelSign }
      .otherwise { returnFromPixel() }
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
        decisionListIndexReg := listScanReg(7, 0)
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
      refineIndexReg := 0.U
      stateReg := RefineScan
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
    when(childNumber === 2.U) {
      stackDepthReg := stackDepthReg - 1.U
      when(stackDepthReg === 1.U) { stateReg := LisScan }
    }.otherwise {
      val rightLength = parent.length >> 1
      val leftLength = parent.length - rightLength
      val child = Wire(new SperrSpeck1dDecodeSet)
      child.start := Mux(childNumber === 0.U,
        parent.start, parent.start + leftLength)
      child.length := Mux(childNumber === 0.U, leftLength, rightLength)
      child.level := parent.level + 1.U
      child.valid := true.B
      val readDecision = childNumber === 0.U || stackCounter(top) =/= 0.U
      stackChild(top) := childNumber + 1.U
      when(child.length === 1.U) {
        pixelIndexReg := child.start
        pixelSourceReg := StackChild
        lipMaskReg := lipMaskReg.bitSet(child.start, true.B)
        when(readDecision) {
          stateReg := PixelDecision
        }.otherwise {
          pixelSignificantReg := true.B
          stateReg := PixelSign
        }
      }.otherwise {
        assert(listCountReg < MaxSets.U,
          "bounded SPECK1D decode worklist capacity exceeded")
        list(listCountReg) := child
        decisionSetReg := child
        decisionListIndexReg := listCountReg(7, 0)
        decisionSourceReg := StackChild
        listCountReg := listCountReg + 1.U
        when(readDecision) {
          stateReg := SetDecision
        }.otherwise {
          decisionSignificantReg := true.B
          stateReg := SetHandle
        }
      }
    }
  }

  when(stateReg === RefineScan) {
    when(refineIndexReg === 256.U) {
      initializeIndexReg := 0.U
      stateReg := InitializeNew
    }.elsewhen(lspMaskReg(refineIndexReg)) {
      magnitudeMemory.io.readEnable := true.B
      magnitudeMemory.io.readAddress := refineIndexReg(7, 0)
      stateReg := RefineReadWait
    }.otherwise {
      refineIndexReg := refineIndexReg + 1.U
    }
  }
  when(stateReg === RefineReadWait) {
    magnitudeReadReg := magnitudeMemory.io.readData
    stateReg := RefineUpdate
  }
  when(stateReg === RefineUpdate) {
    val half = threshold >> 1
    when(threshold >= 2.U) {
      val upper = consumeBit()
      magnitudeMemory.io.writeEnable := true.B
      magnitudeMemory.io.writeAddress := refineIndexReg(7, 0)
      magnitudeMemory.io.writeData := Mux(
        upper, magnitudeReadReg + half, magnitudeReadReg - half)
    }.otherwise {
      val upper = consumeBit()
      when(upper) {
        magnitudeMemory.io.writeEnable := true.B
        magnitudeMemory.io.writeAddress := refineIndexReg(7, 0)
        magnitudeMemory.io.writeData := magnitudeReadReg + 1.U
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
          "complete SPECK1D stream must consume its declared useful bits")
        outputIndexReg := 0.U
        stateReg := OutputRead
      }.otherwise {
        planeReg := planeReg - 1.U
        lipIndexReg := 0.U
        stateReg := LipScan
      }
    }.otherwise {
      when(lspNewMaskReg(initializeIndexReg)) {
        val init = (threshold << 1) - (threshold >> 1) - 1.U
        magnitudeMemory.io.writeEnable := true.B
        magnitudeMemory.io.writeAddress := initializeIndexReg(7, 0)
        magnitudeMemory.io.writeData := init
      }
      initializeIndexReg := initializeIndexReg + 1.U
    }
  }

  when(stateReg === OutputRead) {
    magnitudeMemory.io.readEnable := true.B
    magnitudeMemory.io.readAddress := outputIndexReg
    stateReg := OutputWait
  }
  when(stateReg === OutputWait) {
    magnitudeReadReg := magnitudeMemory.io.readData
    stateReg := Output
  }
  when(stateReg === Output && io.out.fire) {
    when(outputIndexReg === 255.U) {
      outputIndexReg := 0.U
      totalBitsReg := 0.U
      headerHighNonzeroReg := false.B
      stateReg := Load
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
      stateReg := OutputRead
    }
  }
}

object EmitSperrSpeck1dUInt8Decoder256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrSpeck1dUInt8Decoder256,
    Array("--target-dir", "build/sperr_speck1d_uint8_decoder256"))
}
