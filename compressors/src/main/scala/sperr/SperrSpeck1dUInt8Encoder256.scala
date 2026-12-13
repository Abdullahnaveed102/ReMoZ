/*
 * ReMoZ | sperr | SperrSpeck1dUInt8Encoder256
 *
 * - Input: in (SperrQuantizedCoefficient).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.protocol.{ByteBeat, StreamStatus}

private final class SperrSpeck1dSet extends Bundle {
  val start = UInt(8.W)
  val length = UInt(9.W)
  val level = UInt(4.W)
  val valid = Bool()
}

/**
  * Exact SPERR v0.8.5 SPECK1D uint8 encoder for a 256-position outlier field.
  *
  * The controller preserves upstream's two-way partition order and its useful
  * first-significant-position inference: when a parent scan identifies which
  * half is significant, the known child decision is reused exactly, while a
  * second child is implicit when the first child is insignificant.  LIP/LIS
  * sorting and refinement bits are written LSB-first behind the official
  * nine-byte integer-SPECK header.
  */
class SperrSpeck1dUInt8Encoder256 extends Module {
  private val MaxSets = 256
  private val MaxPayloadBytes = 1024
  private val Dunno = 0.U(2.W)
  private val Sig = 1.U(2.W)
  private val Insig = 2.U(2.W)

  private object State extends ChiselEnum {
    val Load, Initialize, LipScan, PixelReadIssue, PixelDecision,
        PixelAfterDecision, PixelSign, LisScan, SetReadIssue, SetScan,
        SetEmitDecision, SetHandle, StackProcess, RefineReadIssue,
        RefineScan, Finish, Header, PayloadIssue,
        PayloadWait, PayloadOutput = Value
  }
  private object Source extends ChiselEnum {
    val TopLip, TopLis, StackChild = Value
  }
  import Source._
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SperrQuantizedCoefficient))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  // One synchronous read port replaces three dynamic 256-way register muxes.
  // Explicit issue states preserve the exact SPECK traversal while making the
  // bounded sample store reusable in timing-constrained compositions.
  private val magnitudes = SyncReadMem(256, UInt(8.W))
  private val signsReg = RegInit(0.U(256.W))
  private val lipMaskReg = RegInit(0.U(256.W))
  private val lspMaskReg = RegInit(0.U(256.W))
  private val lspNewMaskReg = RegInit(0.U(256.W))
  private val list = Reg(Vec(MaxSets, new SperrSpeck1dSet))
  private val stackSet = Reg(Vec(8, new SperrSpeck1dSet))
  private val stackChild = Reg(Vec(8, UInt(2.W)))
  private val stackCounter = Reg(Vec(8, UInt(2.W)))
  private val stackHint0 = Reg(Vec(8, UInt(2.W)))
  private val stackHint1 = Reg(Vec(8, UInt(2.W)))
  private val payload = SyncReadMem(MaxPayloadBytes, UInt(8.W))

  private val stateReg = RegInit(Load)
  private val loadIndexReg = RegInit(0.U(8.W))
  private val maximumReg = RegInit(0.U(8.W))
  private val numBitplanesReg = RegInit(0.U(4.W))
  private val planeReg = RegInit(0.U(3.W))
  private val lipIndexReg = RegInit(0.U(9.W))
  private val refineIndexReg = RegInit(0.U(9.W))
  private val listCountReg = RegInit(0.U(9.W))
  private val listLevelReg = RegInit(8.U(4.W))
  private val listScanReg = RegInit(0.U(9.W))
  private val stackDepthReg = RegInit(0.U(4.W))

  private val decisionSetReg = Reg(new SperrSpeck1dSet)
  private val decisionListIndexReg = Reg(UInt(8.W))
  private val decisionSourceReg = Reg(Source())
  private val decisionSignificantReg = RegInit(false.B)
  private val decisionKnownLocationReg = RegInit(false.B)
  private val decisionFirstInLeftReg = RegInit(false.B)
  private val scanIndexReg = Reg(UInt(9.W))
  private val pixelIndexReg = Reg(UInt(8.W))
  private val pixelSourceReg = Reg(Source())
  private val pixelSignificantReg = RegInit(false.B)

  private val totalBitsReg = RegInit(0.U(13.W))
  private val payloadByteIndexReg = RegInit(0.U(11.W))
  private val payloadBitIndexReg = RegInit(0.U(3.W))
  private val payloadByteReg = RegInit(0.U(8.W))
  private val payloadBytesReg = RegInit(0.U(11.W))
  private val headerIndexReg = RegInit(0.U(4.W))
  private val outputPayloadIndexReg = RegInit(0.U(11.W))
  private val outputPayloadByteReg = Reg(UInt(8.W))

  private val threshold = (1.U(8.W) << planeReg)(7, 0)
  private val payloadRead = payload.read(
    outputPayloadIndexReg, stateReg === PayloadIssue)
  private val magnitudeReadRequested =
    stateReg === PixelReadIssue || stateReg === SetReadIssue ||
      (stateReg === RefineReadIssue && refineIndexReg =/= 256.U &&
        lspMaskReg(refineIndexReg))
  private val magnitudeReadAddress = MuxCase(0.U(8.W), Seq(
    (stateReg === PixelReadIssue) -> pixelIndexReg,
    (stateReg === SetReadIssue) -> scanIndexReg(7, 0),
    (stateReg === RefineReadIssue) -> refineIndexReg(7, 0)))
  private val magnitudeRead = magnitudes.read(
    magnitudeReadAddress, magnitudeReadRequested)

  io.in.ready := stateReg === Load
  io.out.valid := stateReg === Header || stateReg === PayloadOutput
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === Header && headerIndexReg === 0.U
  io.out.bits.frameEnd :=
    (stateReg === Header && headerIndexReg === 8.U && payloadBytesReg === 0.U) ||
      (stateReg === PayloadOutput &&
        outputPayloadIndexReg + 1.U === payloadBytesReg)
  private val usefulShift = (headerIndexReg - 1.U) << 3
  private val headerByte = Mux(headerIndexReg === 0.U, numBitplanesReg,
    (totalBitsReg >> usefulShift)(7, 0))
  io.out.bits.data := Mux(stateReg === Header,
    headerByte, outputPayloadByteReg)
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  private def appendBit(value: Bool): Unit = {
    val updated = payloadByteReg | (value.asUInt << payloadBitIndexReg)
    assert(totalBitsReg < (MaxPayloadBytes * 8).U,
      "bounded SPECK1D payload capacity exceeded")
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
    val shapeValid = io.in.bits.frameStart === (loadIndexReg === 0.U) &&
      io.in.bits.frameEnd === (loadIndexReg === 255.U)
    val valueValid = io.in.bits.magnitude <= 255.U
    val canonicalZero = io.in.bits.magnitude.orR || io.in.bits.nonnegative
    when(!shapeValid || !valueValid || !canonicalZero) {
      io.error.valid := true.B
      io.error.bits := Mux(!valueValid,
        StreamStatus.UnsupportedConfig, StreamStatus.ProtocolViolation)
      loadIndexReg := 0.U
      maximumReg := 0.U
    }.otherwise {
      magnitudes.write(loadIndexReg, io.in.bits.magnitude(7, 0))
      signsReg := signsReg.bitSet(loadIndexReg, io.in.bits.nonnegative)
      when(io.in.bits.magnitude > maximumReg) {
        maximumReg := io.in.bits.magnitude(7, 0)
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
    val width = Mux(maximumReg === 0.U, 0.U, 8.U - leadingZeros)
    numBitplanesReg := width
    planeReg := Mux(width === 0.U, 0.U, width - 1.U)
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
    totalBitsReg := 0.U
    payloadByteIndexReg := 0.U
    payloadBitIndexReg := 0.U
    payloadByteReg := 0.U
    lipIndexReg := 0.U
    stateReg := Mux(width === 0.U, Finish, LipScan)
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
      stateReg := PixelReadIssue
    }.otherwise {
      lipIndexReg := lipIndexReg + 1.U
    }
  }

  when(stateReg === PixelReadIssue) {
    stateReg := PixelDecision
  }
  when(stateReg === PixelDecision) {
    val significant = magnitudeRead >= threshold
    appendBit(significant)
    pixelSignificantReg := significant
    stateReg := PixelAfterDecision
  }
  when(stateReg === PixelAfterDecision) {
    when(pixelSignificantReg) { stateReg := PixelSign }
      .otherwise { returnFromPixel() }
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
        decisionListIndexReg := listScanReg(7, 0)
        decisionSourceReg := TopLis
        scanIndexReg := entry.start
        listScanReg := listScanReg + 1.U
        stateReg := SetReadIssue
      }.otherwise {
        listScanReg := listScanReg + 1.U
      }
    }.elsewhen(listLevelReg =/= 0.U) {
      listLevelReg := listLevelReg - 1.U
      listScanReg := 0.U
    }.otherwise {
      refineIndexReg := 0.U
      stateReg := RefineReadIssue
    }
  }

  when(stateReg === SetReadIssue) {
    stateReg := SetScan
  }
  when(stateReg === SetScan) {
    val end = decisionSetReg.start +& decisionSetReg.length
    val significant = magnitudeRead >= threshold
    when(significant) {
      val leftLength = decisionSetReg.length - (decisionSetReg.length >> 1)
      decisionSignificantReg := true.B
      decisionKnownLocationReg := true.B
      decisionFirstInLeftReg :=
        (scanIndexReg - decisionSetReg.start) < leftLength
      stateReg := SetEmitDecision
    }.elsewhen(scanIndexReg + 1.U === end) {
      decisionSignificantReg := false.B
      decisionKnownLocationReg := false.B
      stateReg := SetEmitDecision
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := SetReadIssue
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
      stackSet(stackDepthReg) := decisionSetReg
      stackChild(stackDepthReg) := 0.U
      stackCounter(stackDepthReg) := 0.U
      stackHint0(stackDepthReg) := Mux(decisionKnownLocationReg,
        Mux(decisionFirstInLeftReg, Sig, Insig), Dunno)
      stackHint1(stackDepthReg) := Mux(decisionKnownLocationReg,
        Mux(decisionFirstInLeftReg, Dunno, Sig), Dunno)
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
      val child = Wire(new SperrSpeck1dSet)
      child.start := Mux(childNumber === 0.U,
        parent.start, parent.start + leftLength)
      child.length := Mux(childNumber === 0.U, leftLength, rightLength)
      child.level := parent.level + 1.U
      child.valid := true.B
      val outputDecision = childNumber === 0.U || stackCounter(top) =/= 0.U
      val hint = Mux(childNumber === 0.U, stackHint0(top), stackHint1(top))
      stackChild(top) := childNumber + 1.U

      when(hint === Insig) {
        // Upstream inserts every child into LIP/LIS before applying the known
        // insignificant hint. The child must survive for lower bitplanes.
        when(child.length === 1.U) {
          lipMaskReg := lipMaskReg.bitSet(child.start, true.B)
        }.otherwise {
          assert(listCountReg < MaxSets.U,
            "bounded SPECK1D set worklist capacity exceeded")
          list(listCountReg) := child
          listCountReg := listCountReg + 1.U
        }
        when(outputDecision) { appendBit(false.B) }
      }.elsewhen(child.length === 1.U) {
        pixelIndexReg := child.start
        pixelSourceReg := StackChild
        lipMaskReg := lipMaskReg.bitSet(child.start, true.B)
        when(!outputDecision) {
          stateReg := PixelSign
        }.elsewhen(hint === Sig) {
          appendBit(true.B)
          stateReg := PixelSign
        }.otherwise {
          stateReg := PixelReadIssue
        }
      }.otherwise {
        assert(listCountReg < MaxSets.U,
          "bounded SPECK1D set worklist capacity exceeded")
        list(listCountReg) := child
        decisionSetReg := child
        decisionListIndexReg := listCountReg(7, 0)
        decisionSourceReg := StackChild
        listCountReg := listCountReg + 1.U
        decisionKnownLocationReg := false.B
        when(!outputDecision) {
          decisionSignificantReg := true.B
          stateReg := SetHandle
        }.elsewhen(hint === Sig) {
          appendBit(true.B)
          decisionSignificantReg := true.B
          stateReg := SetHandle
        }.otherwise {
          scanIndexReg := child.start
          stateReg := SetReadIssue
        }
      }
    }
  }

  when(stateReg === RefineReadIssue) {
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
      stateReg := RefineScan
    }.otherwise {
      refineIndexReg := refineIndexReg + 1.U
    }
  }
  when(stateReg === RefineScan) {
    appendBit((magnitudeRead & threshold).orR)
    refineIndexReg := refineIndexReg + 1.U
    stateReg := RefineReadIssue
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
  when(stateReg === PayloadIssue) { stateReg := PayloadWait }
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

object EmitSperrSpeck1dUInt8Encoder256 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrSpeck1dUInt8Encoder256,
    Array("--target-dir", "build/sperr_speck1d_uint8_encoder256"))
}
