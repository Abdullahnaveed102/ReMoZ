/*
 * ReMoZ | zfp | ZfpEmbeddedRecordParser
 *
 * - Inputs: cfg (ZfpInt32EmbeddedStreamConfig), response (LsbBitReadResponse), abort
 *   (Bool).
 * - Outputs: request (LsbBitReadRequest), out (ZfpInt32EmbeddedBlock), error
 *   (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reservoir-independent parser for consecutive zfp embedded records.
  *
  * Record lengths are implicit in the embedded active-lane grammar. This
  * module issues bounded LSB-first read requests, reconstructs the exact
  * payload record, and derives block tags from the configured source count.
  * Keeping physical word storage outside lets the same parser begin at bit 96
  * of a complete file or bit zero of a body-only test stream.
  */
class ZfpEmbeddedRecordParser extends Module {
  import ZfpInt32EmbeddedFormat._
  import ZfpInt32FileFormat.MaxHardwareItems

  private object State extends ChiselEnum {
    val Idle,
        PrefixRequest, PrefixWait,
        DirectRequest, DirectWait,
        GroupRequest, GroupWait,
        ScanRequest, ScanWait,
        Commit, Output,
        FinishRequest, FinishWait = Value
  }

  val io = IO(new Bundle {
    val cfg      = Flipped(Decoupled(new ZfpInt32EmbeddedStreamConfig))
    val request  = Decoupled(new LsbBitReadRequest(64))
    val response = Flipped(Decoupled(new LsbBitReadResponse(64)))
    val out      = Decoupled(new ZfpInt32EmbeddedBlock)
    val abort    = Input(Bool())
    val error    = Valid(StreamStatus())
  })

  private val stateReg = RegInit(State.Idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val remainingItemsReg = RegInit(0.U(64.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val precisionCodeReg = RegInit(0.U(5.W))
  val planeIndexReg = RegInit(0.U(5.W))
  val activeCountReg = RegInit(0.U(3.W))
  val payloadReg = RegInit(0.U(MaxPayloadBits.W))
  val payloadBitCountReg = RegInit(0.U(PayloadBitCountBits.W))
  val outReg = Reg(new ZfpInt32EmbeddedBlock)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val currentItemCount = Mux(
    remainingItemsReg >= 4.U,
    4.U(32.W),
    remainingItemsReg(31, 0)
  )
  val currentLastBlock = remainingItemsReg <= 4.U
  val finalPlane = planeIndexReg === precisionCodeReg
  val responseExtended = Cat(
    0.U((MaxPayloadBits - 64).W),
    io.response.bits.data
  )
  val completedPayload =
    payloadReg | (responseExtended << payloadBitCountReg)
  val completedPayloadCount =
    payloadBitCountReg + io.response.bits.bitCount

  io.cfg.ready := !configuredReg && stateReg === State.Idle && !outValidReg
  io.request.valid := false.B
  io.request.bits.bitCount := 0.U
  io.request.bits.finishFrame := false.B
  io.response.ready := false.B
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.sourceItemCount === 0.U ||
        io.cfg.bits.sourceItemCount > MaxHardwareItems.U) {
      configuredReg := false.B
      errorValidReg := true.B
      stateReg := State.Idle
    }.otherwise {
      configuredReg := true.B
      frameIdReg := io.cfg.bits.frameId
      remainingItemsReg := io.cfg.bits.sourceItemCount
      blockIndexReg := 0.U
      precisionCodeReg := 0.U
      planeIndexReg := 0.U
      activeCountReg := 0.U
      payloadReg := 0.U
      payloadBitCountReg := 0.U
      outValidReg := false.B
      stateReg := State.PrefixRequest
    }
  }

  when(stateReg === State.PrefixRequest) {
    io.request.valid := true.B
    io.request.bits.bitCount := 5.U
    when(io.request.fire) {
      stateReg := State.PrefixWait
    }
  }

  when(stateReg === State.PrefixWait) {
    io.response.ready := true.B
    when(io.response.fire) {
      assert(io.response.bits.bitCount === 5.U &&
        !io.response.bits.frameEnd,
        "ZfpEmbeddedRecordParser: invalid precision response")
      precisionCodeReg := io.response.bits.data(4, 0)
      planeIndexReg := 0.U
      activeCountReg := 0.U
      payloadReg := 0.U
      payloadBitCountReg := 0.U
      stateReg := State.DirectRequest
    }
  }

  when(stateReg === State.DirectRequest) {
    when(activeCountReg === 0.U) {
      stateReg := State.GroupRequest
    }.otherwise {
      io.request.valid := true.B
      io.request.bits.bitCount := activeCountReg
      when(io.request.fire) {
        stateReg := State.DirectWait
      }
    }
  }

  when(stateReg === State.DirectWait) {
    io.response.ready := true.B
    when(io.response.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedRecordParser: payload exceeded 131 bits")
      payloadReg := completedPayload
      payloadBitCountReg := completedPayloadCount
      stateReg := Mux(
        activeCountReg === 4.U,
        State.Commit,
        State.GroupRequest
      )
    }
  }

  when(stateReg === State.GroupRequest) {
    io.request.valid := true.B
    io.request.bits.bitCount := 1.U
    when(io.request.fire) {
      stateReg := State.GroupWait
    }
  }

  when(stateReg === State.GroupWait) {
    io.response.ready := true.B
    when(io.response.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedRecordParser: payload exceeded 131 bits")
      payloadReg := completedPayload
      payloadBitCountReg := completedPayloadCount
      when(!io.response.bits.data(0)) {
        stateReg := State.Commit
      }.elsewhen(activeCountReg === 3.U) {
        activeCountReg := 4.U
        stateReg := State.Commit
      }.otherwise {
        stateReg := State.ScanRequest
      }
    }
  }

  when(stateReg === State.ScanRequest) {
    io.request.valid := true.B
    io.request.bits.bitCount := 1.U
    when(io.request.fire) {
      stateReg := State.ScanWait
    }
  }

  when(stateReg === State.ScanWait) {
    io.response.ready := true.B
    when(io.response.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedRecordParser: payload exceeded 131 bits")
      payloadReg := completedPayload
      payloadBitCountReg := completedPayloadCount
      when(io.response.bits.data(0)) {
        activeCountReg := activeCountReg + 1.U
        stateReg := State.GroupRequest
      }.elsewhen(activeCountReg === 2.U) {
        activeCountReg := 4.U
        stateReg := State.Commit
      }.otherwise {
        activeCountReg := activeCountReg + 1.U
        stateReg := State.ScanRequest
      }
    }
  }

  when(stateReg === State.Commit) {
    when(finalPlane) {
      outReg.tag.frameId := frameIdReg
      outReg.tag.blockIndex := blockIndexReg
      outReg.tag.itemCount := currentItemCount
      outReg.tag.lastBlock := currentLastBlock
      outReg.precisionCode := precisionCodeReg
      outReg.payload := payloadReg
      outReg.payloadBitCount := payloadBitCountReg
      when(currentLastBlock) {
        stateReg := State.FinishRequest
      }.otherwise {
        outValidReg := true.B
        stateReg := State.Output
      }
    }.otherwise {
      planeIndexReg := planeIndexReg + 1.U
      stateReg := State.DirectRequest
    }
  }

  when(stateReg === State.FinishRequest) {
    io.request.valid := true.B
    io.request.bits.bitCount := 0.U
    io.request.bits.finishFrame := true.B
    when(io.request.fire) {
      stateReg := State.FinishWait
    }
  }

  when(stateReg === State.FinishWait) {
    io.response.ready := true.B
    when(io.response.fire) {
      assert(io.response.bits.frameEnd &&
        io.response.bits.bitCount === 0.U,
        "ZfpEmbeddedRecordParser: invalid finish response")
      outValidReg := true.B
      stateReg := State.Output
    }
  }

  when(stateReg === State.Output && io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      remainingItemsReg := 0.U
      blockIndexReg := 0.U
      stateReg := State.Idle
    }.otherwise {
      remainingItemsReg := remainingItemsReg - 4.U
      blockIndexReg := blockIndexReg + 1.U
      precisionCodeReg := 0.U
      planeIndexReg := 0.U
      activeCountReg := 0.U
      payloadReg := 0.U
      payloadBitCountReg := 0.U
      stateReg := State.PrefixRequest
    }
  }

  when(io.abort) {
    configuredReg := false.B
    remainingItemsReg := 0.U
    blockIndexReg := 0.U
    precisionCodeReg := 0.U
    planeIndexReg := 0.U
    activeCountReg := 0.U
    payloadReg := 0.U
    payloadBitCountReg := 0.U
    outValidReg := false.B
    stateReg := State.Idle
  }
}

object EmitZfpEmbeddedRecordParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedRecordParser,
    Array("--target-dir", "build/zfp_embedded_record_parser")
  )
}
