/*
 * ReMoZ | zfp | ZfpEmbeddedStreamReader
 *
 * - Inputs: cfg (ZfpInt32EmbeddedStreamConfig), in (LsbBitWord).
 * - Outputs: out (ZfpInt32EmbeddedBlock), error (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.coding.LsbBitReservoirReader
import modularhwcomp.protocol._

/**
  * Discovers and validates zfp embedded-record boundaries in a 64-bit stream.
  *
  * zfp does not serialize a payload length. This parser therefore mirrors the
  * embedded active-lane grammar while requesting physical bits from the shared
  * LSB-first reservoir. The configured source count determines block tags and
  * the final record; the later full-header parser supplies that count.
  *
  * The final record is not released until the reservoir has observed frame end,
  * rejected a complete extra word, and verified that all terminal padding is
  * zero. The output remains the existing bounded embedded record so the tested
  * coefficient decoder stays independent of physical word storage.
  */
class ZfpEmbeddedStreamReader extends Module {
  import ZfpInt32EmbeddedFormat._

  private val MaxSourceItems = BigInt(1) << 34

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
    val cfg   = Flipped(Decoupled(new ZfpInt32EmbeddedStreamConfig))
    val in    = Flipped(Decoupled(new LsbBitWord(64)))
    val out   = Decoupled(new ZfpInt32EmbeddedBlock)
    val error = Valid(StreamStatus())
  })

  private val reservoir = Module(new LsbBitReservoirReader(64, 64))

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
  val localErrorValidReg = RegInit(false.B)
  val localErrorStatusReg = RegInit(StreamStatus.UnsupportedConfig)

  val currentItemCount = Mux(
    remainingItemsReg >= 4.U,
    4.U(32.W),
    remainingItemsReg(31, 0)
  )
  val currentLastBlock = remainingItemsReg <= 4.U
  val finalPlane = planeIndexReg === precisionCodeReg

  val responseExtended = Cat(
    0.U((MaxPayloadBits - 64).W),
    reservoir.io.out.bits.data
  )
  val completedPayload =
    payloadReg | (responseExtended << payloadBitCountReg)
  val completedPayloadCount =
    payloadBitCountReg + reservoir.io.out.bits.bitCount

  io.cfg.ready := !configuredReg && stateReg === State.Idle && !outValidReg
  reservoir.io.in.valid := io.in.valid && configuredReg
  reservoir.io.in.bits := io.in.bits
  io.in.ready := reservoir.io.in.ready && configuredReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := localErrorValidReg || reservoir.io.error.valid
  io.error.bits := Mux(
    localErrorValidReg,
    localErrorStatusReg,
    StreamStatus.MalformedStream
  )

  reservoir.io.request.valid := false.B
  reservoir.io.request.bits.bitCount := 0.U
  reservoir.io.request.bits.finishFrame := false.B
  reservoir.io.out.ready := false.B
  localErrorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.sourceItemCount === 0.U ||
        io.cfg.bits.sourceItemCount > MaxSourceItems.U) {
      configuredReg := false.B
      localErrorStatusReg := StreamStatus.UnsupportedConfig
      localErrorValidReg := true.B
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
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 5.U
    when(reservoir.io.request.fire) {
      stateReg := State.PrefixWait
    }
  }

  when(stateReg === State.PrefixWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      assert(reservoir.io.out.bits.bitCount === 5.U &&
        !reservoir.io.out.bits.frameEnd,
        "ZfpEmbeddedStreamReader: invalid precision response")
      precisionCodeReg := reservoir.io.out.bits.data(4, 0)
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
      reservoir.io.request.valid := true.B
      reservoir.io.request.bits.bitCount := activeCountReg
      when(reservoir.io.request.fire) {
        stateReg := State.DirectWait
      }
    }
  }

  when(stateReg === State.DirectWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedStreamReader: payload exceeded 131 bits")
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
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 1.U
    when(reservoir.io.request.fire) {
      stateReg := State.GroupWait
    }
  }

  when(stateReg === State.GroupWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedStreamReader: payload exceeded 131 bits")
      payloadReg := completedPayload
      payloadBitCountReg := completedPayloadCount
      when(!reservoir.io.out.bits.data(0)) {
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
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 1.U
    when(reservoir.io.request.fire) {
      stateReg := State.ScanWait
    }
  }

  when(stateReg === State.ScanWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      assert(completedPayloadCount <= MaxPayloadBits.U,
        "ZfpEmbeddedStreamReader: payload exceeded 131 bits")
      payloadReg := completedPayload
      payloadBitCountReg := completedPayloadCount
      when(reservoir.io.out.bits.data(0)) {
        activeCountReg := activeCountReg + 1.U
        stateReg := State.GroupRequest
      }.elsewhen(activeCountReg === 2.U) {
        // A nonzero group at the last inactive lane implies lane three.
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
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 0.U
    reservoir.io.request.bits.finishFrame := true.B
    when(reservoir.io.request.fire) {
      stateReg := State.FinishWait
    }
  }

  when(stateReg === State.FinishWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      assert(reservoir.io.out.bits.frameEnd &&
        reservoir.io.out.bits.bitCount === 0.U,
        "ZfpEmbeddedStreamReader: invalid finish response")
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

  // The reservoir owns all physical-stream failures and resets itself.
  when(reservoir.io.error.valid) {
    configuredReg := false.B
    remainingItemsReg := 0.U
    blockIndexReg := 0.U
    payloadReg := 0.U
    payloadBitCountReg := 0.U
    outValidReg := false.B
    stateReg := State.Idle
  }
}

object EmitZfpEmbeddedStreamReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedStreamReader,
    Array("--target-dir", "build/zfp_embedded_stream_reader")
  )
}
