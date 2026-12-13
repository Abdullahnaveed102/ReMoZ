/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneDecoder
 *
 * Validating inverse of the four-lane zfp embedded bit-plane encoder.
 * - Definitions: ZfpEmbeddedBitPlaneDecoderIO, EmitZfpEmbeddedBitPlaneDecoder.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Shared atomic-record interface for reference and physical zfp inverses. */
class ZfpEmbeddedBitPlaneDecoderIO extends Bundle {
  val in    = Flipped(Decoupled(new ZfpInt32EmbeddedBlock))
  val out   = Decoupled(new ZfpInt32PrefixedBlock)
  val error = Valid(StreamStatus())
}

/**
  * Validating inverse of the four-lane zfp embedded bit-plane encoder.
  *
  * One physical payload bit or one completed plane is processed per cycle. The
  * bit-serial control mirrors the C decoder directly: previously exposed lanes
  * consume direct bits, while group and activation bits expose new lanes. The
  * module rejects truncated records, extra declared bits, nonzero high padding,
  * and invalid bounded counts before releasing reconstructed coefficients.
  */
class ZfpEmbeddedBitPlaneDecoder extends Module {
  import ZfpEmbeddedBitPlaneTables._
  import ZfpInt32EmbeddedFormat._

  private object State extends ChiselEnum {
    val Idle, Direct, Group, Scan, Commit, Output, Error = Value
  }

  val io = IO(new ZfpEmbeddedBitPlaneDecoderIO)

  private val stateReg = RegInit(State.Idle)
  val tagReg = Reg(new BlockTag)
  val precisionCodeReg = Reg(UInt(5.W))
  val payloadReg = Reg(UInt(MaxPayloadBits.W))
  val payloadBitCountReg = Reg(UInt(PayloadBitCountBits.W))
  val payloadCursorReg = RegInit(0.U(PayloadBitCountBits.W))
  val planeIndexReg = RegInit(0.U(5.W))
  val activeCountReg = RegInit(0.U(3.W))
  val directLaneReg = RegInit(0.U(3.W))
  val planePatternReg = RegInit(0.U(4.W))
  val coefficientsReg = RegInit(VecInit(Seq.fill(4)(0.U(32.W))))

  val payloadAvailable = payloadCursorReg < payloadBitCountReg
  val payloadBit = (payloadReg >> payloadCursorReg)(0)
  val nextPayloadCursor = payloadCursorReg + 1.U

  val planeBitIndex = 31.U(5.W) - planeIndexReg
  val planeMask = UIntToOH(planeBitIndex, 32)
  val nextCoefficients = Wire(Vec(4, UInt(32.W)))
  for (lane <- 0 until 4) {
    nextCoefficients(lane) := coefficientsReg(lane) |
      Mux(planePatternReg(lane), planeMask, 0.U(32.W))
  }

  val inputCountInvalid = io.in.bits.tag.itemCount === 0.U ||
    io.in.bits.tag.itemCount > 4.U ||
    io.in.bits.payloadBitCount === 0.U ||
    io.in.bits.payloadBitCount > MaxPayloadBits.U
  val inputHighPayloadInvalid =
    (io.in.bits.payload >> io.in.bits.payloadBitCount).orR
  val inputInvalid = inputCountInvalid || inputHighPayloadInvalid

  io.in.ready := stateReg === State.Idle
  io.out.valid := stateReg === State.Output
  io.out.bits.tag := tagReg
  io.out.bits.coefficients := coefficientsReg
  io.out.bits.precisionCode := precisionCodeReg
  io.error.valid := stateReg === State.Error
  io.error.bits := StreamStatus.MalformedStream

  when(stateReg === State.Idle && io.in.fire) {
    tagReg := io.in.bits.tag
    precisionCodeReg := io.in.bits.precisionCode
    payloadReg := io.in.bits.payload
    payloadBitCountReg := io.in.bits.payloadBitCount
    payloadCursorReg := 0.U
    planeIndexReg := 0.U
    activeCountReg := 0.U
    directLaneReg := 0.U
    planePatternReg := 0.U
    coefficientsReg := VecInit(Seq.fill(4)(0.U(32.W)))
    stateReg := Mux(inputInvalid, State.Error, State.Direct)
  }

  when(stateReg === State.Direct) {
    assert(activeCountReg <= 4.U,
      "ZfpEmbeddedBitPlaneDecoder: active-lane state exceeded four")

    when(directLaneReg < activeCountReg) {
      when(!payloadAvailable) {
        stateReg := State.Error
      }.otherwise {
        when(payloadBit) {
          planePatternReg := planePatternReg | UIntToOH(directLaneReg, 4)
        }
        payloadCursorReg := nextPayloadCursor
        directLaneReg := directLaneReg + 1.U
        when(directLaneReg + 1.U === activeCountReg) {
          stateReg := Mux(activeCountReg === 4.U, State.Commit, State.Group)
        }
      }
    }.otherwise {
      stateReg := Mux(activeCountReg === 4.U, State.Commit, State.Group)
    }
  }

  when(stateReg === State.Group) {
    when(!payloadAvailable) {
      stateReg := State.Error
    }.otherwise {
      payloadCursorReg := nextPayloadCursor
      when(!payloadBit) {
        stateReg := State.Commit
      }.elsewhen(activeCountReg === 3.U) {
        planePatternReg := planePatternReg | "b1000".U
        activeCountReg := 4.U
        stateReg := State.Commit
      }.otherwise {
        stateReg := State.Scan
      }
    }
  }

  when(stateReg === State.Scan) {
    when(!payloadAvailable) {
      stateReg := State.Error
    }.otherwise {
      payloadCursorReg := nextPayloadCursor
      when(payloadBit) {
        planePatternReg := planePatternReg | UIntToOH(activeCountReg, 4)
        activeCountReg := activeCountReg + 1.U
        stateReg := Mux(activeCountReg === 3.U, State.Commit, State.Group)
      }.elsewhen(activeCountReg === 2.U) {
        // A nonzero group at the final lane implies lane three without a bit.
        planePatternReg := planePatternReg | "b1000".U
        activeCountReg := 4.U
        stateReg := State.Commit
      }.otherwise {
        activeCountReg := activeCountReg + 1.U
      }
    }
  }

  when(stateReg === State.Commit) {
    val finalPlane = planeIndexReg === precisionCodeReg
    val finalCountMismatch = finalPlane && payloadCursorReg =/= payloadBitCountReg
    when(finalCountMismatch) {
      stateReg := State.Error
    }.otherwise {
      coefficientsReg := nextCoefficients
      when(finalPlane) {
        stateReg := State.Output
      }.otherwise {
        planeIndexReg := planeIndexReg + 1.U
        directLaneReg := 0.U
        planePatternReg := 0.U
        stateReg := State.Direct
      }
    }
  }

  when(stateReg === State.Output && io.out.fire) {
    stateReg := State.Idle
  }

  // Valid has no ready; expose a single-cycle error indication and recover.
  when(stateReg === State.Error) {
    stateReg := State.Idle
  }
}

object EmitZfpEmbeddedBitPlaneDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedBitPlaneDecoder,
    Array("--target-dir", "build/zfp_embedded_bit_plane_decoder")
  )
}
