/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneDecoderPlaneParallel
 *
 * Plane-per-cycle validating inverse of the zfp embedded coefficient code.
 * - RTL emitter: EmitZfpEmbeddedBitPlaneDecoderPlaneParallel.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Plane-per-cycle validating inverse of the zfp embedded coefficient code.
  *
  * The reference decoder remains the bit-serial semantic baseline. This
  * physical variant uses the compile-time inverse of the encoder's 16 legal
  * four-lane plane patterns, so all direct/group/activation bits belonging to
  * one plane are consumed together. It retains the same atomic record input,
  * exact payload-count checks, malformed recovery, tags, and stalled output.
  */
class ZfpEmbeddedBitPlaneDecoderPlaneParallel extends Module {
  import ZfpEmbeddedBitPlaneTables._
  import ZfpInt32EmbeddedFormat._

  private object State extends ChiselEnum {
    val Idle, DecodePlane, Output, Error = Value
  }

  val io = IO(new ZfpEmbeddedBitPlaneDecoderIO)

  private val stateReg = RegInit(State.Idle)
  val tagReg = Reg(new BlockTag)
  val precisionCodeReg = Reg(UInt(5.W))
  val payloadReg = Reg(UInt(MaxPayloadBits.W))
  val remainingPayloadBitsReg = Reg(UInt(PayloadBitCountBits.W))
  val planeIndexReg = RegInit(0.U(5.W))
  val activeCountReg = RegInit(0.U(3.W))
  val coefficientsReg = RegInit(VecInit(Seq.fill(4)(0.U(32.W))))

  // Keep the unconsumed payload right-aligned. The decode address therefore
  // reads a fixed seven-bit window instead of placing a wide cursor-controlled
  // barrel shifter in front of the table on every plane.
  val payloadWindow = payloadReg(MaxPlaneBits - 1, 0)
  val decodeIndex = Cat(activeCountReg, payloadWindow)
  val decodeTable = VecInit(DecoderEntries.map(_.packed.U(11.W)))
  val decodeEntry = decodeTable(decodeIndex)
  val decodedPattern = decodeEntry(3, 0)
  val decodedBitCount = decodeEntry(6, 4)
  val decodedActiveCount = decodeEntry(9, 7)
  val decodedValid = decodeEntry(10)

  val enoughPayload = decodedBitCount =/= 0.U &&
    decodedBitCount <= remainingPayloadBitsReg
  val finalPlane = planeIndexReg === precisionCodeReg
  val finalCountMismatch = finalPlane &&
    decodedBitCount =/= remainingPayloadBitsReg

  val planeBitIndex = 31.U(5.W) - planeIndexReg
  val planeMask = UIntToOH(planeBitIndex, 32)
  val nextCoefficients = Wire(Vec(4, UInt(32.W)))
  for (lane <- 0 until 4) {
    nextCoefficients(lane) := coefficientsReg(lane) |
      Mux(decodedPattern(lane), planeMask, 0.U(32.W))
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
    remainingPayloadBitsReg := io.in.bits.payloadBitCount
    planeIndexReg := 0.U
    activeCountReg := 0.U
    coefficientsReg := VecInit(Seq.fill(4)(0.U(32.W)))
    stateReg := Mux(inputInvalid, State.Error, State.DecodePlane)
  }

  when(stateReg === State.DecodePlane) {
    when(!decodedValid || !enoughPayload || finalCountMismatch) {
      stateReg := State.Error
    }.otherwise {
      payloadReg := payloadReg >> decodedBitCount
      remainingPayloadBitsReg := remainingPayloadBitsReg - decodedBitCount
      activeCountReg := decodedActiveCount
      coefficientsReg := nextCoefficients
      when(finalPlane) {
        stateReg := State.Output
      }.otherwise {
        planeIndexReg := planeIndexReg + 1.U
      }
    }
  }

  when(stateReg === State.Output && io.out.fire) {
    stateReg := State.Idle
  }

  // Valid has no ready; expose one error cycle, then accept a clean record.
  when(stateReg === State.Error) {
    stateReg := State.Idle
  }
}

object EmitZfpEmbeddedBitPlaneDecoderPlaneParallel extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedBitPlaneDecoderPlaneParallel,
    Array("--target-dir", "build/zfp_embedded_bit_plane_decoder_plane_parallel")
  )
}
