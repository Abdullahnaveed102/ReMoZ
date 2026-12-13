/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneEncoder
 *
 * - Input: in (ZfpInt32PrefixedBlock).
 * - Output: out (ZfpInt32EmbeddedBlock).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Encodes one four-coefficient block with zfp's embedded bit-plane code.
  *
  * One most-significant-to-least-significant plane is consumed per cycle. The
  * persistent active-lane count implements the reference's mix of direct bits,
  * nonzero group tests, and lane-activation scans. Payload bit zero is emitted
  * first, matching the local C bitstream's LSB-first convention.
  *
  * The five-bit precision prefix remains metadata in the output record. A later
  * reservoir can serialize that prefix followed by exactly `payloadBitCount`
  * payload bits without knowing the coefficient coding algorithm.
  */
class ZfpEmbeddedBitPlaneEncoder extends Module {
  import ZfpEmbeddedBitPlaneTables._
  import ZfpInt32EmbeddedFormat._

  private object State extends ChiselEnum {
    val Idle, Encode, Output = Value
  }

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32PrefixedBlock))
    val out = Decoupled(new ZfpInt32EmbeddedBlock)
  })

  private val stateReg = RegInit(State.Idle)
  val tagReg = Reg(new BlockTag)
  val coefficientsReg = Reg(Vec(4, UInt(32.W)))
  val precisionCodeReg = Reg(UInt(5.W))
  val planeIndexReg = RegInit(0.U(5.W))
  val activeCountReg = RegInit(0.U(3.W))
  val payloadReg = RegInit(0.U(MaxPayloadBits.W))
  val payloadBitCountReg = RegInit(0.U(PayloadBitCountBits.W))

  val planeBitIndex = 31.U(5.W) - planeIndexReg
  val planePattern = Cat(
    coefficientsReg(3)(planeBitIndex),
    coefficientsReg(2)(planeBitIndex),
    coefficientsReg(1)(planeBitIndex),
    coefficientsReg(0)(planeBitIndex)
  )
  val tableIndex = Cat(activeCountReg, planePattern)
  val planeBitsTable = VecInit(EncoderEntries.map(_.bits.U(MaxPlaneBits.W)))
  val planeBitCountTable = VecInit(EncoderEntries.map(_.bitCount.U(3.W)))
  val nextActiveCountTable = VecInit(EncoderEntries.map(_.nextActiveCount.U(3.W)))
  val planeBits = planeBitsTable(tableIndex)
  val planeBitCount = planeBitCountTable(tableIndex)
  val nextActiveCount = nextActiveCountTable(tableIndex)
  val nextPayloadBitCount = payloadBitCountReg + planeBitCount

  // A fixed-width one-hot insertion avoids elaborating a 131-by-255 barrel shift.
  val appendedParts = (0 until MaxPlaneBits).map { bitIndex =>
    val destination = payloadBitCountReg + bitIndex.U
    Mux(
      bitIndex.U < planeBitCount && planeBits(bitIndex) &&
        destination < MaxPayloadBits.U,
      UIntToOH(destination, MaxPayloadBits),
      0.U(MaxPayloadBits.W)
    )
  }
  val nextPayload = payloadReg | appendedParts.reduce(_ | _)

  io.in.ready := stateReg === State.Idle
  io.out.valid := stateReg === State.Output
  io.out.bits.tag := tagReg
  io.out.bits.precisionCode := precisionCodeReg
  io.out.bits.payload := payloadReg
  io.out.bits.payloadBitCount := payloadBitCountReg

  when(stateReg === State.Idle && io.in.fire) {
    tagReg := io.in.bits.tag
    coefficientsReg := io.in.bits.coefficients
    precisionCodeReg := io.in.bits.precisionCode
    planeIndexReg := 0.U
    activeCountReg := 0.U
    payloadReg := 0.U
    payloadBitCountReg := 0.U
    stateReg := State.Encode

    val coefficientOr = io.in.bits.coefficients.reduce(_ | _)
    val trailingZeros = PriorityEncoder(coefficientOr)
    val expectedPrecision = Mux(
      coefficientOr === 0.U,
      1.U(6.W),
      32.U(6.W) - Cat(0.U(1.W), trailingZeros)
    )
    val expectedCode = (expectedPrecision - 1.U)(4, 0)

    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= 4.U,
      "ZfpEmbeddedBitPlaneEncoder: itemCount must be between one and four")
    assert(io.in.bits.precisionCode === expectedCode,
      "ZfpEmbeddedBitPlaneEncoder: precision prefix disagrees with coefficients")
  }

  when(stateReg === State.Encode) {
    payloadReg := nextPayload
    payloadBitCountReg := nextPayloadBitCount
    activeCountReg := nextActiveCount

    assert(activeCountReg <= 4.U,
      "ZfpEmbeddedBitPlaneEncoder: active-lane state exceeded four")
    assert(planeBitCount >= 1.U && planeBitCount <= MaxPlaneBits.U,
      "ZfpEmbeddedBitPlaneEncoder: plane code length is outside one through seven")
    assert(nextPayloadBitCount <= MaxPayloadBits.U,
      "ZfpEmbeddedBitPlaneEncoder: payload exceeded the exact 131-bit bound")

    when(planeIndexReg === precisionCodeReg) {
      stateReg := State.Output
    }.otherwise {
      planeIndexReg := planeIndexReg + 1.U
    }
  }

  when(stateReg === State.Output && io.out.fire) {
    stateReg := State.Idle
  }
}

object EmitZfpEmbeddedBitPlaneEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpEmbeddedBitPlaneEncoder,
    Array("--target-dir", "build/zfp_embedded_bit_plane_encoder")
  )
}
