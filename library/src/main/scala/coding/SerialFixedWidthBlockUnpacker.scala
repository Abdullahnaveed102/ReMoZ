/*
 * ReMoZ | coding | SerialFixedWidthBlockUnpacker
 *
 * - Input: in (PackedBlock).
 * - Output: out (OffsetBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, PackedBlock}

/**
  * Timing-oriented fixed-width unpacker using a registered payload shift.
  *
  * The external contract matches [[FixedWidthBlockUnpacker]], but one payload
  * bit is consumed per cycle into a small code accumulator. This replaces the
  * baseline array of 64 wide variable shifts with fixed register wiring and
  * reserves the reconstructed offset block under arbitrary backpressure.
  */
class SerialFixedWidthBlockUnpacker(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val leadingZeroLane: Boolean = false
) extends Module {
  require(sampleBits >= 1,
    "SerialFixedWidthBlockUnpacker sampleBits must be positive")
  require(maxBlockSize >= 1,
    "SerialFixedWidthBlockUnpacker maxBlockSize must be positive")

  private val maxPayloadBits = maxBlockSize * sampleBits
  private val laneBits = math.max(1, log2Ceil(maxBlockSize))
  private val codeBitBits = math.max(1, log2Ceil(sampleBits))
  private val sIdle :: sDecode :: sFinalize :: Nil = Enum(3)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new PackedBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  val stateReg = RegInit(sIdle)
  val resultValidReg = RegInit(false.B)
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val codeBitIndexReg = RegInit(0.U(codeBitBits.W))
  val codeAccumulatorReg = RegInit(0.U(sampleBits.W))
  val inputReg = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val payloadShiftReg = Reg(UInt(maxPayloadBits.W))
  val offsetsReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val resultReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))

  io.in.ready := stateReg === sIdle && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.in.fire) {
    val payloadLanes = if (leadingZeroLane) {
      io.in.bits.tag.itemCount - 1.U
    } else io.in.bits.tag.itemCount
    val expectedBits = payloadLanes * io.in.bits.bitWidth
    val expectedBytes = (expectedBits + 7.U) >> 3
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SerialFixedWidthBlockUnpacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "SerialFixedWidthBlockUnpacker: bitWidth exceeds the sample representation")
    assert(io.in.bits.nBits === expectedBits &&
      io.in.bits.nBytes === expectedBytes,
      "SerialFixedWidthBlockUnpacker: payload counts are inconsistent")

    inputReg := io.in.bits
    payloadShiftReg := io.in.bits.payload
    offsetsReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    laneIndexReg := (if (leadingZeroLane) 1.U else 0.U)
    codeBitIndexReg := 0.U
    codeAccumulatorReg := 0.U
    val noPayload = io.in.bits.bitWidth === 0.U ||
      (if (leadingZeroLane) io.in.bits.tag.itemCount === 1.U else false.B)
    stateReg := Mux(noPayload, sFinalize, sDecode)
  }

  val nextCode = codeAccumulatorReg |
    (payloadShiftReg(0).asUInt << codeBitIndexReg)
  val finalCodeBit = codeBitIndexReg +& 1.U >= inputReg.bitWidth
  val finalLane = laneIndexReg +& 1.U >= inputReg.tag.itemCount

  when(stateReg === sDecode) {
    payloadShiftReg := payloadShiftReg >> 1
    when(finalCodeBit) {
      offsetsReg(laneIndexReg) := nextCode
      codeBitIndexReg := 0.U
      codeAccumulatorReg := 0.U
      when(finalLane) {
        stateReg := sFinalize
      }.otherwise {
        laneIndexReg := laneIndexReg + 1.U
      }
    }.otherwise {
      codeAccumulatorReg := nextCode
      codeBitIndexReg := codeBitIndexReg + 1.U
    }
  }

  when(stateReg === sFinalize) {
    resultReg.tag := inputReg.tag
    resultReg.base := inputReg.base
    resultReg.bitWidth := inputReg.bitWidth
    resultReg.offsets := offsetsReg
    resultValidReg := true.B
    stateReg := sIdle
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}
