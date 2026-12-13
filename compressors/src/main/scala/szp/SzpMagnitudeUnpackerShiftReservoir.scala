/*
 * ReMoZ | szp | SzpMagnitudeUnpackerShiftReservoir
 *
 * - Input: in (SzpPackedBlock).
 * - Outputs: out (SzpSignedBlock), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Exact SZp magnitude inverse using a byte-shift reservoir.
  *
  * The atomic payload is captured once and then consumed from its low byte.
  * Upper magnitude bytes are assembled serially, while a 15-bit suffix
  * reservoir recovers the packed zero-to-seven-bit remainders. Constant
  * byte shifts replace the multiported, dynamically addressed 256-byte
  * register bank used by the earlier sequential inverse candidate.
  *
  * Unused payload bytes and suffix padding are still checked exactly. This
  * implementation therefore trades bounded block latency for a much smaller
  * and more route-friendly read datapath without changing the byte format.
  */
class SzpMagnitudeUnpackerShiftReservoir(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val maxMagnitudeBytes = maxBlockSize * 4
  private val payloadBits = maxMagnitudeBytes * 8
  private val itemIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val byteCountBits = log2Ceil(maxMagnitudeBytes + 1)
  private val boundedCountBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpPackedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sValidateRecord :: sUpper :: sSuffixFill :: sSuffixDecode :: sValidatePadding :: sOutput :: Nil = Enum(7)
  val stateReg = RegInit(sIdle)

  val payloadShiftReg = RegInit(0.U(payloadBits.W))
  val outReg = Reg(new SzpSignedBlock(maxBlockSize))
  val itemIndexReg = RegInit(0.U(itemIndexBits.W))
  val upperByteIndexReg = RegInit(0.U(2.W))
  val upperAccumulatorReg = RegInit(0.U(32.W))
  val fullBytesReg = RegInit(0.U(3.W))
  val remainderReg = RegInit(0.U(3.W))
  val bytesConsumedReg = RegInit(0.U(byteCountBits.W))
  val magnitudeByteCountReg = RegInit(0.U(byteCountBits.W))
  val suffixBufferReg = RegInit(0.U(15.W))
  val suffixCountReg = RegInit(0.U(4.W))
  val errorValidReg = RegInit(false.B)

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sOutput
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.in.fire) {
    val fullBytes = io.in.bits.bitWidth >> 3
    val remainder = io.in.bits.bitWidth(2, 0)

    outReg.tag := io.in.bits.tag
    outReg.bitWidth := io.in.bits.bitWidth
    outReg.signBytes := io.in.bits.signBytes
    outReg.signPayload := io.in.bits.signPayload
    for (index <- 0 until maxBlockSize) {
      outReg.magnitudes(index) := 0.U
    }

    payloadShiftReg := io.in.bits.magnitudePayload
    itemIndexReg := 0.U
    upperByteIndexReg := 0.U
    upperAccumulatorReg := 0.U
    fullBytesReg := fullBytes
    remainderReg := remainder
    bytesConsumedReg := 0.U
    magnitudeByteCountReg := io.in.bits.magnitudeBytes
    suffixBufferReg := 0.U
    suffixCountReg := 0.U
    stateReg := sValidateRecord
  }

  // Validate from captured registers one cycle after the wide payload write.
  // This removes itemCount*bitWidth from every magnitude register enable.
  // Only the low bounded count bits participate after the explicit range
  // check below; avoiding a 32-by-6 multiply removes an accidental DSP chain.
  val capturedExpectedBits =
    outReg.tag.itemCount(boundedCountBits - 1, 0) * outReg.bitWidth
  val capturedExpectedBytes =
    (capturedExpectedBits + 7.U) >> 3
  val capturedInvalid =
    outReg.tag.itemCount === 0.U ||
      outReg.tag.itemCount > maxBlockSize.U ||
      outReg.bitWidth > 32.U ||
      magnitudeByteCountReg =/= capturedExpectedBytes

  when(stateReg === sValidateRecord) {
    when(capturedInvalid) {
      errorValidReg := true.B
      stateReg := sIdle
    }.elsewhen(outReg.bitWidth === 0.U) {
      stateReg := sValidatePadding
    }.elsewhen(fullBytesReg =/= 0.U) {
      stateReg := sUpper
    }.otherwise {
      stateReg := sSuffixFill
    }
  }

  // Upper bytes are stored little-endian within each item and precede the
  // shared suffix region. Consume one byte per cycle and shift the completed
  // upper value by the common remainder only once per item.
  when(stateReg === sUpper) {
    val currentByte = payloadShiftReg(7, 0)
    val byteShift = Cat(upperByteIndexReg, 0.U(3.W))
    val assembled =
      upperAccumulatorReg |
        (currentByte.pad(32) << byteShift)(31, 0)
    val lastUpperByte =
      upperByteIndexReg === fullBytesReg - 1.U

    payloadShiftReg := payloadShiftReg >> 8
    bytesConsumedReg := bytesConsumedReg + 1.U

    when(lastUpperByte) {
      outReg.magnitudes(itemIndexReg) :=
        (assembled << remainderReg)(31, 0)
      upperByteIndexReg := 0.U
      upperAccumulatorReg := 0.U

      when(itemIndexReg === outReg.tag.itemCount - 1.U) {
        itemIndexReg := 0.U
        when(remainderReg === 0.U) {
          when(bytesConsumedReg + 1.U === maxMagnitudeBytes.U) {
            stateReg := sOutput
          }.otherwise {
            stateReg := sValidatePadding
          }
        }.otherwise {
          stateReg := sSuffixFill
        }
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
      }
    }.otherwise {
      upperAccumulatorReg := assembled
      upperByteIndexReg := upperByteIndexReg + 1.U
    }
  }

  // At most seven valid suffix bits remain before a fill, so appending one
  // byte fits in the 15-bit reservoir.
  when(stateReg === sSuffixFill) {
    when(bytesConsumedReg >= magnitudeByteCountReg) {
      errorValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      suffixBufferReg :=
        Cat(suffixBufferReg, payloadShiftReg(7, 0))(14, 0)
      suffixCountReg := suffixCountReg + 8.U
      payloadShiftReg := payloadShiftReg >> 8
      bytesConsumedReg := bytesConsumedReg + 1.U
      stateReg := sSuffixDecode
    }
  }

  val suffixCountAfter = suffixCountReg - remainderReg
  val suffixValueMask =
    ((1.U(9.W) << remainderReg) - 1.U)(7, 0)
  val suffixValue =
    (suffixBufferReg >> suffixCountAfter)(7, 0) & suffixValueMask
  val suffixKeepMasks = VecInit(
    (0 to 15).map(count =>
      ((BigInt(1) << count) - 1).U(15.W))
  )
  val suffixBufferAfter =
    suffixBufferReg & suffixKeepMasks(suffixCountAfter)

  when(stateReg === sSuffixDecode) {
    when(remainderReg === 0.U || suffixCountReg < remainderReg) {
      errorValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      outReg.magnitudes(itemIndexReg) :=
        outReg.magnitudes(itemIndexReg) | suffixValue.pad(32)
      suffixBufferReg := suffixBufferAfter
      suffixCountReg := suffixCountAfter

      when(itemIndexReg === outReg.tag.itemCount - 1.U) {
        when(
          suffixBufferAfter =/= 0.U ||
            bytesConsumedReg =/= magnitudeByteCountReg
        ) {
          errorValidReg := true.B
          stateReg := sIdle
        }.elsewhen(bytesConsumedReg === maxMagnitudeBytes.U) {
          stateReg := sOutput
        }.otherwise {
          stateReg := sValidatePadding
        }
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
        when(suffixCountAfter < remainderReg) {
          stateReg := sSuffixFill
        }
      }
    }
  }

  // Validation follows the declared payload. A constant right shift and one
  // byte comparison per cycle avoid reconnecting every retained byte to a
  // dynamic address mux.
  when(stateReg === sValidatePadding) {
    when(payloadShiftReg(7, 0) =/= 0.U) {
      errorValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      payloadShiftReg := payloadShiftReg >> 8
      bytesConsumedReg := bytesConsumedReg + 1.U
      when(bytesConsumedReg + 1.U === maxMagnitudeBytes.U) {
        stateReg := sOutput
      }
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

object EmitSzpMagnitudeUnpackerShiftReservoir extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudeUnpackerShiftReservoir(64),
    Array(
      "--target-dir",
      "build/szp_magnitude_unpacker_shift_reservoir"
    )
  )
}
