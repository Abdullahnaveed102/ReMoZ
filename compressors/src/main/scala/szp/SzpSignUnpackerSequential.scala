/*
 * ReMoZ | szp | SzpSignUnpackerSequential
 *
 * - Input: in (SzpSignedBlock).
 * - Outputs: out (SzpAnalyzedBlock), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Route-friendly validating inverse of the MSB-first SZp sign payload.
  *
  * The atomic block is captured once. One sign/magnitude pair is then checked
  * per cycle using constant shifts: valid negative zero is rejected and every
  * unused sign position must be zero. This replaces the baseline module's
  * 64-lane combinational validation cone with bounded latency while retaining
  * an atomic Decoupled block at both interfaces.
  */
class SzpSignUnpackerSequential(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val countBits = log2Ceil(maxBlockSize + 1)
  private val scanIndexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sScan :: sOutput :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val outReg = Reg(new SzpAnalyzedBlock(maxBlockSize))
  val magnitudeCheckShiftReg =
    RegInit(0.U((maxBlockSize * SzpConstants.MagnitudeBits).W))
  val signCheckShiftReg = RegInit(0.U(maxBlockSize.W))
  val validRemainingReg = RegInit(0.U(countBits.W))
  val scanIndexReg = RegInit(0.U(scanIndexBits.W))
  val errorValidReg = RegInit(false.B)

  val boundedCount =
    io.in.bits.tag.itemCount(countBits - 1, 0)
  val expectedSignBytes = Mux(
    io.in.bits.bitWidth === 0.U,
    0.U,
    (boundedCount +& 7.U) >> 3
  )
  val headerInvalid =
    io.in.bits.tag.itemCount === 0.U ||
      io.in.bits.tag.itemCount > maxBlockSize.U ||
      io.in.bits.bitWidth > 32.U ||
      io.in.bits.signBytes =/= expectedSignBytes

  val decodedSigns = Wire(Vec(maxBlockSize, Bool()))
  for (index <- 0 until maxBlockSize) {
    val bitPosition = (index / 8) * 8 + (7 - index % 8)
    decodedSigns(index) := io.in.bits.signPayload(bitPosition)
  }

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sOutput
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.in.fire) {
    outReg.tag := io.in.bits.tag
    outReg.bitWidth := io.in.bits.bitWidth
    for (index <- 0 until maxBlockSize) {
      val valid = index.U < io.in.bits.tag.itemCount
      outReg.signs(index) := valid && decodedSigns(index)
      outReg.magnitudes(index) :=
        Mux(valid, io.in.bits.magnitudes(index), 0.U)
    }

    magnitudeCheckShiftReg := io.in.bits.magnitudes.asUInt
    signCheckShiftReg := decodedSigns.asUInt
    validRemainingReg := boundedCount
    scanIndexReg := 0.U

    when(headerInvalid) {
      errorValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      stateReg := sScan
    }
  }

  val currentMagnitude =
    magnitudeCheckShiftReg(SzpConstants.MagnitudeBits - 1, 0)
  val currentSign = signCheckShiftReg(0)
  val currentIsValid = validRemainingReg =/= 0.U
  val currentInvalid =
    Mux(currentIsValid, currentSign && currentMagnitude === 0.U, currentSign)

  when(stateReg === sScan) {
    when(currentInvalid) {
      errorValidReg := true.B
      stateReg := sIdle
    }.elsewhen(scanIndexReg === (maxBlockSize - 1).U) {
      stateReg := sOutput
    }.otherwise {
      magnitudeCheckShiftReg :=
        magnitudeCheckShiftReg >> SzpConstants.MagnitudeBits
      signCheckShiftReg := signCheckShiftReg >> 1
      scanIndexReg := scanIndexReg + 1.U
      when(currentIsValid) {
        validRemainingReg := validRemainingReg - 1.U
      }
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/** Selects combinational or sequential validation behind one block contract. */
class SzpSignUnpackStage(
    val maxBlockSize: Int = 64,
    val useSequential: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  if (useSequential) {
    val impl = Module(new SzpSignUnpackerSequential(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  } else {
    val impl = Module(new SzpSignUnpacker(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  }
}

object EmitSzpSignUnpackerSequential extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignUnpackerSequential(64),
    Array("--target-dir", "build/szp_sign_unpacker_sequential")
  )
}
