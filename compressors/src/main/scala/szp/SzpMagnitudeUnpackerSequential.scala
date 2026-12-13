/*
 * ReMoZ | szp | SzpMagnitudeUnpackerSequential
 *
 * - Input: in (SzpPackedBlock).
 * - Outputs: out (SzpSignedBlock), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Cycle-oriented inverse of the SZp two-region magnitude layout.
  *
  * The complete packed record is accepted atomically, copied into addressed
  * byte registers, and validated before output. One magnitude is reconstructed
  * per cycle from at most four upper-byte reads and two suffix-byte reads.
  * This preserves the reference layout while replacing the baseline's many
  * 2,048-bit variable shifts with narrow byte-selection networks.
  */
class SzpMagnitudeUnpackerSequential(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val maxMagnitudeBytes = maxBlockSize * 4
  private val itemIndexBits =
    math.max(1, log2Ceil(maxBlockSize))
  private val byteAddressBits =
    math.max(1, log2Ceil(maxMagnitudeBytes))
  private val scanIndexBits =
    log2Ceil(maxMagnitudeBytes + 1)
  private val byteCountBits =
    log2Ceil(maxMagnitudeBytes + 1)
  private val sequenceBits =
    math.max(1, log2Ceil(maxBlockSize * 7 + 1))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpPackedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sValidatePadding :: sDecode :: sOutput :: Nil =
    Enum(4)
  val stateReg = RegInit(sIdle)
  val payloadBytesReg =
    RegInit(VecInit(Seq.fill(maxMagnitudeBytes)(0.U(8.W))))
  val outReg = Reg(new SzpSignedBlock(maxBlockSize))
  val itemIndexReg = RegInit(0.U(itemIndexBits.W))
  val scanIndexReg = RegInit(0.U(scanIndexBits.W))
  val fullBytesReg = RegInit(0.U(3.W))
  val remainderReg = RegInit(0.U(3.W))
  val upperByteCountReg = RegInit(0.U(byteCountBits.W))
  val magnitudeByteCountReg = RegInit(0.U(byteCountBits.W))
  val errorValidReg = RegInit(false.B)

  val expectedBits =
    io.in.bits.tag.itemCount * io.in.bits.bitWidth
  val expectedBytes = (expectedBits + 7.U) >> 3
  val countInvalid =
    io.in.bits.tag.itemCount === 0.U ||
      io.in.bits.tag.itemCount > maxBlockSize.U ||
      io.in.bits.bitWidth > 32.U ||
      io.in.bits.magnitudeBytes =/= expectedBytes

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sOutput
  io.out.bits := outReg
  io.error.valid :=
    errorValidReg || (io.in.fire && countInvalid)
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.in.fire && !countInvalid) {
    val fullBytes = io.in.bits.bitWidth >> 3
    val remainder = io.in.bits.bitWidth(2, 0)
    val upperByteCount =
      io.in.bits.tag.itemCount * fullBytes

    outReg.tag := io.in.bits.tag
    outReg.bitWidth := io.in.bits.bitWidth
    outReg.signBytes := io.in.bits.signBytes
    outReg.signPayload := io.in.bits.signPayload
    for (index <- 0 until maxBlockSize) {
      outReg.magnitudes(index) := 0.U
    }
    for (index <- 0 until maxMagnitudeBytes) {
      payloadBytesReg(index) :=
        io.in.bits.magnitudePayload(8 * index + 7, 8 * index)
    }

    itemIndexReg := 0.U
    fullBytesReg := fullBytes
    remainderReg := remainder
    upperByteCountReg := upperByteCount
    magnitudeByteCountReg := io.in.bits.magnitudeBytes
    scanIndexReg := io.in.bits.magnitudeBytes

    when(io.in.bits.magnitudeBytes === maxMagnitudeBytes.U) {
      stateReg := sDecode
    }.otherwise {
      stateReg := sValidatePadding
    }
  }

  when(stateReg === sValidatePadding) {
    val address =
      scanIndexReg(byteAddressBits - 1, 0)
    when(payloadBytesReg(address) =/= 0.U) {
      errorValidReg := true.B
      stateReg := sIdle
    }.elsewhen(scanIndexReg + 1.U === maxMagnitudeBytes.U) {
      itemIndexReg := 0.U
      stateReg := sDecode
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(stateReg === sDecode) {
    val upperParts = (0 until 4).map { byteIndex =>
      val active = byteIndex.U < fullBytesReg
      val sourceAddress =
        itemIndexReg * fullBytesReg + byteIndex.U
      val sourceByte = payloadBytesReg(sourceAddress)
      val destinationShift =
        remainderReg + (byteIndex * 8).U
      Mux(
        active,
        (sourceByte.pad(32) << destinationShift)(31, 0),
        0.U(32.W)
      )
    }
    val upperValue = upperParts.reduce(_ | _)

    val sequenceIndex =
      (itemIndexReg * remainderReg)(sequenceBits - 1, 0)
    val firstAddressRaw =
      upperByteCountReg + (sequenceIndex >> 3)
    val firstAddress = Mux(
      remainderReg === 0.U,
      0.U,
      firstAddressRaw
    )
    val secondAddress = firstAddress + 1.U
    val firstByte = payloadBytesReg(firstAddress)
    val secondByte = Mux(
      secondAddress < magnitudeByteCountReg,
      payloadBytesReg(secondAddress),
      0.U
    )
    val suffixPair = Cat(firstByte, secondByte)
    val bitOffset = sequenceIndex(2, 0)
    val suffixShift =
      16.U - bitOffset - remainderReg
    val remainderMask =
      ((1.U(9.W) << remainderReg) - 1.U)(7, 0)
    val remainderValue = Mux(
      remainderReg === 0.U,
      0.U(32.W),
      ((suffixPair >> suffixShift)(7, 0) &
        remainderMask).pad(32)
    )
    val magnitude =
      upperValue | remainderValue

    outReg.magnitudes(itemIndexReg) := magnitude
    // Compare before increment so a full power-of-two block cannot wrap.
    when(itemIndexReg === outReg.tag.itemCount - 1.U) {
      stateReg := sOutput
    }.otherwise {
      itemIndexReg := itemIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/** Selects one exact magnitude inverse behind the atomic block contract. */
class SzpMagnitudeUnpackStage(
    val maxBlockSize: Int = 64,
    val useSequential: Boolean = false,
    val useShiftReservoir: Boolean = false
) extends Module {
  require(!(useSequential && useShiftReservoir))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpPackedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  if (useShiftReservoir) {
    val impl =
      Module(new SzpMagnitudeUnpackerShiftReservoir(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  } else if (useSequential) {
    val impl = Module(new SzpMagnitudeUnpackerSequential(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  } else {
    val impl = Module(new SzpMagnitudeUnpacker(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  }
}

object EmitSzpMagnitudeUnpackerSequential extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudeUnpackerSequential(64),
    Array("--target-dir", "build/szp_magnitude_unpacker_sequential")
  )
}

