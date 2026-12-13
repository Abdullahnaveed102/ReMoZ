/*
 * ReMoZ | szp | SzpMagnitudePackerSequential
 *
 * - Input: in (SzpSignedBlock).
 * - Output: out (SzpPackedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Cycle-oriented implementation of the exact SZp two-region magnitude layout.
  *
  * The correctness baseline builds every destination bit in one combinational
  * transaction. This candidate retains the same atomic block contract but
  * processes one magnitude per cycle. Up to four upper bytes are written to
  * addressed byte registers, while a small suffix accumulator appends the
  * remaining zero-to-seven low bits. Each destination address and byte is
  * registered before the single write state, isolating shift/packing logic
  * from the addressed-register decode. The final atomic payload is therefore
  * byte-identical without the baseline's hundreds-level wide shift/OR cone.
  */
class SzpMagnitudePackerSequential(val maxBlockSize: Int = 64)
    extends Module {
  require(maxBlockSize >= 1)

  private val maxMagnitudeBytes = maxBlockSize * 4
  private val itemIndexBits =
    math.max(1, log2Ceil(maxBlockSize))
  private val byteIndexBits =
    math.max(1, log2Ceil(maxMagnitudeBytes))
  private val byteCountBits =
    log2Ceil(maxMagnitudeBytes + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out = Decoupled(new SzpPackedBlock(maxBlockSize))
  })

  val sIdle :: sUpper :: sRemainder :: sFlush :: sWrite :: sOutput :: Nil =
    Enum(6)
  val stateReg = RegInit(sIdle)
  val blockReg = Reg(new SzpSignedBlock(maxBlockSize))
  val payloadBytesReg =
    RegInit(VecInit(Seq.fill(maxMagnitudeBytes)(0.U(8.W))))
  val itemIndexReg = RegInit(0.U(itemIndexBits.W))
  val fullBytesReg = RegInit(0.U(3.W))
  val remainderReg = RegInit(0.U(3.W))
  val upperByteCountReg = RegInit(0.U(byteCountBits.W))
  val magnitudeByteCountReg = RegInit(0.U(byteCountBits.W))
  val suffixByteIndexReg = RegInit(0.U(byteIndexBits.W))
  val suffixBufferReg = RegInit(0.U(7.W))
  val suffixCountReg = RegInit(0.U(4.W))

  io.in.ready := stateReg === sIdle
  val upperByteIndexReg = RegInit(0.U(2.W))
  val pendingByteAddressReg = Reg(UInt(byteIndexBits.W))
  val pendingByteDataReg = Reg(UInt(8.W))
  val postWriteStateReg = Reg(chiselTypeOf(stateReg))
  io.out.valid := stateReg === sOutput
  io.out.bits.tag := blockReg.tag
  io.out.bits.bitWidth := blockReg.bitWidth
  io.out.bits.signBytes := blockReg.signBytes
  io.out.bits.signPayload := blockReg.signPayload
  io.out.bits.magnitudeBytes := magnitudeByteCountReg
  io.out.bits.magnitudePayload := payloadBytesReg.asUInt

  when(io.in.fire) {
    val fullBytes = io.in.bits.bitWidth >> 3
    val remainder = io.in.bits.bitWidth(2, 0)
    val upperByteCount =
      io.in.bits.tag.itemCount * fullBytes
    val expectedBits =
      io.in.bits.tag.itemCount * io.in.bits.bitWidth
    val expectedBytes = (expectedBits + 7.U) >> 3

    assert(
      io.in.bits.tag.itemCount >= 1.U &&
        io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpMagnitudePackerSequential: itemCount is outside the bounded block"
    )
    assert(
      io.in.bits.bitWidth <= 32.U,
      "SzpMagnitudePackerSequential: bitWidth exceeds uint32"
    )
    for (index <- 0 until maxBlockSize) {
      when(
        index.U < io.in.bits.tag.itemCount &&
          io.in.bits.bitWidth < 32.U
      ) {
        assert(
          (io.in.bits.magnitudes(index) >> io.in.bits.bitWidth) === 0.U,
          "SzpMagnitudePackerSequential: magnitude exceeds its bit width"
        )
      }
    }

    blockReg := io.in.bits
    fullBytesReg := fullBytes
    remainderReg := remainder
    upperByteCountReg := upperByteCount
    magnitudeByteCountReg := expectedBytes
    itemIndexReg := 0.U
    upperByteIndexReg := 0.U
    suffixByteIndexReg := 0.U
    suffixBufferReg := 0.U
    suffixCountReg := 0.U
    for (index <- 0 until maxMagnitudeBytes) {
      payloadBytesReg(index) := 0.U
    }

    when(io.in.bits.bitWidth === 0.U) {
      stateReg := sOutput
    }.elsewhen(fullBytes =/= 0.U) {
      stateReg := sUpper
    }.otherwise {
      stateReg := sRemainder
    }
  }

  when(stateReg === sUpper) {
    val magnitude = blockReg.magnitudes(itemIndexReg)
    val destinationBase = itemIndexReg * fullBytesReg
    val sourceShift = remainderReg + (upperByteIndexReg << 3)
    val destination = destinationBase + upperByteIndexReg

    pendingByteAddressReg := destination
    pendingByteDataReg := (magnitude >> sourceShift)(7, 0)

    when(upperByteIndexReg === fullBytesReg - 1.U) {
      upperByteIndexReg := 0.U
      // Compare before increment so a full power-of-two block cannot wrap.
      when(itemIndexReg === blockReg.tag.itemCount - 1.U) {
        itemIndexReg := 0.U
        postWriteStateReg := Mux(
          remainderReg === 0.U, sOutput, sRemainder)
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
        postWriteStateReg := sUpper
      }
    }.otherwise {
      upperByteIndexReg := upperByteIndexReg + 1.U
      postWriteStateReg := sUpper
    }
    stateReg := sWrite
  }

  when(stateReg === sRemainder) {
    val remainderMask =
      ((1.U(16.W) << remainderReg) - 1.U)(6, 0)
    val lowBits =
      blockReg.magnitudes(itemIndexReg)(6, 0) & remainderMask
    val combined =
      (Cat(0.U(9.W), suffixBufferReg) << remainderReg) |
        Cat(0.U(9.W), lowBits)
    val totalCount = suffixCountReg +& remainderReg
    val fullByteAvailable = totalCount >= 8.U
    val remainingCount = totalCount - 8.U
    val outputByte =
      (combined >> remainingCount)(7, 0)
    val remainingMask =
      (1.U(16.W) << remainingCount) - 1.U
    val remainingBits =
      (combined & remainingMask)(6, 0)
    // The current-index comparison also covers itemCount == maxBlockSize.
    val finalValue =
      itemIndexReg === blockReg.tag.itemCount - 1.U
    val destination =
      upperByteCountReg + suffixByteIndexReg

    when(fullByteAvailable) {
      pendingByteAddressReg := destination
      pendingByteDataReg := outputByte
      suffixByteIndexReg := suffixByteIndexReg + 1.U
      suffixBufferReg := remainingBits
      suffixCountReg := remainingCount
      when(finalValue) {
        postWriteStateReg := Mux(
          remainingCount === 0.U, sOutput, sFlush)
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
        postWriteStateReg := sRemainder
      }
      stateReg := sWrite
    }.otherwise {
      suffixBufferReg := combined(6, 0)
      suffixCountReg := totalCount
      when(finalValue) {
        pendingByteAddressReg := destination
        pendingByteDataReg :=
          (combined << (8.U - totalCount))(7, 0)
        postWriteStateReg := sOutput
        stateReg := sWrite
      }.otherwise {
        itemIndexReg := itemIndexReg + 1.U
      }
    }
  }

  when(stateReg === sFlush) {
    val destination = upperByteCountReg + suffixByteIndexReg
    pendingByteAddressReg := destination
    pendingByteDataReg :=
      (suffixBufferReg << (8.U - suffixCountReg))(7, 0)
    postWriteStateReg := sOutput
    stateReg := sWrite
  }

  when(stateReg === sWrite) {
    payloadBytesReg(pendingByteAddressReg) := pendingByteDataReg
    stateReg := postWriteStateReg
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

/** Keeps baseline and sequential packers behind one atomic block contract. */
class SzpMagnitudePackStage(
    val maxBlockSize: Int = 64,
    val useSequential: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out = Decoupled(new SzpPackedBlock(maxBlockSize))
  })

  if (useSequential) {
    val impl = Module(new SzpMagnitudePackerSequential(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  } else {
    val impl = Module(new SzpMagnitudePacker(maxBlockSize))
    impl.io.in <> io.in
    io.out <> impl.io.out
  }
}

object EmitSzpMagnitudePackerSequential extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudePackerSequential(64),
    Array("--target-dir", "build/szp_magnitude_packer_sequential")
  )
}
