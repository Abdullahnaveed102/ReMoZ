/*
 * ReMoZ | szp | SzpMagnitudePacker
 *
 * - Input: in (SzpSignedBlock).
 * - Output: out (SzpPackedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs magnitudes in the exact two-region layout used by the local SZp C core.
  *
  * For width `8*k+r`, each magnitude contributes `k` little-endian bytes of
  * bits `r..`, followed by one shared MSB-first stream containing every value's
  * low `r` bits. This deliberately differs from the generic fixed-width packer.
  */
class SzpMagnitudePacker(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  private val payloadBits = maxBlockSize * 32
  private val payloadIndexBits = math.max(1, log2Ceil(payloadBits))
  private val payloadByteCountBits = log2Ceil(maxBlockSize * 4 + 1)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out = Decoupled(new SzpPackedBlock(maxBlockSize))
  })

  val fullBytes = io.in.bits.bitWidth >> 3
  val remainder = io.in.bits.bitWidth(2, 0)
  val upperContributions = for {
    index <- 0 until maxBlockSize
    byteIndex <- 0 until 4
  } yield {
    val active = index.U < io.in.bits.tag.itemCount && byteIndex.U < fullBytes
    val sourceShift = remainder + (byteIndex * 8).U
    val valueByte = (io.in.bits.magnitudes(index) >> sourceShift)(7, 0)
    val destinationByte = index.U * fullBytes + byteIndex.U
    val shifted = valueByte.pad(payloadBits) << (destinationByte << 3)
    Mux(active, shifted(payloadBits - 1, 0), 0.U(payloadBits.W))
  }
  val upperPayload = upperContributions.reduce(_ | _)

  val remainderContributions = for {
    index <- 0 until maxBlockSize
    bitIndex <- 0 until 7
  } yield {
    val active = index.U < io.in.bits.tag.itemCount && bitIndex.U < remainder
    val sourceShift = remainder - 1.U - bitIndex.U
    val sourceBit = (io.in.bits.magnitudes(index) >> sourceShift)(0)
    val sequenceIndex = index.U * remainder + bitIndex.U
    val destinationBit = Wire(UInt(payloadIndexBits.W))
    destinationBit := ((sequenceIndex >> 3) << 3) +
      (7.U - sequenceIndex(2, 0))
    Mux(active && sourceBit, UIntToOH(destinationBit, payloadBits),
      0.U(payloadBits.W))
  }
  val remainderPayload = remainderContributions.reduce(_ | _)
  val upperByteCountProduct = io.in.bits.tag.itemCount * fullBytes
  val upperByteCount = upperByteCountProduct(payloadByteCountBits - 1, 0)
  val combined = upperPayload | ((remainderPayload << (upperByteCount << 3))(payloadBits - 1, 0))
  val expectedBits = io.in.bits.tag.itemCount * io.in.bits.bitWidth
  val expectedBytes = (expectedBits + 7.U) >> 3

  io.out.valid                 := io.in.valid
  io.in.ready                  := io.out.ready
  io.out.bits.tag              := io.in.bits.tag
  io.out.bits.bitWidth         := io.in.bits.bitWidth
  io.out.bits.signBytes        := io.in.bits.signBytes
  io.out.bits.signPayload      := io.in.bits.signPayload
  io.out.bits.magnitudeBytes   := expectedBytes
  io.out.bits.magnitudePayload := Mux(io.in.bits.bitWidth === 0.U, 0.U, combined)

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpMagnitudePacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= 32.U,
      "SzpMagnitudePacker: bitWidth exceeds uint32")
    for (index <- 0 until maxBlockSize) {
      when(index.U < io.in.bits.tag.itemCount && io.in.bits.bitWidth < 32.U) {
        assert((io.in.bits.magnitudes(index) >> io.in.bits.bitWidth) === 0.U,
          "SzpMagnitudePacker: magnitude exceeds the declared bit width")
      }
    }
  }
}

object EmitSzpMagnitudePacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudePacker(64),
    Array("--target-dir", "build/szp_magnitude_packer")
  )
}
