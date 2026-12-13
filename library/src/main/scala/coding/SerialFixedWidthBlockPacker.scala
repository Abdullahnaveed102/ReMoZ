/*
 * ReMoZ | coding | SerialFixedWidthBlockPacker
 *
 * - Input: in (OffsetBlock).
 * - Output: out (PackedBlock).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, PackedBlock}

/**
  * Timing-oriented fixed-width packer with the same semantic contract as
  * [[FixedWidthBlockPacker]].
  *
  * Codes are visited from the final lane and most-significant code bit toward
  * lane zero and bit zero. A constant one-bit shift then builds the exact
  * LSB-first payload without the baseline module's array of wide variable
  * shifts. The tradeoff is one cycle per encoded bit, which makes this variant
  * appropriate when routing pressure matters more than block latency.
  */
class SerialFixedWidthBlockPacker(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 1,
    "SerialFixedWidthBlockPacker sampleBits must be positive")
  require(maxBlockSize >= 1,
    "SerialFixedWidthBlockPacker maxBlockSize must be positive")

  private val maxPayloadBits = maxBlockSize * sampleBits
  private val laneBits = math.max(1, log2Ceil(maxBlockSize))
  private val codeBitBits = math.max(1, log2Ceil(sampleBits))
  private val sIdle :: sPack :: sFinalize :: Nil = Enum(3)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new PackedBlock(maxBlockSize, sampleBits))
  })

  val stateReg = RegInit(sIdle)
  val inputReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val codeBitIndexReg = RegInit(0.U(codeBitBits.W))
  val payloadReg = RegInit(0.U(maxPayloadBits.W))
  val resultReg = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val resultValidReg = RegInit(false.B)

  io.in.ready := stateReg === sIdle && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.in.fire) {
    val nBits = io.in.bits.tag.itemCount * io.in.bits.bitWidth
    val nBytes = (nBits + 7.U) >> 3
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SerialFixedWidthBlockPacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "SerialFixedWidthBlockPacker: bitWidth exceeds the sample representation")
    assert(nBits <= maxPayloadBits.U,
      "SerialFixedWidthBlockPacker: payload exceeds its elaborated capacity")
    for (index <- 0 until maxBlockSize) {
      when(index.U < io.in.bits.tag.itemCount) {
        assert((io.in.bits.offsets(index) >> io.in.bits.bitWidth) === 0.U,
          "SerialFixedWidthBlockPacker: code does not fit its bit width")
      }
    }

    inputReg := io.in.bits
    laneIndexReg := io.in.bits.tag.itemCount - 1.U
    codeBitIndexReg := Mux(
      io.in.bits.bitWidth === 0.U,
      0.U,
      io.in.bits.bitWidth - 1.U
    )
    payloadReg := 0.U
    resultReg.tag := io.in.bits.tag
    resultReg.base := io.in.bits.base
    resultReg.bitWidth := io.in.bits.bitWidth
    resultReg.nBits := nBits
    resultReg.nBytes := nBytes
    resultReg.payload := 0.U
    stateReg := Mux(io.in.bits.bitWidth === 0.U, sFinalize, sPack)
  }

  val selectedCode = inputReg.offsets(laneIndexReg)
  val selectedBit = (selectedCode >> codeBitIndexReg)(0)
  val shiftedPayload = if (maxPayloadBits == 1) {
    selectedBit
  } else {
    Cat(payloadReg(maxPayloadBits - 2, 0), selectedBit)
  }
  val finalCodeBit = codeBitIndexReg === 0.U
  val finalLane = laneIndexReg === 0.U

  when(stateReg === sPack) {
    payloadReg := shiftedPayload
    when(finalCodeBit) {
      codeBitIndexReg := inputReg.bitWidth - 1.U
      when(finalLane) {
        stateReg := sFinalize
      }.otherwise {
        laneIndexReg := laneIndexReg - 1.U
      }
    }.otherwise {
      codeBitIndexReg := codeBitIndexReg - 1.U
    }
  }

  when(stateReg === sFinalize) {
    resultReg.payload := payloadReg
    resultValidReg := true.B
    stateReg := sIdle
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}

object EmitSerialFixedWidthBlockPackerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SerialFixedWidthBlockPacker(sampleBits = 16, maxBlockSize = 64),
    Array("--target-dir", "build/serial_fixed_width_block_packer_uint16")
  )
}
