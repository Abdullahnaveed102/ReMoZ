/*
 * ReMoZ | characterization | MissingPublicTypeCharacterization
 *
 * - Inputs: readEnable, readAddress, writeEnable, writeAddress, writeData.
 * - Outputs: readData (UInt), readValid (Bool).
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.infrastructure._
import modularhwcomp.quantization._

/**
  * Registered measurement boundary for the public explicit RAM service.
  *
  * Addresses/enables/data cross one ingress register before the unmodified
  * memory. Its synchronous read crosses one egress register before observation.
  * Thus an external read request produces readValid and readData three rising
  * edges later: ingress, intrinsic memory read, egress. Writes take two edges.
  * This measures real register-to-memory and memory-to-register paths rather
  * than an unconstrained input/output-only RAM path. The two boundary stages
  * and their resource cost belong to this harness, not the public module.
  * Same-address simultaneous reads/writes remain outside the RAM contract.
  */
class ExplicitBlockRam1R1WRegisteredBoundary(
    val depth: Int = 4096,
    val dataBits: Int = 32
) extends Module {
  private val addressBits = log2Ceil(depth)
  val io = IO(new Bundle {
    val readEnable = Input(Bool())
    val readAddress = Input(UInt(addressBits.W))
    val readData = Output(UInt(dataBits.W))
    val readValid = Output(Bool())
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(UInt(dataBits.W))
  })

  private val memory = Module(new ExplicitBlockRam1R1WModule(depth, dataBits))
  private val readEnableReg = RegNext(io.readEnable, false.B)
  private val writeEnableReg = RegNext(io.writeEnable, false.B)
  private val readAddressReg = RegEnable(io.readAddress, io.readEnable)
  private val writeAddressReg = RegEnable(io.writeAddress, io.writeEnable)
  private val writeDataReg = RegEnable(io.writeData, io.writeEnable)
  memory.io.readEnable := readEnableReg
  memory.io.readAddress := readAddressReg
  memory.io.writeEnable := writeEnableReg
  memory.io.writeAddress := writeAddressReg
  memory.io.writeData := writeDataReg

  private val readPendingReg = RegNext(readEnableReg, false.B)
  io.readValid := RegNext(readPendingReg, false.B)
  io.readData := RegEnable(memory.io.readData, readPendingReg)

  when(io.readEnable) {
    assert(io.readAddress < depth.U, "RAM boundary: read address outside depth")
  }
  when(io.writeEnable) {
    assert(io.writeAddress < depth.U, "RAM boundary: write address outside depth")
  }
  when(io.readEnable && io.writeEnable) {
    assert(io.readAddress =/= io.writeAddress,
      "RAM boundary: same-address read/write is outside the public contract")
  }
}

/** Exact selected points for the ten types lacking an E02 standalone matrix. */
private object MissingPublicTypeEmit {
  def apply(gen: => RawModule, target: String): Unit =
    (new chisel3.stage.ChiselStage).emitVerilog(
      gen, Array("--target-dir", s"build/e02_missing10/$target"))
}

object EmitE02BlockDeltaZigZagDecoderUInt16x64 extends App {
  MissingPublicTypeEmit(new BlockDeltaZigZagDecoder(16, 64, signedData = false),
    "block_delta_zigzag_decoder_uint16x64")
}
object EmitE02ExplicitBlockRam1R1W4096x32 extends App {
  MissingPublicTypeEmit(new ExplicitBlockRam1R1WRegisteredBoundary(4096, 32),
    "explicit_block_ram_1r1w_4096x32_registered")
}
object EmitE02FramePassThrough4 extends App {
  MissingPublicTypeEmit(new FramePassThrough(4, 1), "frame_pass_through4")
}
object EmitE02MsbByteToEntropyBit131072 extends App {
  MissingPublicTypeEmit(new MsbByteToEntropyBit(131072), "msb_byte_to_entropy_bit131072")
}
object EmitE02SerialFixedWidthBlockPackerUInt16x64 extends App {
  MissingPublicTypeEmit(new SerialFixedWidthBlockPacker(16, 64),
    "serial_fixed_width_block_packer_uint16x64")
}
object EmitE02ZeroAnchorBlockQuantizerUInt16x64 extends App {
  MissingPublicTypeEmit(new ZeroAnchorBlockQuantizer(16, 64, 8),
    "zero_anchor_block_quantizer_uint16x64")
}
object EmitE02ZeroAnchorBlockDequantizerUInt16x64 extends App {
  MissingPublicTypeEmit(new ZeroAnchorBlockDequantizer(16, 64, 8),
    "zero_anchor_block_dequantizer_uint16x64")
}
object EmitE02ZeroBitmapCompactorUInt16x64 extends App {
  MissingPublicTypeEmit(new ZeroBitmapCompactor(16, 64), "zero_bitmap_compactor_uint16x64")
}
object EmitE02ZeroBitmapJoinerUInt16x64 extends App {
  MissingPublicTypeEmit(new ZeroBitmapJoiner(16, 64), "zero_bitmap_joiner_uint16x64")
}
object EmitE02ZeroBitmapSplitterUInt16x64 extends App {
  MissingPublicTypeEmit(new ZeroBitmapSplitter(16, 64), "zero_bitmap_splitter_uint16x64")
}
