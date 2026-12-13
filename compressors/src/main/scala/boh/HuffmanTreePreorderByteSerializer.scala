/*
 * ReMoZ | boh | HuffmanTreePreorderByteSerializer
 *
 * - Input: in (HuffmanTreePreorderBeat).
 * - Outputs: out (ByteBeat), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.formats.blockoffsethuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts an addressed preorder-node stream into a compact Huffman tree.
  *
  * Every node emits a one-byte tag (`0` internal, `1` leaf); a leaf then emits
  * its symbol in little-endian `sampleBits` width. The module retains only one
  * node and validates sequential visit indices, exact frame markers, node
  * shape, and symbol padding before publishing bytes. Traversal/reachability
  * validation remains the responsibility of the addressed preorder client.
  */
class HuffmanTreePreorderByteSerializer(
    val symbolBits: Int,
    val sampleBits: Int,
    val maxCodeEntries: Int
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(symbolBits >= 1 && symbolBits <= sampleBits)
  require(maxCodeEntries >= 2)

  private val SampleBytes = sampleBits / 8
  private val MaxNodes = 2 * maxCodeEntries - 1
  private val NodeIndexBits = math.max(1, log2Ceil(MaxNodes))
  private val SymbolByteBits = math.max(1, log2Ceil(SampleBytes))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new HuffmanTreePreorderBeat(symbolBits, maxCodeEntries)
    ))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val sIdle :: sTag :: sSymbol :: Nil = Enum(3)
  private val stateReg = RegInit(sIdle)
  private val nodeReg = Reg(new HuffmanTreePreorderBeat(
    symbolBits, maxCodeEntries
  ))
  private val expectedVisitReg = RegInit(0.U(NodeIndexBits.W))
  private val symbolByteReg = RegInit(0.U(SymbolByteBits.W))
  private val errorValidReg = RegInit(false.B)

  private val inputLeafValid =
    io.in.bits.node.terminal &&
      !io.in.bits.node.leftValid && !io.in.bits.node.rightValid
  private val inputInternalValid =
    !io.in.bits.node.terminal && io.in.bits.node.symbol === 0.U &&
      io.in.bits.node.leftValid && io.in.bits.node.rightValid &&
      io.in.bits.node.leftIndex =/= io.in.bits.node.rightIndex
  private val inputShapeValid = Mux(
    io.in.bits.node.terminal, inputLeafValid, inputInternalValid
  )
  private val inputInvalid =
    io.in.bits.visitIndex =/= expectedVisitReg ||
      io.in.bits.frameStart =/= (expectedVisitReg === 0.U) ||
      !inputShapeValid ||
      (!io.in.bits.node.terminal && io.in.bits.frameEnd)

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sTag || stateReg === sSymbol
  io.out.bits.data := Mux(
    stateReg === sTag,
    nodeReg.node.terminal.asUInt,
    (nodeReg.node.symbol.pad(sampleBits) >> (symbolByteReg << 3))(7, 0)
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sTag && nodeReg.frameStart
  io.out.bits.frameEnd :=
    stateReg === sSymbol && nodeReg.frameEnd &&
      symbolByteReg === (SampleBytes - 1).U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.busy := stateReg =/= sIdle || expectedVisitReg =/= 0.U
  errorValidReg := false.B

  when(io.in.fire) {
    when(inputInvalid) {
      expectedVisitReg := 0.U
      errorValidReg := true.B
    }.otherwise {
      nodeReg := io.in.bits
      symbolByteReg := 0.U
      stateReg := sTag
    }
  }

  when(io.out.fire && stateReg === sTag) {
    when(nodeReg.node.terminal) {
      stateReg := sSymbol
    }.otherwise {
      expectedVisitReg := expectedVisitReg + 1.U
      stateReg := sIdle
    }
  }

  when(io.out.fire && stateReg === sSymbol) {
    when(symbolByteReg === (SampleBytes - 1).U) {
      stateReg := sIdle
      symbolByteReg := 0.U
      when(nodeReg.frameEnd) {
        expectedVisitReg := 0.U
      }.otherwise {
        expectedVisitReg := expectedVisitReg + 1.U
      }
    }.otherwise {
      symbolByteReg := symbolByteReg + 1.U
    }
  }
}
