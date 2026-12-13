/*
 * ReMoZ | coding | HuffmanTreeMsbByteDecoder
 *
 * - Inputs: cfg (HuffmanTreeDecodeConfig), node (HuffmanDecodeNode), in (ByteBeat).
 * - Outputs: out (EntropySymbolBeat), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Decodes MSB-first bytes by walking a streamed binary prefix tree.
  *
  * A format adapter first supplies a narrow frame command followed by preorder
  * nodes. Nodes are checked and written one per cycle into registered-read
  * memory. Entropy decoding then follows one child per bit, avoiding the wide
  * all-codeword comparison and variable-shift cone of a parallel codebook
  * decoder. The extra cycle per tree edge is an intentional area/frequency
  * tradeoff for bounded hardware compression pipelines.
  *
  * The input tree must already have format-specific checks such as unique leaf
  * symbols and unique parents. This boundary independently enforces ordering,
  * full-binary node count, canonical node fields, byte framing, exact decoded
  * symbol count, and zero padding after the final symbol.
  */
class HuffmanTreeMsbByteDecoder(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxNodes: Int,
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxNodes >= 1)
  require(maxBytes >= 1)
  require(frameIdBits >= 1)

  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val nodeCountBits = log2Ceil(maxNodes + 1)
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val byteCountBits = log2Ceil(maxBytes + 1)
  private val bitCountBits = log2Ceil(maxBytes * 8 + 1)
  private val memoryDepth = math.max(2, maxNodes)
  private val memoryAddressBits = log2Ceil(memoryDepth)
  private val nodeDataBits = 1 + symbolBits + 2 * nodeIndexBits

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new HuffmanTreeDecodeConfig(
      maxFrameSymbols,
      maxNodes,
      maxBytes,
      frameIdBits
    )))
    val node = Flipped(Decoupled(
      new HuffmanDecodeNode(symbolBits, maxNodes)
    ))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sLoad :: sDecode :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val configReg = Reg(new HuffmanTreeDecodeConfig(
    maxFrameSymbols,
    maxNodes,
    maxBytes,
    frameIdBits
  ))
  val loadIndexReg = RegInit(0.U(nodeIndexBits.W))
  val leafCountReg = RegInit(0.U(nodeCountBits.W))

  val rootTerminalReg = RegInit(false.B)
  val rootLeftReg = RegInit(0.U(nodeIndexBits.W))
  val rootRightReg = RegInit(0.U(nodeIndexBits.W))
  val rootSymbolReg = RegInit(0.U(symbolBits.W))
  val currentLeftReg = RegInit(0.U(nodeIndexBits.W))
  val currentRightReg = RegInit(0.U(nodeIndexBits.W))

  val acceptedBytesReg = RegInit(0.U(byteCountBits.W))
  val consumedBitsReg = RegInit(0.U(bitCountBits.W))
  val decodedCountReg = RegInit(0.U(symbolCountBits.W))
  val byteReg = RegInit(0.U(8.W))
  val byteFinalReg = RegInit(false.B)
  val bitIndexReg = RegInit(0.U(3.W))
  val byteActiveReg = RegInit(false.B)

  val responsePendingReg = RegInit(false.B)
  val pendingFinalByteReg = RegInit(false.B)
  val pendingLastPhysicalBitReg = RegInit(false.B)
  val pendingPaddingNonZeroReg = RegInit(false.B)
  val pendingAtExactEndReg = RegInit(false.B)

  val outReg = Reg(new EntropySymbolBeat(symbolBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val memory = Module(new ExplicitBlockRam1R1W(
    memoryDepth,
    nodeDataBits
  ))
  memory.io.clock := clock
  memory.io.writeEnable := false.B
  memory.io.writeAddress := 0.U
  memory.io.writeData := 0.U
  memory.io.readEnable := false.B
  memory.io.readAddress := 0.U

  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.node.ready := stateReg === sLoad
  io.in.ready := stateReg === sDecode && !byteActiveReg &&
    !responsePendingReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  val configuredBitBytes =
    (io.cfg.bits.bitCount.pad(bitCountBits + 1) + 7.U) >> 3
  val exactBitCountValid =
    io.cfg.bits.bitCount === 0.U ||
      (io.cfg.bits.bitCount >= io.cfg.bits.symbolCount &&
        io.cfg.bits.bitCount <= (maxBytes * 8).U &&
        configuredBitBytes === io.cfg.bits.byteCount)
  val incomingConfigValid =
    io.cfg.bits.symbolCount =/= 0.U &&
      io.cfg.bits.symbolCount <= maxFrameSymbols.U &&
      io.cfg.bits.nodeCount =/= 0.U &&
      io.cfg.bits.nodeCount <= maxNodes.U &&
      io.cfg.bits.nodeCount(0) &&
      io.cfg.bits.byteCount =/= 0.U &&
      io.cfg.bits.byteCount <= maxBytes.U && exactBitCountValid

  when(io.cfg.fire) {
    when(!incomingConfigValid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.cfg.bits
      loadIndexReg := 0.U
      leafCountReg := 0.U
      acceptedBytesReg := 0.U
      consumedBitsReg := 0.U
      decodedCountReg := 0.U
      byteActiveReg := false.B
      responsePendingReg := false.B
      stateReg := sLoad
    }
  }

  val expectedNodeEnd =
    loadIndexReg === configReg.nodeCount - 1.U
  val nodeLeafValid =
    io.node.bits.left === 0.U && io.node.bits.right === 0.U
  val nodeInternalValid =
    io.node.bits.symbol === 0.U &&
      io.node.bits.left < configReg.nodeCount &&
      io.node.bits.right < configReg.nodeCount &&
      io.node.bits.left > loadIndexReg &&
      io.node.bits.right > loadIndexReg
  val rootShapeValid = Mux(
    loadIndexReg === 0.U,
    io.node.bits.terminal === (configReg.nodeCount === 1.U),
    true.B
  )
  val nodeMalformed =
    io.node.bits.index =/= loadIndexReg ||
      io.node.bits.frameStart =/= (loadIndexReg === 0.U) ||
      io.node.bits.frameEnd =/= expectedNodeEnd ||
      !rootShapeValid ||
      !Mux(io.node.bits.terminal, nodeLeafValid, nodeInternalValid)
  val leafCountNext = leafCountReg + io.node.bits.terminal.asUInt
  val finalLeafCountValid =
    (leafCountNext << 1) === configReg.nodeCount +& 1.U

  when(io.node.fire) {
    when(nodeMalformed || (expectedNodeEnd && !finalLeafCountValid)) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      memory.io.writeEnable := true.B
      memory.io.writeAddress := io.node.bits.index.pad(memoryAddressBits)
      memory.io.writeData := Cat(
        io.node.bits.terminal,
        io.node.bits.symbol,
        io.node.bits.left,
        io.node.bits.right
      )
      leafCountReg := leafCountNext

      when(loadIndexReg === 0.U) {
        rootTerminalReg := io.node.bits.terminal
        rootLeftReg := io.node.bits.left
        rootRightReg := io.node.bits.right
        rootSymbolReg := io.node.bits.symbol
      }

      when(expectedNodeEnd) {
        currentLeftReg := rootLeftReg
        currentRightReg := rootRightReg
        when(configReg.nodeCount === 1.U) {
          rootTerminalReg := io.node.bits.terminal
          rootSymbolReg := io.node.bits.symbol
        }
        stateReg := sDecode
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  val expectedByteStart = acceptedBytesReg === 0.U
  val expectedByteEnd =
    acceptedBytesReg + 1.U === configReg.byteCount
  val byteMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedByteStart ||
      io.in.bits.frameEnd =/= expectedByteEnd

  when(io.in.fire) {
    when(byteMalformed) {
      stateReg := sIdle
      byteActiveReg := false.B
      responsePendingReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      byteReg := io.in.bits.data(7, 0)
      byteFinalReg := io.in.bits.frameEnd
      bitIndexReg := 0.U
      byteActiveReg := true.B
      acceptedBytesReg := acceptedBytesReg + 1.U
    }
  }

  val currentBit = byteReg(7.U - bitIndexReg)
  val consumedBitsNext = consumedBitsReg + 1.U
  val exactBitCountEnabled = configReg.bitCount =/= 0.U
  val atExactEnd =
    exactBitCountEnabled && consumedBitsNext === configReg.bitCount
  val pastExactEnd =
    exactBitCountEnabled && consumedBitsReg >= configReg.bitCount
  val bitsAfterCurrent = 7.U - bitIndexReg
  val paddingMaskWide =
    (1.U(9.W) << bitsAfterCurrent) - 1.U
  val paddingNonZero =
    (byteReg & paddingMaskWide(7, 0)).orR
  val lastPhysicalBit = byteFinalReg && bitIndexReg === 7.U

  val issueTreeRead =
    stateReg === sDecode && byteActiveReg &&
      !rootTerminalReg && !responsePendingReg && !outValidReg
  val selectedChild = Mux(currentBit, currentRightReg, currentLeftReg)

  when(issueTreeRead) {
    when(pastExactEnd) {
      stateReg := sIdle
      byteActiveReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      memory.io.readEnable := true.B
      memory.io.readAddress := selectedChild.pad(memoryAddressBits)
      responsePendingReg := true.B
      pendingFinalByteReg := byteFinalReg
      pendingLastPhysicalBitReg := lastPhysicalBit
      pendingPaddingNonZeroReg := paddingNonZero
      pendingAtExactEndReg := atExactEnd
      consumedBitsReg := consumedBitsNext
      when(bitIndexReg === 7.U) {
        bitIndexReg := 0.U
        byteActiveReg := false.B
      }.otherwise {
        bitIndexReg := bitIndexReg + 1.U
      }
    }
  }

  val responseRight = memory.io.readData(nodeIndexBits - 1, 0)
  val responseLeft = memory.io.readData(
    2 * nodeIndexBits - 1,
    nodeIndexBits
  )
  val responseSymbol = memory.io.readData(
    2 * nodeIndexBits + symbolBits - 1,
    2 * nodeIndexBits
  )
  val responseTerminal = memory.io.readData(nodeDataBits - 1)
  val decodedCountNext = decodedCountReg + 1.U
  val finalSymbol = decodedCountNext === configReg.symbolCount

  when(responsePendingReg) {
    responsePendingReg := false.B
    when(responseTerminal) {
      val finalMalformed = finalSymbol &&
        (!pendingFinalByteReg || pendingPaddingNonZeroReg ||
          (exactBitCountEnabled && !pendingAtExactEndReg))
      val earlyPhysicalEnd =
        !finalSymbol && pendingLastPhysicalBitReg
      val earlyDeclaredEnd =
        !finalSymbol && pendingAtExactEndReg
      when(finalMalformed || earlyPhysicalEnd || earlyDeclaredEnd) {
        stateReg := sIdle
        byteActiveReg := false.B
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.otherwise {
        outReg.symbol := responseSymbol
        outReg.frameStart := decodedCountReg === 0.U
        outReg.frameEnd := finalSymbol
        outValidReg := true.B
        decodedCountReg := decodedCountNext
        currentLeftReg := rootLeftReg
        currentRightReg := rootRightReg
        when(finalSymbol) {
          byteActiveReg := false.B
        }
      }
    }.otherwise {
      when(pendingLastPhysicalBitReg || pendingAtExactEndReg) {
        stateReg := sIdle
        byteActiveReg := false.B
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.otherwise {
        currentLeftReg := responseLeft
        currentRightReg := responseRight
      }
    }
  }

  // A one-symbol alphabet uses the canonical one-bit zero code. Handle that
  // case without issuing a memory read for the root leaf.
  val consumeRootLeaf =
    stateReg === sDecode && byteActiveReg && rootTerminalReg &&
      !responsePendingReg && !outValidReg
  when(consumeRootLeaf) {
    val oneSymbolFinal = decodedCountNext === configReg.symbolCount
    val finalMalformed = oneSymbolFinal &&
      (!byteFinalReg || paddingNonZero ||
        (exactBitCountEnabled && !atExactEnd))
    val earlyPhysicalEnd = !oneSymbolFinal && lastPhysicalBit
    val earlyDeclaredEnd = !oneSymbolFinal && atExactEnd
    when(currentBit || pastExactEnd || finalMalformed ||
        earlyPhysicalEnd || earlyDeclaredEnd) {
      stateReg := sIdle
      byteActiveReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      consumedBitsReg := consumedBitsNext
      outReg.symbol := rootSymbolReg
      outReg.frameStart := decodedCountReg === 0.U
      outReg.frameEnd := oneSymbolFinal
      outValidReg := true.B
      decodedCountReg := decodedCountNext
      when(oneSymbolFinal || bitIndexReg === 7.U) {
        byteActiveReg := false.B
        bitIndexReg := 0.U
      }.otherwise {
        bitIndexReg := bitIndexReg + 1.U
      }
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(io.out.bits.frameEnd) {
      stateReg := sIdle
      byteActiveReg := false.B
      responsePendingReg := false.B
    }
  }
}

object EmitHuffmanTreeMsbByteDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HuffmanTreeMsbByteDecoder(16, 64, 31, 128),
    Array("--target-dir", "build/huffman_tree_msb_byte_decoder")
  )
}

