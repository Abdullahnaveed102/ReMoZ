/*
 * ReMoZ | sz3 | Sz3StreamingHuffmanTreeParser
 *
 * - Inputs: cfg (Sz3HuffmanTreeParseConfig), in (ByteBeat).
 * - Outputs: info (HuffmanTreeFrameInfo), node (HuffmanDecodeNode), error (StreamStatus).
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Parses an SZ3 serialized Huffman tree into a narrow validated node stream.
  *
  * Unlike [[Sz3HuffmanTreeParser]], this timing-oriented implementation never
  * materializes the complete tree in register vectors. Left, right, and value
  * sections are written sequentially into narrow memories. Terminal bytes
  * assemble one packed node at a time, after which an iterative scan verifies
  * unique parents and leaf symbols before any node is published.
  *
  * The external byte format and malformed-stream policy are unchanged:
  * signed offset LE32, node count BE32, half-state count BE32, zero endian
  * marker, then L, R, C (LE32), and terminal arrays. Preorder children must
  * point forward and every non-root node must have exactly one parent.
  */
class Sz3StreamingHuffmanTreeParser(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16,
    val symbolBits: Int = Sz3IntConstants.QuantIndexBits
) extends Module {
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(frameIdBits >= 1)
  require(symbolBits >= 1 && symbolBits <= 31)

  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)
  private val memoryDepth = math.max(2, maxNodes)
  private val memoryAddressBits = log2Ceil(memoryDepth)
  private val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
  private val nodeCountBits = log2Ceil(maxNodes + 1)
  private val nodeDataBits = 1 + symbolBits + 2 * nodeIndexBits
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3HuffmanTreeParseConfig(
      maxFrameSymbols,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val info = Decoupled(new HuffmanTreeFrameInfo(
      maxFrameSymbols,
      maxNodes,
      frameIdBits
    ))
    val node = Decoupled(new HuffmanDecodeNode(symbolBits, maxNodes))
    val error = Valid(StreamStatus())
  })

  val Seq(
    sIdle,
    sOffset,
    sNodeCount,
    sHalfState,
    sMarker,
    sLeft,
    sRight,
    sValue,
    sTerminal,
    sAssembleNode,
    sCommitNode,
    sValidateTargetIssue,
    sValidateTargetCapture,
    sValidateScanIssue,
    sValidateScanCheck,
    sPublishInfo,
    sReplayIssue,
    sReplayOutput
  ) = Enum(18)
  val stateReg = RegInit(sIdle)

  val frameIdReg = Reg(UInt(frameIdBits.W))
  val symbolCountReg = Reg(UInt(symbolCountBits.W))
  val symbolOffsetReg = RegInit(0.U(32.W))
  val nodeCountReg = RegInit(0.U(nodeCountBits.W))
  val halfStateNumReg = RegInit(0.U(32.W))

  val fieldByteReg = RegInit(0.U(2.W))
  val headerAssembleReg = RegInit(0.U(32.W))
  val sectionIndexReg = RegInit(0.U(nodeIndexBits.W))
  val valueByteReg = RegInit(0.U(2.W))
  val valueAssembleReg = RegInit(0.U(32.W))
  val pendingTerminalReg = RegInit(false.B)
  val assembledLeftReg = RegInit(0.U(8.W))
  val assembledRightReg = RegInit(0.U(8.W))
  val assembledValueReg = RegInit(0.U(32.W))
  val leafCountReg = RegInit(0.U(nodeCountBits.W))

  val targetIndexReg = RegInit(0.U(nodeIndexBits.W))
  val targetNodeReg = RegInit(0.U(nodeDataBits.W))
  val scanIndexReg = RegInit(0.U(nodeIndexBits.W))
  val parentCountReg = RegInit(0.U(nodeCountBits.W))
  val duplicateLeafReg = RegInit(false.B)
  val replayIndexReg = RegInit(0.U(nodeIndexBits.W))

  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val leftMemory =
    Module(new ExplicitBlockRam1R1W(memoryDepth, 8))
  val rightMemory =
    Module(new ExplicitBlockRam1R1W(memoryDepth, 8))
  val valueMemory =
    Module(new ExplicitBlockRam1R1W(memoryDepth, 32))
  val nodeMemory =
    Module(new ExplicitBlockRam1R1W(memoryDepth, nodeDataBits))

  for (memory <- Seq(leftMemory, rightMemory, valueMemory, nodeMemory)) {
    memory.io.clock := clock
    memory.io.readEnable := false.B
    memory.io.readAddress := 0.U
    memory.io.writeEnable := false.B
    memory.io.writeAddress := 0.U
    memory.io.writeData := 0.U
  }

  val acceptingByte =
    stateReg === sOffset || stateReg === sNodeCount ||
      stateReg === sHalfState || stateReg === sMarker ||
      stateReg === sLeft || stateReg === sRight ||
      stateReg === sValue || stateReg === sTerminal

  io.cfg.ready := stateReg === sIdle
  io.in.ready := acceptingByte
  io.info.valid := stateReg === sPublishInfo
  io.info.bits.frameId := frameIdReg
  io.info.bits.symbolCount := symbolCountReg
  io.info.bits.nodeCount := nodeCountReg
  io.node.valid := stateReg === sReplayOutput
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  val replayTerminal = nodeMemory.io.readData(nodeDataBits - 1)
  val replaySymbol = nodeMemory.io.readData(
    2 * nodeIndexBits + symbolBits - 1,
    2 * nodeIndexBits
  )
  val replayLeft = nodeMemory.io.readData(
    2 * nodeIndexBits - 1,
    nodeIndexBits
  )
  val replayRight = nodeMemory.io.readData(nodeIndexBits - 1, 0)
  io.node.bits.index := replayIndexReg
  io.node.bits.terminal := replayTerminal
  io.node.bits.left := replayLeft
  io.node.bits.right := replayRight
  io.node.bits.symbol := replaySymbol
  io.node.bits.frameStart := replayIndexReg === 0.U
  io.node.bits.frameEnd := replayIndexReg === nodeCountReg - 1.U

  val cfgMalformed =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U

  when(io.cfg.fire) {
    when(cfgMalformed) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      symbolCountReg := io.cfg.bits.symbolCount
      symbolOffsetReg := 0.U
      nodeCountReg := 0.U
      halfStateNumReg := 0.U
      fieldByteReg := 0.U
      headerAssembleReg := 0.U
      sectionIndexReg := 0.U
      valueByteReg := 0.U
      valueAssembleReg := 0.U
      leafCountReg := 0.U
      stateReg := sOffset
    }
  }

  val byte = io.in.bits.data(7, 0)
  val expectedStart =
    stateReg === sOffset && fieldByteReg === 0.U
  val expectedEnd =
    stateReg === sTerminal &&
      sectionIndexReg === nodeCountReg - 1.U
  val commonByteMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd

  val nodeCountCompleted = (headerAssembleReg << 8) | byte
  val nodeCountByteMalformed =
    stateReg === sNodeCount && (
      (fieldByteReg =/= 3.U && byte =/= 0.U) ||
        (fieldByteReg === 3.U &&
          (nodeCountCompleted === 0.U ||
            nodeCountCompleted > maxNodes.U ||
            !nodeCountCompleted(0)))
    )
  val halfStateCompleted = (headerAssembleReg << 8) | byte
  val halfStateMalformed =
    stateReg === sHalfState && fieldByteReg === 3.U &&
      halfStateCompleted === 0.U
  val markerMalformed =
    stateReg === sMarker && byte =/= 0.U
  val terminalMalformed =
    stateReg === sTerminal && byte > 1.U
  val inputMalformed =
    commonByteMalformed || nodeCountByteMalformed ||
      halfStateMalformed || markerMalformed || terminalMalformed

  when(io.in.fire) {
    when(inputMalformed) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      switch(stateReg) {
        is(sOffset) {
          symbolOffsetReg :=
            symbolOffsetReg | (byte << (fieldByteReg << 3))
          when(fieldByteReg === 3.U) {
            fieldByteReg := 0.U
            headerAssembleReg := 0.U
            stateReg := sNodeCount
          }.otherwise {
            fieldByteReg := fieldByteReg + 1.U
          }
        }

        is(sNodeCount) {
          headerAssembleReg := nodeCountCompleted
          when(fieldByteReg === 3.U) {
            nodeCountReg := nodeCountCompleted(nodeCountBits - 1, 0)
            fieldByteReg := 0.U
            headerAssembleReg := 0.U
            stateReg := sHalfState
          }.otherwise {
            fieldByteReg := fieldByteReg + 1.U
          }
        }

        is(sHalfState) {
          headerAssembleReg := halfStateCompleted
          when(fieldByteReg === 3.U) {
            halfStateNumReg := halfStateCompleted
            fieldByteReg := 0.U
            headerAssembleReg := 0.U
            stateReg := sMarker
          }.otherwise {
            fieldByteReg := fieldByteReg + 1.U
          }
        }

        is(sMarker) {
          sectionIndexReg := 0.U
          stateReg := sLeft
        }

        is(sLeft) {
          leftMemory.io.writeEnable := true.B
          leftMemory.io.writeAddress :=
            sectionIndexReg.pad(memoryAddressBits)
          leftMemory.io.writeData := byte
          when(sectionIndexReg === nodeCountReg - 1.U) {
            sectionIndexReg := 0.U
            stateReg := sRight
          }.otherwise {
            sectionIndexReg := sectionIndexReg + 1.U
          }
        }

        is(sRight) {
          rightMemory.io.writeEnable := true.B
          rightMemory.io.writeAddress :=
            sectionIndexReg.pad(memoryAddressBits)
          rightMemory.io.writeData := byte
          when(sectionIndexReg === nodeCountReg - 1.U) {
            sectionIndexReg := 0.U
            valueByteReg := 0.U
            valueAssembleReg := 0.U
            stateReg := sValue
          }.otherwise {
            sectionIndexReg := sectionIndexReg + 1.U
          }
        }

        is(sValue) {
          val assembled =
            valueAssembleReg | (byte << (valueByteReg << 3))
          valueAssembleReg := assembled
          when(valueByteReg === 3.U) {
            valueMemory.io.writeEnable := true.B
            valueMemory.io.writeAddress :=
              sectionIndexReg.pad(memoryAddressBits)
            valueMemory.io.writeData := assembled
            valueByteReg := 0.U
            valueAssembleReg := 0.U
            when(sectionIndexReg === nodeCountReg - 1.U) {
              sectionIndexReg := 0.U
              stateReg := sTerminal
            }.otherwise {
              sectionIndexReg := sectionIndexReg + 1.U
            }
          }.otherwise {
            valueByteReg := valueByteReg + 1.U
          }
        }

        is(sTerminal) {
          pendingTerminalReg := byte(0)
          leftMemory.io.readEnable := true.B
          leftMemory.io.readAddress :=
            sectionIndexReg.pad(memoryAddressBits)
          rightMemory.io.readEnable := true.B
          rightMemory.io.readAddress :=
            sectionIndexReg.pad(memoryAddressBits)
          valueMemory.io.readEnable := true.B
          valueMemory.io.readAddress :=
            sectionIndexReg.pad(memoryAddressBits)
          stateReg := sAssembleNode
        }
      }
    }
  }

  val assembledLeft = assembledLeftReg
  val assembledRight = assembledRightReg
  val assembledValue = assembledValueReg
  val stateNumWide = Cat(halfStateNumReg, 0.U(1.W))
  val restoredSymbolWide =
    Cat(0.U(1.W), symbolOffsetReg) +
      Cat(0.U(1.W), assembledValue)
  val leafNodeValid =
    assembledLeft === 0.U && assembledRight === 0.U &&
      Cat(0.U(1.W), assembledValue) < stateNumWide &&
      restoredSymbolWide < (BigInt(1) << symbolBits).U(33.W)
  val internalNodeValid =
    assembledValue === 0.U &&
      assembledLeft < nodeCountReg &&
      assembledRight < nodeCountReg &&
      assembledLeft > sectionIndexReg &&
      assembledRight > sectionIndexReg
  val rootShapeValid = Mux(
    sectionIndexReg === 0.U,
    pendingTerminalReg === (nodeCountReg === 1.U),
    true.B
  )
  val assembledNodeValid =
    rootShapeValid &&
      Mux(pendingTerminalReg, leafNodeValid, internalNodeValid)
  val leafCountNext =
    leafCountReg + pendingTerminalReg.asUInt
  val finalLeafCountValid =
    (leafCountNext << 1) === nodeCountReg +& 1.U
  val finalTerminal =
    sectionIndexReg === nodeCountReg - 1.U

  when(stateReg === sAssembleNode) {
    // Cut the BRAM-read-to-BRAM-write path. The following commit cycle keeps
    // the exact validation and serialized-tree semantics while adding one
    // internal cycle per node.
    assembledLeftReg := leftMemory.io.readData
    assembledRightReg := rightMemory.io.readData
    assembledValueReg := valueMemory.io.readData
    stateReg := sCommitNode
  }

  when(stateReg === sCommitNode) {
    when(!assembledNodeValid ||
        (finalTerminal && !finalLeafCountValid)) {
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      nodeMemory.io.writeEnable := true.B
      nodeMemory.io.writeAddress :=
        sectionIndexReg.pad(memoryAddressBits)
      nodeMemory.io.writeData := Cat(
        pendingTerminalReg,
        Mux(
          pendingTerminalReg,
          restoredSymbolWide(symbolBits - 1, 0),
          0.U(symbolBits.W)
        ),
        assembledLeft(nodeIndexBits - 1, 0),
        assembledRight(nodeIndexBits - 1, 0)
      )
      leafCountReg := leafCountNext

      when(finalTerminal) {
        targetIndexReg := 0.U
        stateReg := sValidateTargetIssue
      }.otherwise {
        sectionIndexReg := sectionIndexReg + 1.U
        stateReg := sTerminal
      }
    }
  }

  when(stateReg === sValidateTargetIssue) {
    nodeMemory.io.readEnable := true.B
    nodeMemory.io.readAddress :=
      targetIndexReg.pad(memoryAddressBits)
    stateReg := sValidateTargetCapture
  }

  when(stateReg === sValidateTargetCapture) {
    targetNodeReg := nodeMemory.io.readData
    scanIndexReg := 0.U
    parentCountReg := 0.U
    duplicateLeafReg := false.B
    stateReg := sValidateScanIssue
  }

  when(stateReg === sValidateScanIssue) {
    nodeMemory.io.readEnable := true.B
    nodeMemory.io.readAddress :=
      scanIndexReg.pad(memoryAddressBits)
    stateReg := sValidateScanCheck
  }

  val targetTerminal = targetNodeReg(nodeDataBits - 1)
  val targetSymbol = targetNodeReg(
    2 * nodeIndexBits + symbolBits - 1,
    2 * nodeIndexBits
  )
  val scanTerminal = nodeMemory.io.readData(nodeDataBits - 1)
  val scanSymbol = nodeMemory.io.readData(
    2 * nodeIndexBits + symbolBits - 1,
    2 * nodeIndexBits
  )
  val scanLeft = nodeMemory.io.readData(
    2 * nodeIndexBits - 1,
    nodeIndexBits
  )
  val scanRight = nodeMemory.io.readData(nodeIndexBits - 1, 0)
  val parentMatch =
    !scanTerminal &&
      (scanLeft === targetIndexReg ||
        scanRight === targetIndexReg)
  val parentCountNext =
    parentCountReg + parentMatch.asUInt
  val duplicateLeafNext =
    duplicateLeafReg ||
      (targetTerminal && scanTerminal &&
        scanIndexReg < targetIndexReg &&
        scanSymbol === targetSymbol)
  val finalScan =
    scanIndexReg === nodeCountReg - 1.U
  val parentCountValid = Mux(
    targetIndexReg === 0.U,
    parentCountNext === 0.U,
    parentCountNext === 1.U
  )
  val finalTarget =
    targetIndexReg === nodeCountReg - 1.U

  when(stateReg === sValidateScanCheck) {
    when(finalScan) {
      when(!parentCountValid || duplicateLeafNext) {
        stateReg := sIdle
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.elsewhen(finalTarget) {
        stateReg := sPublishInfo
      }.otherwise {
        targetIndexReg := targetIndexReg + 1.U
        stateReg := sValidateTargetIssue
      }
    }.otherwise {
      parentCountReg := parentCountNext
      duplicateLeafReg := duplicateLeafNext
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sValidateScanIssue
    }
  }

  when(io.info.fire) {
    replayIndexReg := 0.U
    stateReg := sReplayIssue
  }

  when(stateReg === sReplayIssue) {
    nodeMemory.io.readEnable := true.B
    nodeMemory.io.readAddress :=
      replayIndexReg.pad(memoryAddressBits)
    stateReg := sReplayOutput
  }

  when(io.node.fire) {
    when(replayIndexReg === nodeCountReg - 1.U) {
      stateReg := sIdle
    }.otherwise {
      replayIndexReg := replayIndexReg + 1.U
      stateReg := sReplayIssue
    }
  }
}

object EmitSz3StreamingHuffmanTreeParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StreamingHuffmanTreeParser(64, 16),
    Array("--target-dir", "build/sz3_streaming_huffman_tree_parser")
  )
}

