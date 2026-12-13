/*
 * ReMoZ | adapters | LsbBitReservoirReader
 *
 * - Inputs: in (LsbBitWord), request (LsbBitReadRequest).
 * - Outputs: out (LsbBitReadResponse), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Request-driven inverse of the fixed-word LSB-first reservoir writer.
  *
  * A bounded multiword buffer serves fields that cross any number of physical
  * word boundaries. In particular, `maxReadBits` may exceed `wordBits`; this
  * permits the byte-fed `(64, 8)` instance to recover one UInt64 field from as
  * many as nine physical bytes without introducing byte-alignment padding.
  * Normal requests return one bounded low-order field. A zero-count finish
  * request validates that the final word has arrived, no complete extra word
  * remains, and every unused terminal bit is zero before acknowledging frame
  * end.
  */
class LsbBitReservoirReader(
    val maxReadBits: Int = 64,
    val wordBits: Int = 64
) extends Module {
  require(maxReadBits >= 1)
  require(wordBits >= 1)
  require(
    BigInt(maxReadBits) + BigInt(wordBits) <= Int.MaxValue - 1,
    "LSB reader wide reservoir exceeds the safe +1 counter range"
  )
  require(
    BigInt(wordBits) * 2 <= Int.MaxValue - 1,
    "LSB reader two-word minimum exceeds the safe +1 counter range"
  )

  // Preserve the original two-word buffering for narrow readers while giving
  // a wide request enough capacity for one complete field plus the next input
  // word. The latter guarantees progress when a request crosses a byte/word
  // boundary and the producer is simultaneously presenting another word.
  private val capacityBits = math.max(
    2 * wordBits,
    maxReadBits + wordBits
  )
  private val countBits = log2Ceil(capacityBits + 1)

  val io = IO(new Bundle {
    val in      = Flipped(Decoupled(new LsbBitWord(wordBits)))
    val request = Flipped(Decoupled(new LsbBitReadRequest(maxReadBits)))
    val out     = Decoupled(new LsbBitReadResponse(maxReadBits))
    val error   = Valid(StreamStatus())
  })

  val bufferReg = RegInit(0.U(capacityBits.W))
  val bitCountReg = RegInit(0.U(countBits.W))
  val frameOpenReg = RegInit(false.B)
  val lastWordSeenReg = RegInit(false.B)
  val responseReg = Reg(new LsbBitReadResponse(maxReadBits))
  val responseValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val canAcceptWord = !responseValidReg && !lastWordSeenReg &&
    bitCountReg <= (capacityBits - wordBits).U
  val takingWord = io.in.valid && canAcceptWord
  val requestCount = io.request.bits.bitCount
  val normalRequestCountInvalid = requestCount === 0.U ||
    requestCount > maxReadBits.U
  val finishRequestCountInvalid = requestCount =/= 0.U
  val requestStructurallyInvalid = Mux(
    io.request.bits.finishFrame,
    finishRequestCountInvalid,
    normalRequestCountInvalid
  )
  val requestCountAvailable = bitCountReg >= requestCount
  val requestCanComplete = requestStructurallyInvalid || Mux(
    io.request.bits.finishFrame,
    lastWordSeenReg,
    requestCountAvailable || lastWordSeenReg
  )

  io.in.ready := canAcceptWord
  io.request.ready := !takingWord && !responseValidReg && requestCanComplete
  io.out.valid := responseValidReg
  io.out.bits := responseReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  val paddedWord = Cat(
    0.U((capacityBits - wordBits).W),
    io.in.bits.data
  )
  val appendedBuffer = bufferReg | (paddedWord << bitCountReg)
  val appendedCount = bitCountReg +& io.in.bits.validBits
  val inputCountInvalid = io.in.bits.validBits === 0.U ||
    io.in.bits.validBits > wordBits.U
  val inputPaddingInvalid =
    (io.in.bits.data >> io.in.bits.validBits).orR
  val inputMarkerInvalid = Mux(
    frameOpenReg,
    io.in.bits.frameStart,
    !io.in.bits.frameStart
  )
  val inputPartialInvalid =
    !io.in.bits.frameEnd && io.in.bits.validBits =/= wordBits.U
  val inputInvalid = inputCountInvalid || inputPaddingInvalid ||
    inputMarkerInvalid || inputPartialInvalid

  when(io.in.fire) {
    when(inputInvalid) {
      bufferReg := 0.U
      bitCountReg := 0.U
      frameOpenReg := false.B
      lastWordSeenReg := false.B
      responseValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      bufferReg := appendedBuffer
      bitCountReg := appendedCount
      frameOpenReg := true.B
      when(io.in.bits.frameEnd) {
        lastWordSeenReg := true.B
      }
    }
  }

  val requestMaskWide =
    (1.U((maxReadBits + 1).W) << requestCount) - 1.U
  val requestMask = requestMaskWide(maxReadBits - 1, 0)
  val requestedData = bufferReg(maxReadBits - 1, 0) & requestMask
  val finishInvalid = requestCount =/= 0.U ||
    bitCountReg >= wordBits.U || bufferReg.orR || !frameOpenReg
  val normalInvalid = normalRequestCountInvalid || !requestCountAvailable

  when(io.request.fire) {
    when(io.request.bits.finishFrame) {
      when(finishInvalid) {
        bufferReg := 0.U
        bitCountReg := 0.U
        frameOpenReg := false.B
        lastWordSeenReg := false.B
        responseValidReg := false.B
        errorValidReg := true.B
      }.otherwise {
        responseReg.data := 0.U
        responseReg.bitCount := 0.U
        responseReg.frameEnd := true.B
        responseValidReg := true.B
        bufferReg := 0.U
        bitCountReg := 0.U
        frameOpenReg := false.B
        lastWordSeenReg := false.B
      }
    }.otherwise {
      when(normalInvalid) {
        bufferReg := 0.U
        bitCountReg := 0.U
        frameOpenReg := false.B
        lastWordSeenReg := false.B
        responseValidReg := false.B
        errorValidReg := true.B
      }.otherwise {
        responseReg.data := requestedData
        responseReg.bitCount := requestCount
        responseReg.frameEnd := false.B
        responseValidReg := true.B
        bufferReg := bufferReg >> requestCount
        bitCountReg := bitCountReg - requestCount
      }
    }
  }

  when(io.out.fire) {
    responseValidReg := false.B
  }
}

object EmitLsbBitReservoirReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LsbBitReservoirReader(64, 64),
    Array("--target-dir", "build/lsb_bit_reservoir_reader")
  )
}

/** Emits the selected 64-bit logical-field/eight-bit physical-word reader. */
object EmitLsbBitReservoirReader64FromBytes extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LsbBitReservoirReader(maxReadBits = 64, wordBits = 8),
    Array(
      "--target-dir",
      "build/lsb_bit_reservoir_reader_64_from_bytes"
    )
  )
}
