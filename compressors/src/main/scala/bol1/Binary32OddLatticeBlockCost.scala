/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCost
 *
 * - Input: descriptor (Binary32OddLatticeCandidateArtifactDescriptor).
 * - Outputs: cost (Binary32OddLatticeBlockCostResult), error (StreamStatus).
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{
  Binary32OddLatticeBlockCostResult,
  Binary32OddLatticeCandidateArtifactDescriptor,
  StreamStatus
}

/**
  * Frozen byte grammar and independent host-side cost formulas for one BOL1
  * block. The common 20-byte frame header is not part of a block cost.
  *
  * Every nonempty block is byte-local and begins with:
  *
  *   - byte 0: mode (0 raw, 1 all-numeric lattice, 2 mixed lattice);
  *   - byte 1: item count in [1, 64].
  *
  * Raw mode then stores every binary32 word in source order as u32 little
  * endian. Numeric and mixed modes continue with:
  *
  *   - byte 2: exact numeric-code bit width in [0, 64];
  *   - bytes 3..4: block scale as canonical s16 little endian;
  *   - bytes 5..12: signed-64 lattice base as two's-complement little endian.
  *
  * Step is deliberately absent: the frame error bound E and serialized scale
  * uniquely reproduce radius=floor(E/2^scale) and step=2*radius+1 through the
  * same checked derivation used by the proof path.
  *
  * Numeric mode has no bypass bitmap or side words. Mixed mode next stores
  * ceil(itemCount/8) bitmap bytes, where source position p is bit p in
  * LSB-first order. Both candidate modes then store fixed-width codes for
  * numeric positions only, in source order and LSB-first, rounded once to a
  * byte boundary with canonical-zero high padding. Mixed mode finally stores
  * exact bypass words in source order as u32 little endian. An all-bypass
  * internal candidate has no compressed representation and must use raw mode.
  */
object Binary32OddLatticeBlockFormat {
  val MaximumBlockSize: Int = 64
  val FrameHeaderBytes: Int = 20

  val RawMode: Int = 0
  val NumericMode: Int = 1
  val MixedMode: Int = 2

  val RawPrefixBytes: Int = 2
  val CandidatePrefixBytes: Int = 13

  private def checkedItemCount(itemCount: Int): Int = {
    require(
      itemCount >= 1 && itemCount <= MaximumBlockSize,
      "BOL1 block item count must be in [1, 64]"
    )
    itemCount
  }

  private def checkedCandidate(
      itemCount: Int,
      bypassCount: Int,
      bitWidth: Int
  ): (Int, Int, Int) = {
    checkedItemCount(itemCount)
    require(
      bypassCount >= 0 && bypassCount < itemCount,
      "BOL1 candidate must retain at least one numeric position"
    )
    require(
      bitWidth >= 0 && bitWidth <= 64,
      "BOL1 candidate bit width must be in [0, 64]"
    )
    (itemCount, bypassCount, bitWidth)
  }

  def rawBlockBytes(itemCount: Int): Long =
    RawPrefixBytes.toLong + 4L * checkedItemCount(itemCount)

  def candidateMode(itemCount: Int, bypassCount: Int): Int = {
    checkedCandidate(itemCount, bypassCount, bitWidth = 0)
    if (bypassCount == 0) NumericMode else MixedMode
  }

  def bitmapBytes(itemCount: Int, bypassCount: Int): Long = {
    checkedCandidate(itemCount, bypassCount, bitWidth = 0)
    if (bypassCount == 0) 0L else (itemCount.toLong + 7L) / 8L
  }

  def candidateBlockBytes(
      itemCount: Int,
      bypassCount: Int,
      bitWidth: Int
  ): Long = {
    checkedCandidate(itemCount, bypassCount, bitWidth)
    val numericCount = itemCount.toLong - bypassCount.toLong
    val bitmap =
      if (bypassCount == 0) 0L else (itemCount.toLong + 7L) / 8L
    val codeBytes = (numericCount * bitWidth.toLong + 7L) / 8L
    CandidatePrefixBytes.toLong + bitmap + codeBytes + 4L * bypassCount
  }
}

/**
  * Descriptor-qualified exact byte accounting for the frozen BOL1 grammar.
  *
  * The module reads no candidate positions. Its candidate result is exact only
  * for a canonical successful descriptor published by the durable BOL1 owner,
  * which already derived the true maximum-code width and bypass count from the
  * retained artifact. All-bypass candidates are intentionally raw-only.
  *
  * A canonical unavailable descriptor still produces an exact raw cost when
  * its item count is supported. Malformed candidate metadata reports one
  * ProtocolViolation pulse, suppresses the candidate cost, and preserves that
  * independently computable raw cost. A later selector must additionally join
  * a matching live raw-owner descriptor before selecting either path.
  */
class Binary32OddLatticeBlockCostCalculator(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 block-cost capacity must be in [1, 64]"
  )

  private val CountBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new Binary32OddLatticeCandidateArtifactDescriptor(maxBlockSize)
    ))
    val cost = Decoupled(
      new Binary32OddLatticeBlockCostResult(maxBlockSize)
    )
    val error = Valid(StreamStatus())
  })

  private val outReg =
    Reg(new Binary32OddLatticeBlockCostResult(maxBlockSize))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  io.descriptor.ready := !outValidReg || io.cost.ready
  io.cost.valid := outValidReg
  io.cost.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation

  errorValidReg := false.B

  private val descriptor = io.descriptor.bits
  private val itemCount = descriptor.tag.itemCount
  private val bypassCount = descriptor.bypassCount
  private val bitWidth = descriptor.bitWidth

  private val countSupported =
    itemCount >= 1.U && itemCount <= maxBlockSize.U
  private val statusSuccess =
    descriptor.selectionStatus === StreamStatus.Success
  private val unavailableCanonical =
    !descriptor.candidateAvailable &&
      !statusSuccess &&
      descriptor.scale === 0.S &&
      descriptor.base === 0.S &&
      descriptor.step === 0.U &&
      descriptor.bitWidth === 0.U &&
      descriptor.bypassCount === 0.U

  private val bypassCountSupported =
    bypassCount.pad(32) <= itemCount
  private val scaleSupported =
    descriptor.scale >= (-149).S(9.W) &&
      descriptor.scale <= 127.S(9.W)
  private val stepSupported =
    descriptor.step =/= 0.U && descriptor.step(0)
  private val bitWidthSupported = bitWidth <= 64.U
  private val allBypass =
    countSupported && bypassCount.pad(32) === itemCount
  private val allBypassCanonical =
    descriptor.scale === 0.S &&
      descriptor.base === 0.S &&
      descriptor.step === 1.U &&
      descriptor.bitWidth === 0.U

  private val availableCanonical =
    descriptor.candidateAvailable &&
      statusSuccess &&
      countSupported &&
      bypassCountSupported &&
      scaleSupported &&
      stepSupported &&
      bitWidthSupported &&
      (!allBypass || allBypassCanonical)

  private val descriptorMalformed =
    !unavailableCanonical && !availableCanonical
  private val candidateCostAvailable =
    availableCanonical && !allBypass

  private val itemCount64 = itemCount.pad(64)
  private val bypassCount64 = bypassCount.pad(64)
  // Both operands are physically bounded to [0, 64]. Preserve that true
  // seven-bit domain through the multiply, then widen the exact product for
  // the public UInt64 accounting result. Widening first would describe a
  // needless 64-by-64 datapath to synthesis.
  private val numericCountNarrow = Mux(
    bypassCountSupported,
    itemCount(CountBits - 1, 0) - bypassCount,
    0.U(CountBits.W)
  )
  private val numericCount64 = Mux(
    bypassCountSupported, numericCountNarrow.pad(64), 0.U(64.W)
  )
  private val bitmapBytes64 = Mux(
    candidateCostAvailable && bypassCount =/= 0.U,
    (itemCount64 + 7.U) >> 3,
    0.U(64.W)
  )
  private val codeBitsNarrow = numericCountNarrow * bitWidth
  private val codeBits64 = codeBitsNarrow.pad(64)
  private val codeBytes64 = (codeBits64 + 7.U) >> 3
  private val bypassBytes64 = bypassCount64 << 2
  private val rawBytesWide =
    Binary32OddLatticeBlockFormat.RawPrefixBytes.U(64.W) +
      (itemCount64 << 2)
  private val candidateBytesWide =
    Binary32OddLatticeBlockFormat.CandidatePrefixBytes.U(64.W) +
      bitmapBytes64 + codeBytes64 + bypassBytes64

  when(io.cost.fire) {
    outValidReg := false.B
  }

  when(io.descriptor.fire) {
    outReg.tag := descriptor.tag
    outReg.rawCostAvailable := countSupported
    // A canonical all-bypass artifact remains live even though it has no
    // compressed BOL1 representation.
    outReg.candidateOwnerLive := descriptor.candidateAvailable
    outReg.candidateCostAvailable := candidateCostAvailable
    outReg.selectionStatus := Mux(
      descriptorMalformed,
      StreamStatus.ProtocolViolation,
      descriptor.selectionStatus
    )
    outReg.scale := Mux(descriptor.candidateAvailable, descriptor.scale, 0.S)
    outReg.base := Mux(descriptor.candidateAvailable, descriptor.base, 0.S)
    outReg.step := Mux(descriptor.candidateAvailable, descriptor.step, 0.U)
    outReg.bitWidth := Mux(descriptor.candidateAvailable, descriptor.bitWidth, 0.U)
    outReg.bypassCount := Mux(
      descriptor.candidateAvailable, descriptor.bypassCount, 0.U)
    outReg.candidateMode := Mux(
      candidateCostAvailable,
      Mux(
        bypassCount === 0.U,
        Binary32OddLatticeBlockFormat.NumericMode.U,
        Binary32OddLatticeBlockFormat.MixedMode.U
      ),
      Binary32OddLatticeBlockFormat.RawMode.U
    )
    outReg.numericCount := Mux(
      candidateCostAvailable,
      numericCount64(CountBits - 1, 0),
      0.U
    )
    outReg.bitmapByteCount := Mux(
      candidateCostAvailable,
      bitmapBytes64,
      0.U
    )
    outReg.codeBitCount := Mux(
      candidateCostAvailable,
      codeBits64,
      0.U
    )
    outReg.codeByteCount := Mux(
      candidateCostAvailable,
      codeBytes64,
      0.U
    )
    outReg.bypassByteCount := Mux(
      candidateCostAvailable,
      bypassBytes64,
      0.U
    )
    outReg.rawBlockByteCount := Mux(
      countSupported,
      rawBytesWide(63, 0),
      0.U
    )
    outReg.candidateBlockByteCount := Mux(
      candidateCostAvailable,
      candidateBytesWide(63, 0),
      0.U
    )

    outValidReg := true.B
    when(descriptorMalformed) {
      errorValidReg := true.B
    }
  }
}

/** Emits the selected block-64 exact BOL1 cost stage. */
object EmitBinary32OddLatticeBlockCostCalculator64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockCostCalculator(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_cost_calculator64"
    )
  )
}
