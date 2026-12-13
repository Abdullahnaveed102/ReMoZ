/*
 * ReMoZ | peh | PredictiveEscapeFileFormatSpec
 *
 * - Assemble exact raw, fixed, and Huffman files under stalls.
 * - Reject inconsistent header arithmetic without selecting a payload.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{PredictiveEscapeHeader, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Independent complete-file bytes, selected routing, stalls, and recovery. */
class PredictiveEscapeFileFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete PEH1 file boundary"

  private case class Frame(
      mode: Int,
      frameId: Int,
      sampleCount: Int,
      sideCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payload: Seq[Int]
  )

  private val raw = Frame(
    mode = 0,
    frameId = 0x41,
    sampleCount = 3,
    sideCount = 0,
    leafCount = 0,
    treeBytes = 0,
    entropyBits = 0,
    payload = Seq(0x34, 0x12, 0xcd, 0xab, 0x02, 0x01)
  )

  private val fixedCodes = Seq(0, 1, 2, 0, 3)
  private val fixedDense = {
    val packed = fixedCodes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (code, index)) => value | (BigInt(code) << (7 * index))
    }
    (0 until ((fixedCodes.size * 7 + 7) / 8)).map(index =>
      ((packed >> (8 * index)) & 0xff).toInt)
  }
  private val fixed = Frame(
    mode = 1,
    frameId = 0x42,
    sampleCount = fixedCodes.size,
    sideCount = 2,
    leafCount = 0,
    treeBytes = 0,
    entropyBits = 0,
    payload = fixedDense ++ Seq(0x34, 0x12, 0xcd, 0xab)
  )

  private val huffmanTree = Seq(0, 1, 0, 1, 1)
  private val huffman = Frame(
    mode = 2,
    frameId = 0x43,
    sampleCount = 5,
    sideCount = 2,
    leafCount = 2,
    treeBytes = huffmanTree.size,
    entropyBits = 5,
    payload = huffmanTree ++ Seq(0x68, 0x34, 0x12, 0xcd, 0xab)
  )

  private val frames = Seq(raw, fixed, huffman)

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  private def headerBytes(frame: Frame): Seq[Int] =
    Seq('P', 'E', 'H', '1').map(_.toInt) ++
      Seq(frame.mode, 2, 1, 0) ++ le(frame.frameId, 2) ++ Seq(0, 0) ++
      le(frame.sampleCount, 4) ++ le(1, 4) ++
      le(frame.sampleCount, 4) ++ le(frame.sideCount, 4) ++
      le(frame.leafCount, 2) ++ le(frame.treeBytes, 2) ++
      le(frame.entropyBits, 4) ++ le(frame.payload.size, 4)

  private def fileBytes(frame: Frame): Seq[Int] =
    headerBytes(frame) ++ frame.payload

  private def pokeHeader(header: PredictiveEscapeHeader, frame: Frame): Unit = {
    header.mode.poke(frame.mode.U)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(frame.frameId.U)
    header.sampleCount.poke(frame.sampleCount.U)
    header.errorBound.poke(1.U)
    header.restartInterval.poke(frame.sampleCount.U)
    header.sideCount.poke(frame.sideCount.U)
    header.leafCount.poke(frame.leafCount.U)
    header.treeBytes.poke(frame.treeBytes.U)
    header.entropyBitCount.poke(frame.entropyBits.U)
    header.payloadByteCount.poke(frame.payload.size.U)
  }

  private def setAssemblerConfigReady(
      dut: PredictiveEscapeFileAssembler,
      mode: Int,
      ready: Boolean
  ): Unit = {
    dut.io.rawConfig.ready.poke((ready && mode == 0).B)
    dut.io.fixedConfig.ready.poke((ready && mode == 1).B)
    dut.io.huffmanConfig.ready.poke((ready && mode == 2).B)
  }

  private def assemblerConfigValid(
      dut: PredictiveEscapeFileAssembler,
      mode: Int
  ): Boolean = mode match {
    case 0 => dut.io.rawConfig.valid.peek().litToBoolean
    case 1 => dut.io.fixedConfig.valid.peek().litToBoolean
    case 2 => dut.io.huffmanConfig.valid.peek().litToBoolean
  }

  private def expectAssemblerConfig(
      dut: PredictiveEscapeFileAssembler,
      frame: Frame
  ): Unit = {
    frame.mode match {
      case 0 =>
        dut.io.rawConfig.bits.frameId.expect(frame.frameId.U)
        dut.io.fixedConfig.valid.expect(false.B)
        dut.io.huffmanConfig.valid.expect(false.B)
      case 1 =>
        dut.io.fixedConfig.bits.frameId.expect(frame.frameId.U)
        dut.io.rawConfig.valid.expect(false.B)
        dut.io.huffmanConfig.valid.expect(false.B)
      case 2 =>
        dut.io.huffmanConfig.bits.frameId.expect(frame.frameId.U)
        dut.io.rawConfig.valid.expect(false.B)
        dut.io.fixedConfig.valid.expect(false.B)
    }
  }

  private def setAssemblerPayload(
      dut: PredictiveEscapeFileAssembler,
      frame: Frame,
      index: Int
  ): Unit = {
    dut.io.raw.valid.poke((frame.mode == 0 && index < frame.payload.size).B)
    dut.io.fixed.valid.poke((frame.mode == 1 && index < frame.payload.size).B)
    dut.io.huffman.valid.poke((frame.mode == 2 && index < frame.payload.size).B)
    Seq(dut.io.raw.bits, dut.io.fixed.bits, dut.io.huffman.bits)
      .foreach { beat =>
        beat.data.poke((if (index < frame.payload.size) frame.payload(index) else 0).U)
        beat.nBytes.poke(1.U)
        beat.frameStart.poke((index == 0).B)
        beat.frameEnd.poke((index == frame.payload.size - 1).B)
      }
  }

  private def assemblerPayloadReady(
      dut: PredictiveEscapeFileAssembler,
      mode: Int
  ): Boolean = mode match {
    case 0 => dut.io.raw.ready.peek().litToBoolean
    case 1 => dut.io.fixed.ready.peek().litToBoolean
    case 2 => dut.io.huffman.ready.peek().litToBoolean
  }

  private def assemble(
      dut: PredictiveEscapeFileAssembler,
      frame: Frame,
      random: Random
  ): Seq[Int] = {
    pokeHeader(dut.io.header.bits, frame)
    dut.io.header.valid.poke(true.B)
    while (!dut.io.header.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.header.valid.poke(false.B)

    setAssemblerConfigReady(dut, frame.mode, ready = false)
    var configWait = 0
    while (!assemblerConfigValid(dut, frame.mode) && configWait < 20) {
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      configWait += 1
    }
    assert(configWait < 20)
    expectAssemblerConfig(dut, frame)
    for (_ <- 0 until 3) {
      dut.io.out.valid.expect(false.B)
      expectAssemblerConfig(dut, frame)
      dut.clock.step()
    }
    setAssemblerConfigReady(dut, frame.mode, ready = true)
    dut.clock.step()
    setAssemblerConfigReady(dut, frame.mode, ready = false)

    val expected = fileBytes(frame)
    val observed = ArrayBuffer.empty[Int]
    var payloadIndex = 0
    var cycles = 0
    while ((observed.size < expected.size || payloadIndex < frame.payload.size) &&
        cycles < 10000) {
      setAssemblerPayload(dut, frame, payloadIndex)
      val ready = random.nextBoolean()
      dut.io.out.ready.poke(ready.B)
      dut.io.error.valid.expect(false.B)
      val inputFire = payloadIndex < frame.payload.size &&
        assemblerPayloadReady(dut, frame.mode)
      val outputFire = ready && dut.io.out.valid.peek().litToBoolean
      if (outputFire) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size == expected.size - 1).B)
        observed += dut.io.out.bits.data.peek().litValue.toInt
      }
      dut.clock.step()
      if (inputFire) payloadIndex += 1
      cycles += 1
    }
    assert(cycles < 10000)
    assert(payloadIndex == frame.payload.size)
    setAssemblerPayload(dut, frame, frame.payload.size)
    observed.toSeq
  }

  private def setRouterConfigReady(
      dut: PredictiveEscapeFileRouter,
      mode: Int,
      ready: Boolean
  ): Unit = {
    dut.io.rawConfig.ready.poke((ready && mode == 0).B)
    dut.io.fixedConfig.ready.poke((ready && mode == 1).B)
    dut.io.huffmanConfig.ready.poke((ready && mode == 2).B)
  }

  private def routerConfigValid(
      dut: PredictiveEscapeFileRouter,
      mode: Int
  ): Boolean = mode match {
    case 0 => dut.io.rawConfig.valid.peek().litToBoolean
    case 1 => dut.io.fixedConfig.valid.peek().litToBoolean
    case 2 => dut.io.huffmanConfig.valid.peek().litToBoolean
  }

  private def selectedRouterOutputValid(
      dut: PredictiveEscapeFileRouter,
      mode: Int
  ): Boolean = mode match {
    case 0 => dut.io.raw.valid.peek().litToBoolean
    case 1 => dut.io.fixed.valid.peek().litToBoolean
    case 2 => dut.io.huffman.valid.peek().litToBoolean
  }

  private def selectedRouterOutput(
      dut: PredictiveEscapeFileRouter,
      mode: Int
  ) = mode match {
    case 0 => dut.io.raw
    case 1 => dut.io.fixed
    case 2 => dut.io.huffman
  }

  private def setRouterOutputReady(
      dut: PredictiveEscapeFileRouter,
      mode: Int,
      ready: Boolean
  ): Unit = {
    dut.io.raw.ready.poke((ready && mode == 0).B)
    dut.io.fixed.ready.poke((ready && mode == 1).B)
    dut.io.huffman.ready.poke((ready && mode == 2).B)
  }

  private def route(
      dut: PredictiveEscapeFileRouter,
      frame: Frame,
      random: Random
  ): Seq[Int] = {
    val input = fileBytes(frame)
    val observed = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var configCycles = 0
    var configAccepted = false
    var cycles = 0
    while ((inputIndex < input.size || observed.size < frame.payload.size) &&
        cycles < 10000) {
      dut.io.in.valid.poke((inputIndex < input.size).B)
      dut.io.in.bits.data.poke(
        (if (inputIndex < input.size) input(inputIndex) else 0).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
      dut.io.in.bits.frameEnd.poke((inputIndex == input.size - 1).B)

      val configValid = routerConfigValid(dut, frame.mode)
      val configReady = configValid && configCycles >= 2
      setRouterConfigReady(dut, frame.mode, configReady)
      if (configValid) {
        frame.mode match {
          case 0 => dut.io.rawConfig.bits.frameId.expect(frame.frameId.U)
          case 1 => dut.io.fixedConfig.bits.frameId.expect(frame.frameId.U)
          case 2 => dut.io.huffmanConfig.bits.frameId.expect(frame.frameId.U)
        }
        if (frame.mode != 0) dut.io.rawConfig.valid.expect(false.B)
        if (frame.mode != 1) dut.io.fixedConfig.valid.expect(false.B)
        if (frame.mode != 2) dut.io.huffmanConfig.valid.expect(false.B)
        configCycles += 1
      }

      val outputReady = random.nextBoolean()
      setRouterOutputReady(dut, frame.mode, outputReady)
      dut.io.error.valid.expect(false.B)

      val inputFire = inputIndex < input.size &&
        dut.io.in.ready.peek().litToBoolean
      val outputFire = selectedRouterOutputValid(dut, frame.mode) && outputReady
      if (outputFire) {
        val out = selectedRouterOutput(dut, frame.mode)
        out.bits.nBytes.expect(1.U)
        out.bits.frameStart.expect(observed.isEmpty.B)
        out.bits.frameEnd.expect(
          (observed.size == frame.payload.size - 1).B)
        observed += out.bits.data.peek().litValue.toInt
      }
      if (configValid && configReady) configAccepted = true
      dut.clock.step()
      if (inputFire) inputIndex += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(cycles < 10000)
    assert(configAccepted)
    assert(inputIndex == input.size)
    observed.toSeq
  }

  it should "assemble exact raw, fixed, and Huffman files under stalls" in {
    test(new PredictiveEscapeFileAssembler(
      16, signedData = false, 8, 4, 3)) { dut =>
      val random = new Random(0x50454641)
      dut.io.header.valid.poke(false.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.fixed.valid.poke(false.B)
      dut.io.huffman.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      frames.foreach { frame =>
        assert(assemble(dut, frame, random) == fileBytes(frame))
      }
    }
  }

  it should "reject inconsistent header arithmetic without selecting a payload" in {
    test(new PredictiveEscapeFileAssembler(
      16, signedData = false, 8, 4, 3)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.rawConfig.ready.poke(true.B)
      dut.io.fixedConfig.ready.poke(true.B)
      dut.io.huffmanConfig.ready.poke(true.B)
      dut.io.raw.valid.poke(false.B)
      dut.io.fixed.valid.poke(false.B)
      dut.io.huffman.valid.poke(false.B)
      pokeHeader(dut.io.header.bits, raw.copy(payload = raw.payload :+ 0))
      dut.io.header.valid.poke(true.B)
      dut.io.header.ready.expect(true.B)
      dut.clock.step()
      dut.io.header.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
      dut.io.rawConfig.valid.expect(false.B)
    }
  }

  it should "route all three exact files only after selected configuration" in {
    test(new PredictiveEscapeFileRouter(
      16, signedData = false, 8, 4, 3)) { dut =>
      val random = new Random(0x50454652)
      dut.io.in.valid.poke(false.B)
      dut.io.rawConfig.ready.poke(false.B)
      dut.io.fixedConfig.ready.poke(false.B)
      dut.io.huffmanConfig.ready.poke(false.B)
      dut.io.raw.ready.poke(false.B)
      dut.io.fixed.ready.poke(false.B)
      dut.io.huffman.ready.poke(false.B)
      frames.foreach { frame =>
        assert(route(dut, frame, random) == frame.payload)
      }
    }
  }

  it should "reject malformed global markers and recover for a clean file" in {
    test(new PredictiveEscapeFileRouter(
      16, signedData = false, 8, 4, 3)) { dut =>
      dut.io.rawConfig.ready.poke(true.B)
      dut.io.fixedConfig.ready.poke(true.B)
      dut.io.huffmanConfig.ready.poke(true.B)
      dut.io.raw.ready.poke(true.B)
      dut.io.fixed.ready.poke(true.B)
      dut.io.huffman.ready.poke(true.B)
      dut.io.in.bits.data.poke('P'.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.clock.step(2)

      assert(route(dut, raw, new Random(0x5245434f)) == raw.payload)
    }
  }
}
