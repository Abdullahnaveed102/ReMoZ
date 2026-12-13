/*
 * ReMoZ | testutil | ProtocolTestUtils
 *
 * Shared poking helpers keep individual module specs focused on behavior.
 * - Methods: pokeSzxConfig, pokeCommand, pokeByteBeat.
 */

package modularhwcomp.testutil

import chisel3._
import chiseltest._
import modularhwcomp.protocol._

/** Shared poking helpers keep individual module specs focused on behavior. */
object ProtocolTestUtils {
  def pokeSzxConfig(
      config: SzxCodecConfig,
      frameId: Int,
      sourceItems: BigInt,
      elementBits: Int,
      blockSize: Int,
      quantStep: BigInt = 1
  ): Unit = {
    pokeCommand(
      config.frame,
      frameId,
      inputItems = sourceItems,
      sourceItems = sourceItems,
      elementBits = elementBits,
      signed = false
    )
    config.blockSize.poke(blockSize.U)
    config.quantStep.poke(quantStep.U)
  }

  def pokeCommand(
      command: FrameCommand,
      frameId: Int,
      inputItems: BigInt,
      sourceItems: BigInt,
      elementBits: Int = 8,
      signed: Boolean = false
  ): Unit = {
    command.contractVersion.poke(ProtocolVersion.current.U)
    command.frameId.poke(frameId.U)
    command.inputCountKnown.poke(true.B)
    command.inputItemCount.poke(inputItems.U)
    command.sourceCountKnown.poke(true.B)
    command.sourceItemCount.poke(sourceItems.U)
    command.elementBits.poke(elementBits.U)
    command.signedData.poke(signed.B)
    command.flags.poke(0.U)
  }

  def pokeByteBeat(
      beat: ByteBeat,
      data: BigInt,
      nBytes: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    beat.data.poke(data.U)
    beat.nBytes.poke(nBytes.U)
    beat.frameStart.poke(start.B)
    beat.frameEnd.poke(end.B)
  }

  def pokeSampleBeat(
      beat: SampleBeat,
      value: BigInt,
      start: Boolean,
      end: Boolean
  ): Unit = {
    beat.samples(0).poke(value.U)
    beat.nSamples.poke(1.U)
    beat.frameStart.poke(start.B)
    beat.frameEnd.poke(end.B)
  }

  def pokeCodeBeat(
      beat: CodeBeat,
      value: BigInt,
      start: Boolean,
      end: Boolean
  ): Unit = {
    beat.codes(0).poke(value.U)
    beat.nCodes.poke(1.U)
    beat.frameStart.poke(start.B)
    beat.frameEnd.poke(end.B)
  }

  /** Convert a signed host value to its fixed-width two's-complement bits. */
  def signedBits(value: BigInt, width: Int): BigInt = {
    val modulus = BigInt(1) << width
    ((value % modulus) + modulus) % modulus
  }
}
