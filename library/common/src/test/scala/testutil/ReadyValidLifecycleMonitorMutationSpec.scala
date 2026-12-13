/*
 * ReMoZ | testutil | ReadyValidLifecycleMonitorMutationSpec
 *
 * - Accept a legal stalled transfer and a reset-separated epoch.
 * - Detect withdrawn valid and changed payload while stalled.
 */

package modularhwcomp.testutil

import org.scalatest.flatspec.AnyFlatSpec

/**
  * Mutation tests for the contributor-facing runtime monitors.
  *
  * Ordinary module tests show that compliant RTL passes.  This suite injects
  * deliberately broken traces and proves that each shared checker fails for
  * the behavior it advertises, so a green conformance campaign cannot be
  * explained by an inert monitor.
  */
class ReadyValidLifecycleMonitorMutationSpec extends AnyFlatSpec {
  behavior of "the reusable runtime conformance monitors"

  it should "accept a legal stalled transfer and a reset-separated epoch" in {
    val monitor = new ReadyValidLifecycleMonitor("legal channel")
    monitor.observe(valid = true, ready = false, payload = 0x12)
    monitor.observe(valid = true, ready = true, payload = 0x12)
    monitor.observe(valid = true, ready = false, payload = 0x34)
    monitor.observe(valid = false, ready = false, payload = 0, reset = true)
    monitor.observe(valid = true, ready = true, payload = 0x56)
    monitor.requireDrained()

    assert(monitor.transferCount == 2)
    assert(monitor.resetCount == 1)
  }

  it should "detect withdrawn valid and changed payload while stalled" in {
    val withdrawn = new ReadyValidLifecycleMonitor("withdrawn valid")
    withdrawn.observe(valid = true, ready = false, payload = 7)
    assertThrows[AssertionError] {
      withdrawn.observe(valid = false, ready = true, payload = 7)
    }

    val changed = new ReadyValidLifecycleMonitor("changed payload")
    changed.observe(valid = true, ready = false, payload = 7)
    assertThrows[AssertionError] {
      changed.observe(valid = true, ready = true, payload = 8)
    }
  }

  it should "detect an illegal frame start and an unfinished frame" in {
    val duplicateStart = new ReadyValidFrameLifecycleMonitor("bad frame")
    duplicateStart.observe(
      valid = true, ready = true, payload = 1, items = 1,
      frameStart = true, frameEnd = false)
    assertThrows[AssertionError] {
      duplicateStart.observe(
        valid = true, ready = true, payload = 2, items = 1,
        frameStart = true, frameEnd = true)
    }

    val unfinished = new ReadyValidFrameLifecycleMonitor("unfinished frame")
    unfinished.observe(
      valid = true, ready = true, payload = 1, items = 1,
      frameStart = true, frameEnd = false)
    assertThrows[AssertionError] {
      unfinished.requireDrained()
    }
  }

  it should "detect a skipped block index and an out-of-range item count" in {
    val skipped = new ReadyValidBlockLifecycleMonitor("bad blocks", maximumItems = 8)
    skipped.observe(
      valid = true, ready = true, payload = 1,
      frameId = 3, blockIndex = 0, items = 8, lastBlock = false)
    assertThrows[AssertionError] {
      skipped.observe(
        valid = true, ready = true, payload = 2,
        frameId = 3, blockIndex = 2, items = 1, lastBlock = true)
    }

    val oversized = new ReadyValidBlockLifecycleMonitor(
      "oversized block", maximumItems = 8)
    assertThrows[AssertionError] {
      oversized.observe(
        valid = true, ready = true, payload = 1,
        frameId = 0, blockIndex = 0, items = 9, lastBlock = true)
    }
  }

  private def observeStore(
      monitor: AddressedStoreOwnershipMonitor,
      descriptorValid: Boolean = false,
      descriptorReady: Boolean = false,
      descriptorTag: BigInt = 0,
      descriptorAvailable: Boolean = false,
      readValid: Boolean = false,
      readReady: Boolean = false,
      readTag: BigInt = 0,
      readPosition: BigInt = 0,
      responseValid: Boolean = false,
      responseReady: Boolean = false,
      responseTag: BigInt = 0,
      responsePosition: BigInt = 0,
      releaseValid: Boolean = false,
      releaseReady: Boolean = false,
      releaseTag: BigInt = 0,
      busy: Boolean = false,
      reset: Boolean = false
  ): Unit = monitor.observe(
    descriptorValid = descriptorValid,
    descriptorReady = descriptorReady,
    descriptorTag = descriptorTag,
    descriptorAvailable = descriptorAvailable,
    descriptorPayload = descriptorTag,
    readValid = readValid,
    readReady = readReady,
    readTag = readTag,
    readPosition = readPosition,
    responseValid = responseValid,
    responseReady = responseReady,
    responseTag = responseTag,
    responsePosition = responsePosition,
    responsePayload = (responseTag << 32) | responsePosition,
    releaseValid = releaseValid,
    releaseReady = releaseReady,
    releaseTag = releaseTag,
    busy = busy,
    reset = reset
  )

  it should "detect reads without ownership and release before a response" in {
    val ownerless = new AddressedStoreOwnershipMonitor("ownerless store")
    assertThrows[AssertionError] {
      observeStore(
        ownerless,
        readValid = true, readReady = true,
        readTag = 4, readPosition = 0,
        busy = true)
    }

    val earlyRelease = new AddressedStoreOwnershipMonitor("early release")
    observeStore(
      earlyRelease,
      descriptorValid = true, descriptorReady = true,
      descriptorTag = 9, descriptorAvailable = true,
      busy = true)
    observeStore(
      earlyRelease,
      readValid = true, readReady = true,
      readTag = 9, readPosition = 2,
      busy = true)
    assertThrows[AssertionError] {
      observeStore(
        earlyRelease,
        releaseValid = true, releaseReady = true, releaseTag = 9,
        busy = true)
    }
  }
}
