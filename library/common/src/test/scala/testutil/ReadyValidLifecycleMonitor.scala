/*
 * ReMoZ | testutil | ReadyValidLifecycleMonitor
 *
 * Reusable cycle-level checker for a ready/valid output boundary.
 * - Methods: transferCount, resetCount, hasReservation.
 */

package modularhwcomp.testutil

/**
  * Reusable cycle-level checker for a ready/valid output boundary.
  *
  * Call [[observe]] exactly once before every simulated rising edge.  If a
  * producer reserved a value while `ready` was low, the next observation must
  * still assert `valid` and present the identical complete payload.  This also
  * checks the often-missed ready-rising cycle: a consumer becoming ready does
  * not permit the producer to change the reserved value before that edge.
  * Reset starts a new epoch and deliberately discards pre-reset reservations.
  */
final class ReadyValidLifecycleMonitor(val boundaryName: String) {
  require(boundaryName.nonEmpty, "lifecycle boundary name cannot be empty")

  private var heldPayload: Option[BigInt] = None
  private var observedTransfers = 0L
  private var observedResets = 0L

  def transferCount: Long = observedTransfers
  def resetCount: Long = observedResets
  def hasReservation: Boolean = heldPayload.nonEmpty

  def observe(
      valid: Boolean,
      ready: Boolean,
      payload: BigInt,
      reset: Boolean = false
  ): Unit = {
    if (reset) {
      heldPayload = None
      observedResets += 1
    } else {
      heldPayload.foreach { expected =>
        assert(valid,
          s"$boundaryName withdrew valid while a payload was reserved")
        assert(payload == expected,
          s"$boundaryName changed a reserved payload: expected $expected, observed $payload")
      }

      if (valid && ready) observedTransfers += 1
      heldPayload = if (valid && !ready) Some(payload) else None
    }
  }

  def requireDrained(): Unit =
    assert(heldPayload.isEmpty,
      s"$boundaryName ended the test with a reserved payload")
}

/**
  * Adds canonical frame-lifecycle checks to [[ReadyValidLifecycleMonitor]].
  * Only accepted beats advance frame state; stalls therefore cannot create or
  * close a frame.  A reset discards a partial frame and starts a clean epoch.
  */
final class ReadyValidFrameLifecycleMonitor(val boundaryName: String) {
  private val channel = new ReadyValidLifecycleMonitor(boundaryName)
  private var frameOpen = false
  private var observedFrames = 0L
  private var observedItems = 0L

  def transferCount: Long = channel.transferCount
  def resetCount: Long = channel.resetCount
  def frameCount: Long = observedFrames
  def itemCount: Long = observedItems

  def observe(
      valid: Boolean,
      ready: Boolean,
      payload: BigInt,
      items: Int,
      frameStart: Boolean,
      frameEnd: Boolean,
      reset: Boolean = false
  ): Unit = {
    channel.observe(valid, ready, payload, reset)
    if (reset) {
      frameOpen = false
    } else if (valid && ready) {
      assert(items >= 1,
        s"$boundaryName accepted a frame beat with no active items")
      assert(frameStart == !frameOpen,
        s"$boundaryName frameStart disagrees with the accepted frame state")
      observedItems += items
      if (frameEnd) observedFrames += 1
      frameOpen = !frameEnd
    }
  }

  def requireDrained(): Unit = {
    channel.requireDrained()
    assert(!frameOpen, s"$boundaryName ended the test inside a partial frame")
  }
}

/**
  * Adds ordered block-tag checks to [[ReadyValidLifecycleMonitor]].
  *
  * An accepted frame starts at block zero, subsequent accepted blocks advance
  * monotonically within the same frame identifier, and `lastBlock` closes the
  * frame. Only transfers change this state. Reset deliberately abandons an
  * incomplete frame, matching the library-wide reset epoch rule.
  */
final class ReadyValidBlockLifecycleMonitor(
    val boundaryName: String,
    val maximumItems: Int
) {
  require(maximumItems >= 1, "maximum block extent must be positive")

  private val channel = new ReadyValidLifecycleMonitor(boundaryName)
  private var openFrame: Option[(BigInt, BigInt)] = None
  private var observedBlocks = 0L
  private var observedFrames = 0L
  private var observedItems = 0L

  def transferCount: Long = channel.transferCount
  def resetCount: Long = channel.resetCount
  def blockCount: Long = observedBlocks
  def frameCount: Long = observedFrames
  def itemCount: Long = observedItems

  def observe(
      valid: Boolean,
      ready: Boolean,
      payload: BigInt,
      frameId: BigInt,
      blockIndex: BigInt,
      items: Int,
      lastBlock: Boolean,
      reset: Boolean = false
  ): Unit = {
    channel.observe(valid, ready, payload, reset)
    if (reset) {
      openFrame = None
    } else if (valid && ready) {
      assert(items >= 1 && items <= maximumItems,
        s"$boundaryName accepted itemCount=$items outside [1,$maximumItems]")
      openFrame match {
        case None =>
          assert(blockIndex == 0,
            s"$boundaryName began frame $frameId at block $blockIndex")
        case Some((expectedFrame, expectedBlock)) =>
          assert(frameId == expectedFrame,
            s"$boundaryName changed frame $expectedFrame to $frameId")
          assert(blockIndex == expectedBlock,
            s"$boundaryName expected block $expectedBlock, observed $blockIndex")
      }

      observedBlocks += 1
      observedItems += items
      if (lastBlock) {
        observedFrames += 1
        openFrame = None
      } else {
        openFrame = Some(frameId -> (blockIndex + 1))
      }
    }
  }

  def requireDrained(): Unit = {
    channel.requireDrained()
    assert(openFrame.isEmpty,
      s"$boundaryName ended the test inside a partial block frame")
  }
}

/**
  * Cycle-level ownership checker for the library's addressed artifact stores.
  *
  * The monitor composes four ordinary ready/valid monitors and adds the store
  * lifetime rules that a channel-local checker cannot see: a successful
  * descriptor creates exactly one owner, reads must use that owner's complete
  * tag, responses must match the one outstanding address, and an exact release
  * is legal only after the response has transferred. Reset clears ownership
  * and all pending work without treating pre-reset reservations as transfers.
  */
final class AddressedStoreOwnershipMonitor(val boundaryName: String) {
  require(boundaryName.nonEmpty, "addressed-store boundary name cannot be empty")

  private val descriptorChannel =
    new ReadyValidLifecycleMonitor(s"$boundaryName descriptor")
  private val readRequestChannel =
    new ReadyValidLifecycleMonitor(s"$boundaryName read request")
  private val readResponseChannel =
    new ReadyValidLifecycleMonitor(s"$boundaryName read response")
  private val releaseChannel =
    new ReadyValidLifecycleMonitor(s"$boundaryName release")

  private var owner: Option[BigInt] = None
  private var pendingRead: Option[(BigInt, BigInt)] = None
  private var observedAcquisitions = 0L
  private var observedReads = 0L
  private var observedReleases = 0L

  def acquisitionCount: Long = observedAcquisitions
  def readCount: Long = observedReads
  def releaseCount: Long = observedReleases
  def hasOwner: Boolean = owner.nonEmpty

  def observe(
      descriptorValid: Boolean,
      descriptorReady: Boolean,
      descriptorTag: BigInt,
      descriptorAvailable: Boolean,
      descriptorPayload: BigInt,
      readValid: Boolean,
      readReady: Boolean,
      readTag: BigInt,
      readPosition: BigInt,
      responseValid: Boolean,
      responseReady: Boolean,
      responseTag: BigInt,
      responsePosition: BigInt,
      responsePayload: BigInt,
      releaseValid: Boolean,
      releaseReady: Boolean,
      releaseTag: BigInt,
      busy: Boolean,
      reset: Boolean = false
  ): Unit = {
    descriptorChannel.observe(
      descriptorValid, descriptorReady, descriptorPayload, reset)
    readRequestChannel.observe(
      readValid, readReady, (readTag << 32) | readPosition, reset)
    readResponseChannel.observe(
      responseValid, responseReady, responsePayload, reset)
    releaseChannel.observe(
      releaseValid, releaseReady, releaseTag, reset)

    if (reset) {
      owner = None
      pendingRead = None
    } else {
      if (owner.nonEmpty || pendingRead.nonEmpty || responseValid)
        assert(busy, s"$boundaryName dropped busy while retaining store state")

      if (descriptorValid && descriptorReady && descriptorAvailable) {
        assert(owner.isEmpty && pendingRead.isEmpty,
          s"$boundaryName acquired a second artifact before release")
        owner = Some(descriptorTag)
        observedAcquisitions += 1
      }

      if (readValid && readReady) {
        assert(owner.contains(readTag),
          s"$boundaryName accepted read for tag $readTag without matching ownership")
        assert(pendingRead.isEmpty,
          s"$boundaryName accepted a second outstanding read")
        pendingRead = Some(readTag -> readPosition)
        observedReads += 1
      }

      if (responseValid) {
        assert(owner.contains(responseTag),
          s"$boundaryName produced a response for non-owned tag $responseTag")
        assert(pendingRead.contains(responseTag -> responsePosition),
          s"$boundaryName response tag/address disagreed with the outstanding read")
      }
      if (responseValid && responseReady) pendingRead = None

      if (releaseValid && releaseReady) {
        assert(owner.contains(releaseTag),
          s"$boundaryName accepted release for tag $releaseTag without ownership")
        assert(pendingRead.isEmpty && !responseValid,
          s"$boundaryName released an artifact with unfinished read work")
        owner = None
        observedReleases += 1
      }
    }
  }

  def requireDrained(): Unit = {
    descriptorChannel.requireDrained()
    readRequestChannel.requireDrained()
    readResponseChannel.requireDrained()
    releaseChannel.requireDrained()
    assert(owner.isEmpty, s"$boundaryName ended the test with a live artifact")
    assert(pendingRead.isEmpty,
      s"$boundaryName ended the test with an outstanding read")
  }
}
