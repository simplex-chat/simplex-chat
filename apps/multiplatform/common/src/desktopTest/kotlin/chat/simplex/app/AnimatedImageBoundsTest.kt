package chat.simplex.app

import chat.simplex.common.platform.MAX_SLOW_FRAME_DEBT
import chat.simplex.common.platform.frameWait
import chat.simplex.common.platform.frameDuration
import chat.simplex.common.platform.slowFrameDebt
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

class AnimatedImageBoundsTest {
  @Test
  fun testAFrameCheaperThanItsDelayWaitsAsItAlwaysDid() {
    assertEquals(70, frameWait(70, 0))
    assertEquals(70, frameWait(70, 2))
    assertEquals(70, frameWait(70, 70))
  }

  @Test
  fun testAFrameDearerThanItsDelayIsWaitedOut() {
    assertEquals(85, frameWait(20, 85))
    assertEquals(500, frameWait(20, 500))
    assertEquals(1000, frameWait(20, 1000))
  }

  @Test
  fun testAStallIsNotWaitedOut() {
    // Wall time counts a machine that suspended mid-decode, which the frame never spent
    assertEquals(1000, frameWait(20, 30_000))
    assertEquals(1000, frameWait(20, 8L * 60 * 60 * 1000))
    assertEquals(5000, frameWait(5000, 30_000))
  }

  @Test
  fun testTwoExpensiveFramesInARowStopTheAnimation() {
    var debt = slowFrameDebt(0, tooSlow = true)
    assertTrue(debt < MAX_SLOW_FRAME_DEBT)
    debt = slowFrameDebt(debt, tooSlow = true)
    assertTrue(debt >= MAX_SLOW_FRAME_DEBT)
  }

  @Test
  fun testAFrameThatOnlyOverranIsPaidOff() {
    // One expensive frame among cheap ones is a busy machine, not an expensive animation
    var debt = slowFrameDebt(0, tooSlow = true)
    repeat(4) { debt = slowFrameDebt(debt, tooSlow = false) }
    assertEquals(0, debt)
  }

  @Test
  fun testAlternatingExpensiveFramesStillStopTheAnimation() {
    // Frames that alternate are never expensive twice in a row, which is what a count that resets would miss
    var debt = 0
    var frames = 0
    while (debt < MAX_SLOW_FRAME_DEBT && frames < 100) {
      debt = slowFrameDebt(debt, tooSlow = frames % 2 == 0)
      frames++
    }
    assertEquals(5, frames)
  }

  @Test
  fun testCheapFramesEarnNoCreditAgainstLaterExpensiveOnes() {
    var debt = 0
    repeat(1000) { debt = slowFrameDebt(debt, tooSlow = false) }
    assertEquals(0, debt)
    debt = slowFrameDebt(debt, tooSlow = true)
    debt = slowFrameDebt(debt, tooSlow = true)
    assertTrue(debt >= MAX_SLOW_FRAME_DEBT)
  }

  @Test
  fun testFrameDurationSubstitutesTheDefaultForFramesInAHurry() {
    // The core reports a GIF delay in milliseconds, so "no delay" and "one centisecond" arrive as 0 and 10
    assertEquals(100, frameDuration(0))
    assertEquals(100, frameDuration(10))
    // Not expected from the core, but read from the file
    assertEquals(100, frameDuration(-1))
  }

  @Test
  fun testFrameDurationKeepsAuthoredDelays() {
    assertEquals(70, frameDuration(70))
    assertEquals(600, frameDuration(600))
    assertEquals(Int.MAX_VALUE.toLong(), frameDuration(Int.MAX_VALUE))
  }

  @Test
  fun testFrameDurationRaisesDelaysBelowTheFloor() {
    assertEquals(20, frameDuration(11))
    assertEquals(20, frameDuration(19))
    assertEquals(20, frameDuration(20))
    assertEquals(21, frameDuration(21))
  }
}
