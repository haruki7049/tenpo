-- | The song clock: a monotonic clock anchored to the audio start.
--
-- The audio playback position only moves in steps of the mixer update (about
-- 5.33 ms), so a raw reading lags the true position by 0 to 5.33 ms. A
-- monotonic clock has no such steps but does not know where the audio is. This
-- module keeps the offset between the two: each raw reading gives one estimate
-- of it, and the estimates are averaged. The song position is then the
-- monotonic time since the start plus that offset.
--
-- The start latency of the audio does not matter: a constant shift ends up in
-- the offset. The offset is the same kind of average as the raw readings, so
-- it keeps their mean lag (about half a step); only the steps are removed.
module Clock
  ( ClockState,
    startClock,
    stepClock,
  )
where

-- | The monotonic time of the start, the averaged offset and the number of
-- readings used for it.
data ClockState = ClockState !Double !Double !Int
  deriving (Eq, Show)

-- | The clock state at the given monotonic time (seconds) of the audio start.
startClock :: Double -> ClockState
startClock start = ClockState start 0 0

-- | A raw reading further than this from the average is ignored, in seconds.
-- This guards against the position jumping, for example back to 0 when the
-- song has stopped.
maxJump :: Double
maxJump = 0.1

-- | The weight of a new reading once the average has settled. Until then the
-- average is the plain mean of the readings so far.
smoothing :: Double
smoothing = 0.02

-- | Feed a raw playback position and the current monotonic time (seconds).
-- Returns the new state and the song position in seconds.
stepClock :: Double -> Double -> ClockState -> (ClockState, Double)
stepClock raw now (ClockState start offset count) =
  (ClockState start offset' count', now - start + offset')
  where
    sample = raw - (now - start)
    accepted = count == 0 || abs (sample - offset) <= maxJump
    count' = if accepted then count + 1 else count
    weight = max (1 / fromIntegral count') smoothing
    offset' = if accepted then offset + weight * (sample - offset) else offset
