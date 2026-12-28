module Main (main) where

import Chart (Judgement (Good, Great, Perfect), Note (Note, noteLane, noteTime), Resolution (Hit, Missed), chart, expired, judgeDelta, pressLane)
import Clock (startClock, stepClock)
import Data.Bifunctor (bimap)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust)
import Stats (Summary (Summary), linearFit, nearestSigned, positiveSteps, summarize)
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ do
  describe "Stats.summarize" $ do
    it "has no summary for no data" $
      summarize [] `shouldBe` Nothing
    it "summarizes a list" $
      summarize [2, 4, 4, 4, 5, 5, 7, 9] `shouldBe` Just (Summary 8 5 2 2 9)

  describe "Stats.nearestSigned" $ do
    it "is positive when late" $
      nearestSigned [1.0, 1.5] 1.52 `shouldBe` Just 0.020000000000000018
    it "is negative when early" $
      nearestSigned [1.0, 1.5] 1.4 `shouldBe` Just (-0.10000000000000009)
    it "has no answer without references" $
      nearestSigned [] 1 `shouldBe` Nothing

  describe "Stats.positiveSteps" $
    it "skips equal consecutive values" $
      positiveSteps [0, 0, 0.5, 0.5, 1.5] `shouldBe` [0.5, 1.0]

  describe "Stats.linearFit" $ do
    it "finds an exact line" $
      fmap (bimap round3 round3) (linearFit [(100, 203), (101, 205), (103, 209)]) `shouldBe` Just (2, 3)
    it "needs two distinct x values" $ do
      linearFit [(1, 1)] `shouldBe` Nothing
      linearFit [(1, 1), (1, 2)] `shouldBe` Nothing

  describe "Chart.judgeDelta" $ do
    it "judges by absolute error" $ do
      judgeDelta 0.03 `shouldBe` Just Perfect
      judgeDelta (-0.07) `shouldBe` Just Great
      judgeDelta 0.11 `shouldBe` Just Good
      judgeDelta 0.13 `shouldBe` Nothing

  describe "Chart.pressLane" $ do
    it "hits the closest unresolved note of the lane" $
      pressLane 1.98 0 notes (IntMap.fromList [(0, Hit Perfect 0)]) `shouldBe` Just (2, Perfect, 1.98 - 2.0)
    it "ignores other lanes" $
      pressLane 1.5 2 notes IntMap.empty `shouldBe` Nothing

  describe "Chart.expired" $
    it "lists unresolved notes past the window" $
      expired 1.6 notes (IntMap.fromList [(1, Missed)]) `shouldBe` [0]

  describe "Chart.judgeDelta, edges" $ do
    it "treats the limits of the windows as inside" $ do
      judgeDelta 0 `shouldBe` Just Perfect
      judgeDelta 0.04 `shouldBe` Just Perfect
      judgeDelta 0.08 `shouldBe` Just Great
      judgeDelta 0.12 `shouldBe` Just Good
    it "rejects just beyond the last window" $
      judgeDelta 0.121 `shouldBe` Nothing
    it "judges early and late presses alike" $
      all (\d -> judgeDelta d == judgeDelta (negate d)) [0, 0.01, 0.05, 0.1, 0.119, 0.2] `shouldBe` True

  describe "Chart.chart" $ do
    it "has its notes in time order" $
      and (zipWith (<) (map noteTime chart) (drop 1 (map noteTime chart))) `shouldBe` True
    it "uses only the four lanes, and all of them" $ do
      all (\n -> noteLane n >= 0 && noteLane n <= 3) chart `shouldBe` True
      [l | l <- [0 .. 3], any ((== l) . noteLane) chart] `shouldBe` [0 .. 3]

  describe "Chart.pressLane, more" $ do
    it "picks the closer of two notes in a lane" $
      pressLane 1.07 0 [Note 1.0 0, Note 1.1 0] IntMap.empty `shouldBe` Just (1, Perfect, 1.07 - 1.1)
    it "reports a late press as a positive error" $
      fmap (\(_, _, d) -> d > 0) (pressLane 2.05 1 [Note 2.0 1] IntMap.empty) `shouldBe` Just True
    it "reports an early press as a negative error" $
      fmap (\(_, _, d) -> d < 0) (pressLane 1.95 1 [Note 2.0 1] IntMap.empty) `shouldBe` Just True
    it "does not hit a note that is already resolved" $
      pressLane 2.0 1 [Note 2.0 1] (IntMap.fromList [(0, Missed)]) `shouldBe` Nothing
    it "does not hit a note outside the window" $
      pressLane 2.2 1 [Note 2.0 1] IntMap.empty `shouldBe` Nothing
    it "returns Nothing for an empty chart" $
      pressLane 1.0 0 [] IntMap.empty `shouldBe` Nothing

  describe "Chart.expired, more" $ do
    it "does not list a note that is hit" $
      expired 5 [Note 1 0] (IntMap.fromList [(0, Hit Perfect 0)]) `shouldBe` []
    it "does not list a note still inside the window" $
      expired 2.11 [Note 2.0 0] IntMap.empty `shouldBe` []
    it "lists a note just beyond the window" $
      expired 2.13 [Note 2.0 0] IntMap.empty `shouldBe` [0]
    it "lists the indices in ascending order" $
      expired 10 [Note 1 0, Note 2 1, Note 3 2] (IntMap.fromList [(1, Missed)]) `shouldBe` [0, 2]
    it "agrees with pressLane: a note is either pressable or expired, never both" $ do
      let deltas = [-0.1, 0, 0.05, 0.1, 0.119, 0.121, 0.2]
          check d =
            let now = 2.0 + d
                pressable = isJust (pressLane now 0 [Note 2.0 0] IntMap.empty)
                gone = expired now [Note 2.0 0] IntMap.empty == [0]
             in not (pressable && gone)
      all check deltas `shouldBe` True

  describe "Clock.stepClock" $ do
    it "starts from the first raw reading" $
      snd (stepClock 0.5 100.5 (startClock 100)) `shouldBe` 0.5
    it "moves smoothly although the raw reading moves in steps" $ do
      let positions = map fst (simulate 600)
          jumps = [abs (b - a - 0.0166) | (a, b) <- zip positions (drop 1 positions)]
      maximum (drop 100 jumps) < 0.0005 `shouldBe` True
    it "stays within one step of the true position" $ do
      let errors = [p - t | (p, t) <- drop 100 (simulate 600)]
      all (\e -> e > -0.00533 && e <= 0.0005) errors `shouldBe` True
    it "ignores a raw reading that jumps" $ do
      let (settled, _) = foldl (\(s, _) k -> stepClock (0.0166 * k) (100 + 0.0166 * k) s) (startClock 100, 0) [1 .. 200]
          (_, jumped) = stepClock 0 (100 + 0.0166 * 201) settled
      abs (jumped - 0.0166 * 201) < 0.0005 `shouldBe` True
  where
    notes = [Note 1.0 0, Note 1.5 1, Note 2.0 0]
    round3 :: Double -> Double
    round3 x = fromIntegral (round (x * 1000) :: Int) / 1000

-- | Feed the clock with raw readings of a position that advances in steps of
-- the mixer update, at one reading per frame. The audio starts at monotonic
-- time 100. Returns the song positions with the true positions.
simulate :: Int -> [(Double, Double)]
simulate n = go (startClock 100) (map frame [1 .. n])
  where
    frame k = 100 + fromIntegral k * 0.0166
    quantum = 0.00533
    raw now = fromIntegral (floor ((now - 100) / quantum) :: Int) * quantum
    go _ [] = []
    go state (now : rest) =
      let (state', position) = stepClock (raw now) now state
       in (position, now - 100) : go state' rest
