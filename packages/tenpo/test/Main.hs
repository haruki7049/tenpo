module Main (main) where

import Chart (Judgement (Good, Great, Perfect), Note (Note), Resolution (Hit, Missed), expired, judgeDelta, pressLane)
import Clock (startClock, stepClock)
import Data.Bifunctor (bimap)
import Data.IntMap.Strict qualified as IntMap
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
