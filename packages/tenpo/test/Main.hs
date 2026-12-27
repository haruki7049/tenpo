module Main (main) where

import Chart (Judgement (Good, Great, Perfect), Note (Note), Resolution (Hit, Missed), expired, judgeDelta, pressLane)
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
      fmap (\(a, b) -> (round3 a, round3 b)) (linearFit [(100, 203), (101, 205), (103, 209)]) `shouldBe` Just (2, 3)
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
  where
    notes = [Note 1.0 0, Note 1.5 1, Note 2.0 0]
    round3 :: Double -> Double
    round3 x = fromIntegral (round (x * 1000) :: Int) / 1000
