module StatsTest (test_statsSummarize, test_statsNearestSigned, test_statsPositiveSteps, test_statsLinearFit) where

import Data.Bifunctor (bimap)
import Stats (Summary (Summary), linearFit, nearestSigned, positiveSteps, summarize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_statsSummarize :: TestTree
test_statsSummarize =
  testGroup
    "Stats.summarize"
    [ testCase "has no summary for no data" $
        summarize [] @?= Nothing,
      testCase "summarizes a list" $
        summarize [2, 4, 4, 4, 5, 5, 7, 9] @?= Just (Summary 8 5 2 2 9)
    ]

test_statsNearestSigned :: TestTree
test_statsNearestSigned =
  testGroup
    "Stats.nearestSigned"
    [ testCase "is positive when late" $
        nearestSigned [1.0, 1.5] 1.52 @?= Just 0.020000000000000018,
      testCase "is negative when early" $
        nearestSigned [1.0, 1.5] 1.4 @?= Just (-0.10000000000000009),
      testCase "has no answer without references" $
        nearestSigned [] 1 @?= Nothing
    ]

test_statsPositiveSteps :: TestTree
test_statsPositiveSteps =
  testGroup
    "Stats.positiveSteps"
    [ testCase "skips equal consecutive values" $
        positiveSteps [0, 0, 0.5, 0.5, 1.5] @?= [0.5, 1.0]
    ]

test_statsLinearFit :: TestTree
test_statsLinearFit =
  testGroup
    "Stats.linearFit"
    [ testCase "finds an exact line" $
        fmap (bimap round3 round3) (linearFit [(100, 203), (101, 205), (103, 209)]) @?= Just (2, 3),
      testCase "needs two distinct x values" $ do
        linearFit [(1, 1)] @?= Nothing
        linearFit [(1, 1), (1, 2)] @?= Nothing
    ]

round3 :: Double -> Double
round3 x = fromIntegral (round (x * 1000) :: Int) / 1000
