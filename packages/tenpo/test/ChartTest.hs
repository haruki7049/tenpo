module ChartTest
  ( test_chartJudgeDelta,
    test_chartPressLane,
    test_chartExpired,
    test_chartJudgeDeltaEdges,
    test_chartChart,
    test_chartPressLaneMore,
    test_chartExpiredMore,
  )
where

import Chart (Judgement (Good, Great, Perfect), Note (Note, noteLane, noteTime), Resolution (Hit, Missed), chart, expired, judgeDelta, pressLane)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_chartJudgeDelta :: TestTree
test_chartJudgeDelta =
  testGroup
    "Chart.judgeDelta"
    [ testCase "judges by absolute error" $ do
        judgeDelta 0.03 @?= Just Perfect
        judgeDelta (-0.07) @?= Just Great
        judgeDelta 0.11 @?= Just Good
        judgeDelta 0.13 @?= Nothing
    ]

test_chartPressLane :: TestTree
test_chartPressLane =
  testGroup
    "Chart.pressLane"
    [ testCase "hits the closest unresolved note of the lane" $
        pressLane 1.98 0 notes (IntMap.fromList [(0, Hit Perfect 0)]) @?= Just (2, Perfect, 1.98 - 2.0),
      testCase "ignores other lanes" $
        pressLane 1.5 2 notes IntMap.empty @?= Nothing
    ]

test_chartExpired :: TestTree
test_chartExpired =
  testGroup
    "Chart.expired"
    [ testCase "lists unresolved notes past the window" $
        expired 1.6 notes (IntMap.fromList [(1, Missed)]) @?= [0]
    ]

test_chartJudgeDeltaEdges :: TestTree
test_chartJudgeDeltaEdges =
  testGroup
    "Chart.judgeDelta, edges"
    [ testCase "treats the limits of the windows as inside" $ do
        judgeDelta 0 @?= Just Perfect
        judgeDelta 0.04 @?= Just Perfect
        judgeDelta 0.08 @?= Just Great
        judgeDelta 0.12 @?= Just Good,
      testCase "rejects just beyond the last window" $
        judgeDelta 0.121 @?= Nothing,
      testCase "judges early and late presses alike" $
        all (\d -> judgeDelta d == judgeDelta (negate d)) [0, 0.01, 0.05, 0.1, 0.119, 0.2] @?= True
    ]

test_chartChart :: TestTree
test_chartChart =
  testGroup
    "Chart.chart"
    [ testCase "has its notes in time order" $
        and (zipWith (<) (map noteTime chart) (drop 1 (map noteTime chart))) @?= True,
      testCase "uses only the four lanes, and all of them" $ do
        all (\n -> noteLane n >= 0 && noteLane n <= 3) chart @?= True
        [l | l <- [0 .. 3], any ((== l) . noteLane) chart] @?= [0 .. 3]
    ]

test_chartPressLaneMore :: TestTree
test_chartPressLaneMore =
  testGroup
    "Chart.pressLane, more"
    [ testCase "picks the closer of two notes in a lane" $
        pressLane 1.07 0 [Note 1.0 0, Note 1.1 0] IntMap.empty @?= Just (1, Perfect, 1.07 - 1.1),
      testCase "reports a late press as a positive error" $
        fmap (\(_, _, d) -> d > 0) (pressLane 2.05 1 [Note 2.0 1] IntMap.empty) @?= Just True,
      testCase "reports an early press as a negative error" $
        fmap (\(_, _, d) -> d < 0) (pressLane 1.95 1 [Note 2.0 1] IntMap.empty) @?= Just True,
      testCase "does not hit a note that is already resolved" $
        pressLane 2.0 1 [Note 2.0 1] (IntMap.fromList [(0, Missed)]) @?= Nothing,
      testCase "does not hit a note outside the window" $
        pressLane 2.2 1 [Note 2.0 1] IntMap.empty @?= Nothing,
      testCase "returns Nothing for an empty chart" $
        pressLane 1.0 0 [] IntMap.empty @?= Nothing
    ]

test_chartExpiredMore :: TestTree
test_chartExpiredMore =
  testGroup
    "Chart.expired, more"
    [ testCase "does not list a note that is hit" $
        expired 5 [Note 1 0] (IntMap.fromList [(0, Hit Perfect 0)]) @?= [],
      testCase "does not list a note still inside the window" $
        expired 2.11 [Note 2.0 0] IntMap.empty @?= [],
      testCase "lists a note just beyond the window" $
        expired 2.13 [Note 2.0 0] IntMap.empty @?= [0],
      testCase "lists the indices in ascending order" $
        expired 10 [Note 1 0, Note 2 1, Note 3 2] (IntMap.fromList [(1, Missed)]) @?= [0, 2],
      testCase "agrees with pressLane: a note is either pressable or expired, never both" $ do
        let deltas = [-0.1, 0, 0.05, 0.1, 0.119, 0.121, 0.2]
            check d =
              let now = 2.0 + d
                  pressable = isJust (pressLane now 0 [Note 2.0 0] IntMap.empty)
                  gone = expired now [Note 2.0 0] IntMap.empty == [0]
               in not (pressable && gone)
        all check deltas @?= True
    ]

notes :: [Note]
notes = [Note 1.0 0, Note 1.5 1, Note 2.0 0]
