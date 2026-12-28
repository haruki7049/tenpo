module ChartTest
  ( test_chartJudgeDelta,
    test_chartPressLane,
    test_chartExpired,
    test_chartJudgeDeltaEdges,
    test_chartChart,
    test_chartPressLaneMore,
    test_chartExpiredMore,
    test_chartScore,
  )
where

import Assets (defaultChart)
import Chart
  ( Judgement (Good, Great, Perfect),
    Note (Note, noteLane, noteTime),
    Resolution (Hit, Missed),
    Score (Score),
    applyResolution,
    expired,
    fadeAlpha,
    initialScore,
    judgeDelta,
    pressLane,
    resolutionLabel,
    resolutionPoints,
  )
import ChartFile (ChartFile (chartNotes))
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
    "the default chart"
    [ testCase "has its notes in time order" $
        and (zipWith (<) (map noteTime chart) (drop 1 (map noteTime chart))) @?= True,
      testCase "uses only the two lanes, and both of them" $ do
        all (\n -> noteLane n >= 0 && noteLane n <= 1) chart @?= True
        [l | l <- [0 .. 1], any ((== l) . noteLane) chart] @?= [0 .. 1]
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

test_chartScore :: TestTree
test_chartScore =
  testGroup
    "Chart score and combo"
    [ testCase "gives 300, 200, 100 and 0 points" $
        map resolutionPoints [Hit Perfect 0, Hit Great 0, Hit Good 0, Missed] @?= [300, 200, 100, 0],
      testCase "continues the combo with Perfect and Great" $
        foldl (flip applyResolution) initialScore [Hit Great 0, Hit Perfect 0, Hit Perfect 0] @?= Score 800 3,
      testCase "ends the combo with Good" $
        foldl (flip applyResolution) initialScore [Hit Perfect 0, Hit Perfect 0, Hit Good 0] @?= Score 700 0,
      testCase "ends the combo with a miss, and keeps the points" $
        foldl (flip applyResolution) initialScore [Hit Perfect 0, Missed] @?= Score 300 0,
      testCase "starts the combo again after it ended" $
        foldl (flip applyResolution) initialScore [Hit Perfect 0, Missed, Hit Great 0, Hit Perfect 0] @?= Score 800 2,
      testCase "names the resolutions" $
        map resolutionLabel [Hit Perfect 0, Hit Great 0, Hit Good 0, Missed] @?= ["Perfect", "Great", "Good", "Miss"],
      testCase "fades the last judgement out in half a second" $ do
        fadeAlpha 10 10 @?= 1
        fadeAlpha 10.25 10 @?= 0.5
        fadeAlpha 10.5 10 @?= 0
        fadeAlpha 11 10 @?= 0
        fadeAlpha 9.9 10 @?= 1
    ]

-- | The notes of the chart that the game plays by default.
chart :: [Note]
chart = chartNotes defaultChart
