module ClockTest (test_clockStepClock, test_theChartPlayedAgainstTheSongClock) where

import Assets (defaultChart)
import Chart (Judgement (Perfect), Note (Note, noteTime), Resolution (Hit), expired, pressLane)
import ChartFile (ChartFile (chartNotes))
import Clock (startClock, stepClock)
import Data.IntMap.Strict qualified as IntMap
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_clockStepClock :: TestTree
test_clockStepClock =
  testGroup
    "Clock.stepClock"
    [ testCase "starts from the first raw reading" $
        snd (stepClock 0.5 100.5 (startClock 100)) @?= 0.5,
      testCase "moves smoothly although the raw reading moves in steps" $ do
        let positions = map fst (simulate 600)
            jumps = [abs (b - a - 0.0166) | (a, b) <- zip positions (drop 1 positions)]
        maximum (drop 100 jumps) < 0.0005 @?= True,
      testCase "stays within one step of the true position" $ do
        let errors = [p - t | (p, t) <- drop 100 (simulate 600)]
        all (\e -> e > -0.00533 && e <= 0.0005) errors @?= True,
      testCase "ignores a raw reading that jumps" $ do
        let (settled, _) = foldl (\(s, _) k -> stepClock (0.0166 * k) (100 + 0.0166 * k) s) (startClock 100, 0) [1 .. 200]
            (_, jumped) = stepClock 0 (100 + 0.0166 * 201) settled
        abs (jumped - 0.0166 * 201) < 0.0005 @?= True
    ]

test_theChartPlayedAgainstTheSongClock :: TestTree
test_theChartPlayedAgainstTheSongClock =
  testGroup
    "the chart played against the song clock"
    [ testCase "judges a player who presses on the beat of every note as Perfect" $ do
        let frames = simulate 600
            step resolved (i, Note t lane) =
              let (stamp, _) = minimumOn (\(_, true) -> abs (true - t)) frames
               in case pressLane stamp lane chart resolved of
                    Just (j, judgement, d) | j == i -> (IntMap.insert j (Hit judgement d) resolved, Just judgement)
                    _ -> (resolved, Nothing)
            results = scanl (\(r, _) n -> step r n) (IntMap.empty, Nothing) (zip [0 ..] chart)
        map snd (drop 1 results) @?= replicate (length chart) (Just Perfect),
      testCase "expires every note for a player who never presses" $
        expired (noteTime (last chart) + 0.2) chart IntMap.empty @?= [0 .. length chart - 1],
      testCase "expires nothing before the first note is due" $
        expired (minimum (map noteTime chart)) chart IntMap.empty @?= []
    ]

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

-- | The element that has the smallest key.
minimumOn :: (Ord b) => (a -> b) -> [a] -> a
minimumOn key = foldr1 (\a b -> if key a <= key b then a else b)

-- | The notes of the chart that the game plays by default.
chart :: [Note]
chart = chartNotes defaultChart
