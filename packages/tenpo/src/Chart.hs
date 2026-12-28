-- | Pure chart and judgement logic. No IO and no engine types, so it can be
-- tested without a window or an audio device.
module Chart
  ( Note (..),
    Judgement (..),
    Resolution (..),
    Resolved,
    chart,
    judgeDelta,
    pressLane,
    expired,
  )
where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (minimumBy)
import Data.Ord (comparing)

-- | A note: the song time (seconds) at which it should be hit, and its lane.
data Note = Note
  { noteTime :: !Double,
    noteLane :: !Int
  }
  deriving (Eq, Show)

data Judgement = Perfect | Great | Good
  deriving (Eq, Show)

-- | How a note ended up: hit with a judgement and a signed time error
-- (positive means late), or missed.
data Resolution = Hit Judgement Double | Missed
  deriving (Eq, Show)

-- | Resolved notes, keyed by their index in the chart.
type Resolved = IntMap Resolution

-- | The prototype chart: ten notes, one every half second, alternating between the two lanes.
chart :: [Note]
chart = [Note (1.5 + 0.5 * fromIntegral i) (i `mod` 2) | i <- [0 .. 9 :: Int]]

-- | Judge an absolute time error in seconds.
judgeDelta :: Double -> Maybe Judgement
judgeDelta d
  | a <= 0.04 = Just Perfect
  | a <= 0.08 = Just Great
  | a <= 0.12 = Just Good
  | otherwise = Nothing
  where
    a = abs d

-- | A key press in a lane at song time @now@. Picks the closest unresolved
-- note of that lane inside the judgement window.
pressLane :: Double -> Int -> [Note] -> Resolved -> Maybe (Int, Judgement, Double)
pressLane now lane notes resolved =
  case [ (i, j, now - noteTime n)
       | (i, n) <- zip [0 ..] notes,
         noteLane n == lane,
         not (IntMap.member i resolved),
         Just j <- [judgeDelta (now - noteTime n)]
       ] of
    [] -> Nothing
    cs -> Just (minimumBy (comparing (\(_, _, d) -> abs d)) cs)

-- | Indices of unresolved notes that have passed the judgement window.
expired :: Double -> [Note] -> Resolved -> [Int]
expired now notes resolved =
  [ i
  | (i, n) <- zip [0 ..] notes,
    not (IntMap.member i resolved),
    now - noteTime n > 0.12
  ]
