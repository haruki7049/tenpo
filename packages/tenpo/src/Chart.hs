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
    Score (..),
    initialScore,
    resolutionPoints,
    resolutionLabel,
    applyResolution,
    fadeAlpha,
    fadeSeconds,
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

-- | The score and the combo of a play.
data Score = Score
  { scorePoints :: !Int,
    -- | The notes in a row that were hit as Perfect or Great.
    scoreCombo :: !Int
  }
  deriving (Eq, Show)

initialScore :: Score
initialScore = Score 0 0

-- | The points of one resolved note: 300 for Perfect, 200 for Great, 100 for
-- Good and nothing for a miss.
resolutionPoints :: Resolution -> Int
resolutionPoints (Hit Perfect _) = 300
resolutionPoints (Hit Great _) = 200
resolutionPoints (Hit Good _) = 100
resolutionPoints Missed = 0

-- | The name of a resolution, as it is shown.
resolutionLabel :: Resolution -> String
resolutionLabel (Hit j _) = show j
resolutionLabel Missed = "Miss"

-- | Add a resolved note to the score. A Perfect or a Great continues the
-- combo; a Good or a miss ends it.
applyResolution :: Resolution -> Score -> Score
applyResolution r (Score points combo) =
  Score (points + resolutionPoints r) $ case r of
    Hit Perfect _ -> combo + 1
    Hit Great _ -> combo + 1
    Hit Good _ -> 0
    Missed -> 0

-- | How long the last judgement takes to fade out, in seconds.
fadeSeconds :: Double
fadeSeconds = 0.5

-- | The opacity of the last judgement, from 1 at the time it was given down to
-- 0 after 'fadeSeconds'.
fadeAlpha :: Double -> Double -> Double
fadeAlpha now since = max 0 (min 1 (1 - (now - since) / fadeSeconds))
