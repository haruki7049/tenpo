-- | Small statistics helpers for the input calibration. Pure.
module Stats
  ( Summary (..),
    summarize,
    nearestSigned,
    positiveSteps,
  )
where

import Data.List (minimumBy)
import Data.Ord (comparing)

-- | Count, mean, standard deviation (of the population), minimum and maximum.
data Summary = Summary
  { summaryCount :: !Int,
    summaryMean :: !Double,
    summaryStdDev :: !Double,
    summaryMin :: !Double,
    summaryMax :: !Double
  }
  deriving (Eq, Show)

summarize :: [Double] -> Maybe Summary
summarize [] = Nothing
summarize xs = Just (Summary n mean (sqrt variance) (minimum xs) (maximum xs))
  where
    n = length xs
    mean = sum xs / fromIntegral n
    variance = sum [(x - mean) ^ (2 :: Int) | x <- xs] / fromIntegral n

-- | @t@ minus the closest reference time. Positive means @t@ is late.
nearestSigned :: [Double] -> Double -> Maybe Double
nearestSigned [] _ = Nothing
nearestSigned references t = Just (t - closest)
  where
    closest = minimumBy (comparing (\r -> abs (t - r))) references

-- | The increases between consecutive values, skipping equal ones. For a
-- clock that is read often, this is the size of its steps.
positiveSteps :: [Double] -> [Double]
positiveSteps xs = [b - a | (a, b) <- zip xs (drop 1 xs), b > a]
