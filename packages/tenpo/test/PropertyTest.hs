module PropertyTest (test_properties) where

import Chart (Judgement (Good, Great, Perfect), Note (Note, noteLane, noteTime), Resolution (Hit, Missed), Score (Score), applyResolution, expired, initialScore, judgeDelta, pressLane, resolutionPoints)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust, isNothing)
import Stats (Summary (Summary), linearFit, nearestSigned, positiveSteps, summarize)
import Test.QuickCheck (Gen, choose, forAll, listOf, listOf1, vectorOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

test_properties :: TestTree
test_properties =
  testGroup
    "properties"
    [ testProperty "linearFit recovers a line through distinct points" $
        forAll ((,,) <$> genSmall <*> genSmall <*> distinctXs) $ \(a, b, xs) ->
          case linearFit [(x, a * x + b) | x <- xs] of
            Just (slope, intercept) -> abs (slope - a) < 1e-6 && abs (intercept - b) < 1e-6
            Nothing -> False,
      testProperty "linearFit needs two distinct x values" $
        forAll ((,) <$> genSmall <*> listOf1 genSmall) $ \(x, ys) ->
          isNothing (linearFit [(x, y) | y <- ys]),
      testProperty "summarize keeps the mean between the extremes and the deviation non-negative" $
        forAll (listOf1 genSmall) $ \xs -> case summarize xs of
          Just (Summary n mean sd lo hi) -> n == length xs && lo <= mean + 1e-9 && mean <= hi + 1e-9 && sd >= 0
          Nothing -> False,
      testProperty "nearestSigned is no further from the time than any reference" $
        forAll ((,) <$> listOf1 genSmall <*> genSmall) $ \(refs, t) ->
          case nearestSigned refs t of
            Just d -> all (\r -> abs d <= abs (t - r)) refs
            Nothing -> False,
      testProperty "positiveSteps of an ascending list add up to the distance covered" $
        forAll ((,) <$> genSmall <*> listOf genSmall) $ \(x0, ds) ->
          let xs = scanl (+) x0 (map abs ds)
           in abs (sum (positiveSteps xs) - (last xs - x0)) < 1e-9,
      testProperty "judgeDelta treats early and late alike, and gets no better with distance" $
        forAll ((,) <$> genDelta <*> genDelta) $ \(a, b) ->
          judgeDelta a == judgeDelta (negate a)
            && (abs a > abs b || rank (judgeDelta a) <= rank (judgeDelta b)),
      testProperty "pressLane returns the closest unresolved note of the lane inside the window" $
        forAll genNotes $ \ns -> forAll genDelta $ \offset -> forAll (choose (0, 1)) $ \lane ->
          let now = 5 + offset
           in case pressLane now lane ns IntMap.empty of
                Nothing -> null [() | Note t l <- ns, l == lane, isJust (judgeDelta (now - t))]
                Just (i, _, d) ->
                  let candidates = [abs (now - t) | Note t l <- ns, l == lane, isJust (judgeDelta (now - t))]
                   in noteLane (ns !! i) == lane && d == now - noteTime (ns !! i) && abs d == minimum candidates,
      testProperty "a note is hit or expired, but never both" $
        forAll genNotes $ \ns -> forAll genDelta $ \offset ->
          let now = 5 + offset
              gone = expired now ns IntMap.empty
           in all (\i -> isNothing (judgeDelta (now - noteTime (ns !! i)))) gone,
      testProperty "the points are the sum of the points of the resolutions" $
        forAll (listOf genResolution) $ \rs ->
          let Score points combo = foldl (flip applyResolution) initialScore rs
           in points == sum (map resolutionPoints rs) && combo >= 0 && combo <= length rs
    ]

-- | Small whole numbers as Doubles, so that sums and products are exact.
genSmall :: Gen Double
genSmall = fromIntegral <$> choose (-50, 50 :: Int)

-- | At least two different x values.
distinctXs :: Gen [Double]
distinctXs = do
  a <- genSmall
  b <- (\d -> a + fromIntegral (d :: Int)) <$> choose (1, 20)
  rest <- listOf1 genSmall
  pure (a : b : rest)

-- | Time errors up to a quarter of a second, in thousandths.
genDelta :: Gen Double
genDelta = (/ 1000) . fromIntegral <$> choose (-250, 250 :: Int)

genResolution :: Gen Resolution
genResolution = do
  k <- choose (0, 3 :: Int)
  pure $ case k of
    0 -> Hit Perfect 0
    1 -> Hit Great 0
    2 -> Hit Good 0
    _ -> Missed

genNotes :: Gen [Note]
genNotes = do
  n <- choose (1, 12)
  vectorOf n (Note . (\k -> 5 + fromIntegral k / 1000) <$> choose (-400, 400 :: Int) <*> choose (0, 1))

rank :: Maybe Judgement -> Int
rank (Just Perfect) = 0
rank (Just Great) = 1
rank (Just Good) = 2
rank Nothing = 3
