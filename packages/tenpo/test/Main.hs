module Main (main) where

import Assets (fontBytes)
import Audio (metronomeBytes)
import Calibrate (autoTimes, clickTimes, matchWindow)
import Chart (Judgement (Good, Great, Perfect), Note (Note, noteLane, noteTime), Resolution (Hit, Missed), chart, expired, judgeDelta, pressLane)
import Clock (startClock, stepClock)
import Control.Exception (SomeException, try)
import Data.Bifunctor (bimap)
import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.Int (Int16)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust, isNothing)
import Data.Word (Word16)
import Stats (Summary (Summary), linearFit, nearestSigned, positiveSteps, summarize)
import Tenpo.ECS.GL.Font (GlyphInfo (glyphAdvance, glyphHeight, glyphWidth), Raster (Raster), printableAscii, rasterizeFont)
import Test.QuickCheck (Gen, choose, forAll, listOf, listOf1, vectorOf)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main =
  defaultMain $
    testGroup
      "tenpo"
      [ testGroup
          "Stats.summarize"
          [ testCase "has no summary for no data" $
              summarize [] @?= Nothing,
            testCase "summarizes a list" $
              summarize [2, 4, 4, 4, 5, 5, 7, 9] @?= Just (Summary 8 5 2 2 9)
          ],
        testGroup
          "Stats.nearestSigned"
          [ testCase "is positive when late" $
              nearestSigned [1.0, 1.5] 1.52 @?= Just 0.020000000000000018,
            testCase "is negative when early" $
              nearestSigned [1.0, 1.5] 1.4 @?= Just (-0.10000000000000009),
            testCase "has no answer without references" $
              nearestSigned [] 1 @?= Nothing
          ],
        testGroup
          "Stats.positiveSteps"
          [ testCase "skips equal consecutive values" $
              positiveSteps [0, 0, 0.5, 0.5, 1.5] @?= [0.5, 1.0]
          ],
        testGroup
          "Stats.linearFit"
          [ testCase "finds an exact line" $
              fmap (bimap round3 round3) (linearFit [(100, 203), (101, 205), (103, 209)]) @?= Just (2, 3),
            testCase "needs two distinct x values" $ do
              linearFit [(1, 1)] @?= Nothing
              linearFit [(1, 1), (1, 2)] @?= Nothing
          ],
        testGroup
          "Chart.judgeDelta"
          [ testCase "judges by absolute error" $ do
              judgeDelta 0.03 @?= Just Perfect
              judgeDelta (-0.07) @?= Just Great
              judgeDelta 0.11 @?= Just Good
              judgeDelta 0.13 @?= Nothing
          ],
        testGroup
          "Chart.pressLane"
          [ testCase "hits the closest unresolved note of the lane" $
              pressLane 1.98 0 notes (IntMap.fromList [(0, Hit Perfect 0)]) @?= Just (2, Perfect, 1.98 - 2.0),
            testCase "ignores other lanes" $
              pressLane 1.5 2 notes IntMap.empty @?= Nothing
          ],
        testGroup
          "Chart.expired"
          [ testCase "lists unresolved notes past the window" $
              expired 1.6 notes (IntMap.fromList [(1, Missed)]) @?= [0]
          ],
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
          ],
        testGroup
          "Chart.chart"
          [ testCase "has its notes in time order" $
              and (zipWith (<) (map noteTime chart) (drop 1 (map noteTime chart))) @?= True,
            testCase "uses only the four lanes, and all of them" $ do
              all (\n -> noteLane n >= 0 && noteLane n <= 3) chart @?= True
              [l | l <- [0 .. 3], any ((== l) . noteLane) chart] @?= [0 .. 3]
          ],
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
          ],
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
          ],
        testGroup
          "Calibrate.clickTimes"
          [ testCase "has sixteen clicks every half second from one second" $
              clickTimes @?= [1.0 + 0.5 * fromIntegral k | k <- [0 .. 15 :: Int]],
            testCase "keeps the match windows of neighbouring clicks apart" $
              all (\(a, b) -> b - a >= 2 * matchWindow) (zip clickTimes (drop 1 clickTimes)) @?= True,
            testCase "matches the clicks in assets/metronome.wav" $ do
              let rate = fromIntegral (le32 metronomeBytes 24) :: Double
                  peak from to = maximum [abs (sample metronomeBytes i) | i <- [floor (from * rate) .. floor (to * rate) - 1]]
                  loud = [peak t (t + 0.05) | t <- clickTimes]
                  quiet = [peak (t + 0.2) (t + 0.3) | t <- clickTimes]
              -- the file is canonical 16-bit mono PCM with a 44 byte header
              le32 metronomeBytes 16 @?= 16
              (le32 metronomeBytes 20 .&. 0xffff, le32 metronomeBytes 22 .&. 0xffff) @?= (1, 1)
              minimum loud > 10 * maximum quiet @?= True,
            testCase "has no click that the file ends before" $
              let seconds = fromIntegral (B.length metronomeBytes - 44) / 2 / fromIntegral (le32 metronomeBytes 24) :: Double
               in last clickTimes < seconds @?= True
          ],
        testGroup
          "Calibrate.autoTimes"
          [ testCase "has forty presses in time order" $ do
              length autoTimes @?= 40
              and (zipWith (<) autoTimes (drop 1 autoTimes)) @?= True,
            testCase "leaves room for the release after every press" $
              all (\(a, b) -> b - a > 0.1) (zip autoTimes (drop 1 autoTimes)) @?= True,
            testCase "adds an offset of less than one frame to a 200 ms grid" $
              all (\(k, t) -> let o = t - (1.0 + 0.2 * k) in o >= 0 && o < 0.0166 + 1e-9) (zip [0 ..] autoTimes) @?= True
          ],
        testGroup
          "the embedded font (M PLUS 2 Regular)"
          [ testCase "has a glyph for every printable ASCII character" $ do
              (_, drawn) <- rasterizeFont fontBytes 32 printableAscii
              map fst drawn @?= printableAscii,
            testCase "gives every glyph one byte per pixel" $ do
              (missing, drawn) <- rasterizeFont fontBytes 32 printableAscii
              all (\(Raster g pixels) -> B.length pixels == glyphWidth g * glyphHeight g) (missing : map snd drawn) @?= True,
            testCase "draws a letter with ink, and a space without pixels but with an advance" $ do
              (_, drawn) <- rasterizeFont fontBytes 32 printableAscii
              Just (Raster a aPixels) <- pure (lookup 'A' drawn)
              Just (Raster s sPixels) <- pure (lookup ' ' drawn)
              (glyphWidth a > 0, glyphHeight a > 0, glyphAdvance a > 0, B.any (> 0) aPixels) @?= (True, True, True, True)
              (glyphWidth s, glyphHeight s, B.length sPixels, glyphAdvance s > 0) @?= (0, 0, 0, True),
            testCase "draws a capital taller than a small x" $ do
              (_, drawn) <- rasterizeFont fontBytes 32 "Ax"
              let heightOf c = [glyphHeight g | (c', Raster g _) <- drawn, c' == c]
              (heightOf 'x' < heightOf 'A') @?= True,
            testCase "draws bigger glyphs at a bigger pixel height" $ do
              (_, small) <- rasterizeFont fontBytes 16 "A"
              (_, big) <- rasterizeFont fontBytes 64 "A"
              let heightOf drawn = [glyphHeight g | (_, Raster g _) <- drawn]
              and (zipWith (<) (heightOf small) (heightOf big)) @?= True,
            testCase "leaves out a repeated character and one the font does not have" $ do
              (_, drawn) <- rasterizeFont fontBytes 32 "AA\1114111"
              map fst drawn @?= "A",
            testCase "fails on bytes that are not a font" $
              do
                result <- try (rasterizeFont (B.pack [1, 2, 3]) 32 "A")
                case result of
                  Left (_ :: SomeException) -> pure ()
                  Right _ -> assertFailure "expected an exception"
          ],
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
              forAll genNotes $ \ns -> forAll genDelta $ \offset -> forAll (choose (0, 3)) $ \lane ->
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
                 in all (\i -> isNothing (judgeDelta (now - noteTime (ns !! i)))) gone
          ],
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
          ],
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
      ]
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

-- | A little-endian 32-bit number at a byte offset.
le32 :: B.ByteString -> Int -> Int
le32 bytes at = sum [fromIntegral (B.index bytes (at + k)) * 256 ^ k | k <- [0 .. 3]]

-- | The sample at an index of the canonical 16-bit PCM data (header: 44 bytes).
sample :: B.ByteString -> Int -> Int
sample bytes i =
  let lo = fromIntegral (B.index bytes (44 + 2 * i)) :: Word16
      hi = fromIntegral (B.index bytes (45 + 2 * i)) :: Word16
   in fromIntegral (fromIntegral (lo + 256 * hi) :: Int16)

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

genNotes :: Gen [Note]
genNotes = do
  n <- choose (1, 12)
  vectorOf n (Note . (\k -> 5 + fromIntegral k / 1000) <$> choose (-400, 400 :: Int) <*> choose (0, 3))

rank :: Maybe Judgement -> Int
rank (Just Perfect) = 0
rank (Just Great) = 1
rank (Just Good) = 2
rank Nothing = 3

-- | The element that has the smallest key.
minimumOn :: (Ord b) => (a -> b) -> [a] -> a
minimumOn key = foldr1 (\a b -> if key a <= key b then a else b)
