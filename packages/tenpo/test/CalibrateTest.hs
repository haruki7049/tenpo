module CalibrateTest (test_calibrateClickTimes, test_calibrateAutoTimes) where

import Audio (metronomeBytes)
import Calibrate (autoTimes, clickTimes, matchWindow)
import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.Int (Int16)
import Data.Word (Word16)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_calibrateClickTimes :: TestTree
test_calibrateClickTimes =
  testGroup
    "Calibrate.clickTimes"
    [ testCase "has sixteen clicks every half second from one second" $
        clickTimes @?= [1.0 + 0.5 * fromIntegral k | k <- [0 .. 15 :: Int]],
      testCase "keeps the match windows of neighbouring clicks apart" $
        all (\(a, b) -> b - a >= 2 * matchWindow) (zip clickTimes (drop 1 clickTimes)) @?= True,
      testCase "matches the clicks in assets/audio/metronome.wav" $ do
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
    ]

test_calibrateAutoTimes :: TestTree
test_calibrateAutoTimes =
  testGroup
    "Calibrate.autoTimes"
    [ testCase "has forty presses in time order" $ do
        length autoTimes @?= 40
        and (zipWith (<) autoTimes (drop 1 autoTimes)) @?= True,
      testCase "leaves room for the release after every press" $
        all (\(a, b) -> b - a > 0.1) (zip autoTimes (drop 1 autoTimes)) @?= True,
      testCase "adds an offset of less than one frame to a 200 ms grid" $
        all (\(k, t) -> let o = t - (1.0 + 0.2 * k) in o >= 0 && o < 0.0166 + 1e-9) (zip [0 ..] autoTimes) @?= True
    ]

-- | A little-endian 32-bit number at a byte offset.
le32 :: B.ByteString -> Int -> Int
le32 bytes at = sum [fromIntegral (B.index bytes (at + k)) * 256 ^ k | k <- [0 .. 3]]

-- | The sample at an index of the canonical 16-bit PCM data (header: 44 bytes).
sample :: B.ByteString -> Int -> Int
sample bytes i =
  let lo = fromIntegral (B.index bytes (44 + 2 * i)) :: Word16
      hi = fromIntegral (B.index bytes (45 + 2 * i)) :: Word16
   in fromIntegral (fromIntegral (lo + 256 * hi) :: Int16)
