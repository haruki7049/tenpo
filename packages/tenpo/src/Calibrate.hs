{-# LANGUAGE TypeApplications #-}

-- | @tenpo calibrate@: measure how early or late key presses are recorded.
--
-- A click track plays; the user presses a lane key along with each click.
-- The tool reports how far the recorded press times are from the clicks, and
-- how coarse the frame loop and the audio clock are.
module Calibrate (calibrate, clickTimes) where

import Audio (metronomeBytes, songFinished, songPosition, startSong, withAudio)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (mapMaybe)
import GHC.Clock (getMonotonicTimeNSec)
import Stats (Summary (Summary), nearestSigned, positiveSteps, summarize)
import Tenpo.ECS (bundle, runAccess_, spawn)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GL.D2 (render)
import Tenpo.ECS.GLFW
  ( Key (Key'D, Key'Escape, Key'F, Key'J, Key'K),
    Keys,
    Window (Window),
    keyJustPressed,
    runAccessGLFW,
  )
import Text.Printf (printf)

-- | When the clicks in @assets/metronome.wav@ sound, in seconds.
-- The file is generated to match this list.
clickTimes :: [Double]
clickTimes = [1.0 + 0.5 * fromIntegral k | k <- [0 .. 15 :: Int]]

-- | A press further than this from every click is ignored, in seconds.
matchWindow :: Double
matchWindow = 0.25

calibrate :: IO ()
calibrate = withAudio metronomeBytes $ \audio -> do
  frames <- newIORef []
  presses <- newIORef []
  putStrLn "Press D, F, J or K along with each click. Escape ends early."
  runAccess_ $ do
    windowEntity <- spawn (bundle (Window "tenpo calibration" 400 200))
    liftIO (startSong audio)
    runAccessGLFW $ do
      render
      -- Same order as the game: render, then read the clock.
      position <- liftIO (songPosition audio)
      wall <- liftIO ((/ 1e9) . fromIntegral <$> getMonotonicTimeNSec)
      liftIO (modifyIORef' frames ((wall, position) :))
      mKeys <- ECS.lookup @_ @Keys windowEntity
      forM_ [Key'D, Key'F, Key'J, Key'K] $ \key ->
        when (maybe False (keyJustPressed key) mKeys) . liftIO $ do
          modifyIORef' presses (position :)
          forM_ (nearestSigned clickTimes position) $ \delta ->
            printf "press at %.3f s: %+.1f ms\n" position (delta * 1000)
      finished <- liftIO (songFinished audio)
      pure (finished || maybe False (keyJustPressed Key'Escape) mKeys)
  recordedFrames <- reverse <$> readIORef frames
  recordedPresses <- reverse <$> readIORef presses
  report recordedPresses recordedFrames

report :: [Double] -> [(Double, Double)] -> IO ()
report presses frames = do
  putStrLn ""
  putStrLn "Press time minus click time (positive = late):"
  printSummary (summarize (mapMaybe matched presses))
  putStrLn "Frame interval (wall clock):"
  printSummary (summarize (map (* 1000) (positiveSteps (map fst frames))))
  putStrLn "Audio clock step (distinct consecutive values of the playback position):"
  printSummary (summarize (map (* 1000) (positiveSteps (map snd frames))))
  where
    matched press = case nearestSigned clickTimes press of
      Just delta | abs delta <= matchWindow -> Just (delta * 1000)
      _ -> Nothing

printSummary :: Maybe Summary -> IO ()
printSummary Nothing = putStrLn "  no data"
printSummary (Just (Summary n mean sd lo hi)) =
  printf "  n=%d mean=%.2f sd=%.2f min=%.2f max=%.2f (ms)\n" n mean sd lo hi
