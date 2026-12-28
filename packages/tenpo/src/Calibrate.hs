{-# LANGUAGE TypeApplications #-}

-- | @tenpo calibrate@: measure how early or late key presses are recorded.
--
-- Manual mode: a click track plays and the user presses a lane key along with
-- each click. The report shows how far the recorded press times are from the
-- clicks. This includes the user's own timing noise.
--
-- Auto mode (@--auto@): no user. Key events are handed to the window with
-- 'injectKey' at known times, so the report shows the latency and the jitter
-- of the code from the key callback on. The operating system and the
-- compositor are not part of the path: their delay is not measured.
module Calibrate (Mode (..), calibrate, clickTimes, autoTimes, matchWindow) where

import Audio (metronomeBytes, songFinished, songPosition, songPositionRaw, startSong, withAudio)
import Control.Concurrent (forkIO, threadDelay, yield)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, mapMaybe)
import GHC.Clock (getMonotonicTimeNSec)
import Stats (Summary (Summary), linearFit, nearestSigned, positiveSteps, summarize)
import Tenpo.ECS (bundle, runAccess_, spawn)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GL.D2 (render)
import Tenpo.ECS.GLFW
  ( Key (Key'D, Key'Escape, Key'F, Key'J, Key'K),
    KeyState (KeyState'Pressed, KeyState'Released),
    Keys,
    RawWindow,
    Window (Window),
    injectKey,
    keyJustPressed,
    keyPressTime,
    runAccessGLFW,
  )
import Text.Printf (printf)

data Mode = Manual | Auto
  deriving (Eq, Show)

-- | When the clicks in @assets/metronome.wav@ sound, in seconds.
-- The file is generated to match this list.
clickTimes :: [Double]
clickTimes = [1.0 + 0.5 * fromIntegral k | k <- [0 .. 15 :: Int]]

-- | A press further than this from every click is ignored, in seconds.
matchWindow :: Double
matchWindow = 0.25

-- | Seconds after the song starts at which auto mode presses a key. The small
-- extra offsets sweep the phase against the 60 Hz frames and the audio clock.
autoTimes :: [Double]
autoTimes = [1.0 + 0.2 * fromIntegral k + 0.0166 * fraction (fromIntegral k * 0.6180339887) | k <- [0 .. 39 :: Int]]
  where
    fraction x = x - fromIntegral (floor x :: Int)

-- | The frame at which auto mode starts the song.
startFrame :: Int
startFrame = 30

nowSeconds :: IO Double
nowSeconds = (/ 1e9) . fromIntegral <$> getMonotonicTimeNSec

-- | Sleep until the monotonic time @target@, spinning for the last 2 ms.
sleepUntil :: Double -> IO ()
sleepUntil target = do
  now <- nowSeconds
  let remaining = target - now
  if remaining <= 0
    then pure ()
    else do
      if remaining > 0.003 then threadDelay (floor ((remaining - 0.002) * 1e6)) else yield
      sleepUntil target

-- | Press and release @d@ at each of 'autoTimes' after @start@, logging the
-- time just before each press is injected.
injectKeys :: RawWindow -> Double -> IORef [Double] -> IO ()
injectKeys raw start injections = forM_ autoTimes $ \t -> do
  let deadline = start + t
  sleepUntil deadline
  wall <- nowSeconds
  injectKey raw Key'D KeyState'Pressed
  modifyIORef' injections (wall :)
  threadDelay 30000
  injectKey raw Key'D KeyState'Released

calibrate :: Mode -> IO ()
calibrate mode = withAudio metronomeBytes $ \audio -> do
  frames <- newIORef []
  rawLog <- newIORef []
  presses <- newIORef []
  injections <- newIORef []
  frameCount <- newIORef (0 :: Int)
  started <- newIORef (mode == Manual)
  case mode of
    Manual -> putStrLn "Press D, F, J or K along with each click. Escape ends early."
    Auto -> putStrLn "Auto mode: key events are injected into the window for about 10 s."
  runAccess_ $ do
    windowEntity <- spawn (bundle (Window "tenpo calibration" 400 200 (songPosition audio)))
    when (mode == Manual) (liftIO (startSong audio))
    runAccessGLFW $ do
      render
      -- Same order as the game: render, then read the clock.
      position <- liftIO (songPosition audio)
      wall <- liftIO nowSeconds
      n <- liftIO (atomicModifyIORef' frameCount (\c -> (c + 1, c)))
      when (mode == Auto && n == startFrame) $ do
        mRaw <- ECS.lookup @_ @RawWindow windowEntity
        liftIO $ forM_ mRaw $ \raw -> do
          start <- nowSeconds
          startSong audio
          writeIORef started True
          _ <- forkIO (injectKeys raw start injections)
          pure ()
      isStarted <- liftIO (readIORef started)
      when isStarted . liftIO $ do
        modifyIORef' frames ((wall, position) :)
        raw <- songPositionRaw audio
        modifyIORef' rawLog ((position, raw) :)
      mKeys <- ECS.lookup @_ @Keys windowEntity
      let keysToWatch = if mode == Manual then [Key'D, Key'F, Key'J, Key'K] else [Key'D]
      forM_ keysToWatch $ \key ->
        when (isStarted && maybe False (keyJustPressed key) mKeys) . liftIO $ do
          let stamped = fromMaybe position (mKeys >>= keyPressTime key)
          modifyIORef' presses ((wall, stamped) :)
          when (mode == Manual) . forM_ (nearestSigned clickTimes stamped) $ \delta ->
            printf "press at %.3f s: %+.1f ms\n" stamped (delta * 1000)
      finished <- liftIO (songFinished audio)
      pure ((isStarted && finished) || maybe False (keyJustPressed Key'Escape) mKeys)
  recordedFrames <- reverse <$> readIORef frames
  recordedRaw <- reverse <$> readIORef rawLog
  recordedPresses <- reverse <$> readIORef presses
  recordedInjections <- reverse <$> readIORef injections
  case mode of
    Manual -> reportManual (map snd recordedPresses) recordedFrames
    Auto -> reportAuto recordedInjections recordedPresses recordedFrames
  reportRaw recordedRaw

reportManual :: [Double] -> [(Double, Double)] -> IO ()
reportManual presses frames = do
  putStrLn ""
  putStrLn "Press time minus click time (positive = late):"
  printSummary (summarize (mapMaybe matched presses))
  reportClock frames
  where
    matched press = case nearestSigned clickTimes press of
      Just delta | abs delta <= matchWindow -> Just (delta * 1000)
      _ -> Nothing

reportClock :: [(Double, Double)] -> IO ()
reportClock frames = do
  putStrLn "Frame interval (wall clock):"
  printSummary (summarize (map (* 1000) (positiveSteps (map fst frames))))
  putStrLn "Song clock step (distinct consecutive values of the song position):"
  printSummary (summarize (map (* 1000) (positiveSteps (map snd frames))))

-- | @injections@ are the wall times the keys were sent, @presses@ and
-- @frames@ are (wall time, song position) pairs.
reportAuto :: [Double] -> [(Double, Double)] -> [(Double, Double)] -> IO ()
reportAuto injections presses frames = do
  putStrLn ""
  printf "keys sent: %d, presses seen: %d\n" (length injections) (length presses)
  let pairs = zip injections presses
  putStrLn "Input latency (press seen at a frame minus key sent, wall clock):"
  printSummary (summarize [(seen - sent) * 1000 | (sent, (seen, _)) <- pairs])
  case linearFit [(w, p) | (w, p) <- frames, p > 0] of
    Nothing -> putStrLn "not enough frames to fit the audio clock"
    Just (slope, intercept) -> do
      printf "Audio clock vs wall clock: slope %.6f\n" slope
      putStrLn "Audio clock error (reading minus fitted line):"
      printSummary (summarize [(p - (slope * w + intercept)) * 1000 | (w, p) <- frames, p > 0])
      putStrLn "What the game sees (recorded song position minus the fitted position of the key press):"
      printSummary (summarize [(p - (slope * sent + intercept)) * 1000 | (sent, (_, p)) <- pairs])
  reportClock frames

printSummary :: Maybe Summary -> IO ()
printSummary Nothing = putStrLn "  no data"
printSummary (Just (Summary n mean sd lo hi)) =
  printf "  n=%d mean=%.2f sd=%.2f min=%.2f max=%.2f (ms)\n" n mean sd lo hi

-- | @readings@ are (song clock, raw audio position) pairs taken together.
-- Readings where the raw position is 0 (before the audio moves, or after the
-- song stopped) are left out. The
-- song clock is built from the raw readings, so the first summary shows how
-- far it stays from them, and the second what the raw steps are.
reportRaw :: [(Double, Double)] -> IO ()
reportRaw allReadings = do
  let readings = filter ((> 0) . snd) allReadings
  putStrLn "Song clock minus raw audio position (the mean is 0 by construction, the sd is the raw steps):"
  printSummary (summarize [(p - r) * 1000 | (p, r) <- readings])
  putStrLn "Raw audio position step (distinct consecutive values):"
  printSummary (summarize (map (* 1000) (positiveSteps (map snd readings))))
