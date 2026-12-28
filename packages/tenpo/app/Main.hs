{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Assets (fontBytes, fontLicense)
import Audio (bgmBytes, playHit, songFinished, songPosition, startSong, withAudio)
import Calibrate (Mode (Auto, Manual), calibrate)
import Chart (Note (Note, noteLane, noteTime), Resolution (Hit, Missed), chart, expired, pressLane)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString.Char8 qualified as BC
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import Tenpo.ECS (Component, Parent (Parent), Query, bundle, query, queryMapWith_, runAccess_, runQuery, spawn, system)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GL.D2
  ( Rectangle (Rectangle),
    Text (Text),
    Transform (transformTranslation),
    Transform2D,
    V2 (V2),
    color,
    loadFont,
    printableAscii,
    render,
    transform2d,
  )
import Tenpo.ECS.GLFW
  ( Key (Key'D, Key'Escape, Key'F, Key'J, Key'K),
    Keys,
    Window (Window, windowClock, windowHeight, windowTitle, windowWidth),
    keyJustPressed,
    keyPressTime,
    runAccessGLFW,
    withGLFW,
  )

-- | Links an entity to its index in the chart.
newtype NoteRef = NoteRef Int

instance (MonadIO m) => Component m NoteRef

laneKeys :: [(Int, Key)]
laneKeys = [(0, Key'D), (1, Key'F), (2, Key'J), (3, Key'K)]

-- | The projection puts the origin at the bottom left, with y pointing up.
laneX :: Int -> Int
laneX lane = 220 + 120 * lane

judgeY :: Double
judgeY = 100

-- | Pixels per second of song time.
speed :: Double
speed = 300

offscreen :: Int
offscreen = -200

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [] -> withGLFW game
    ["calibrate"] -> withGLFW (calibrate Manual)
    ["calibrate", "--auto"] -> withGLFW (calibrate Auto)
    ["license"] -> BC.putStr fontLicense
    _ -> hPutStrLn stderr "usage: tenpo [calibrate [--auto] | license]" >> exitFailure

game :: IO ()
game = withAudio bgmBytes $ \audio -> do
  resolvedRef <- newIORef IntMap.empty
  runAccess_ $ do
    windowEntity <-
      spawn $
        bundle
          Window
            { windowTitle = "tenpo",
              windowWidth = 800,
              windowHeight = 600,
              windowClock = songPosition audio
            }

    -- Judgement line
    _ <-
      spawn $
        bundle (Rectangle 480 4)
          <> bundle (transform2d {transformTranslation = V2 400 (round judgeY)} :: Transform2D)
          <> bundle (color 1 1 1 1)
          <> bundle (Parent windowEntity)

    -- One entity per note; its position is derived from the song time.
    forM_ (zip [0 ..] chart) $ \(i, Note _ lane) ->
      spawn $
        bundle (Rectangle 80 16)
          <> bundle (transform2d {transformTranslation = V2 (laneX lane) offscreen} :: Transform2D)
          <> bundle (color (if even lane then 0.2 else 1) 0.6 (if even lane then 1 else 0.2) 1)
          <> bundle (Parent windowEntity)
          <> bundle (NoteRef i)

    -- The glyph texture needs the OpenGL context, which the window now has.
    font <- liftIO (loadFont fontBytes 32 printableAscii)
    _ <-
      spawn $
        bundle (Text font "tenpo")
          <> bundle (transform2d {transformTranslation = V2 20 550} :: Transform2D)
          <> bundle (color 1 1 1 1)
          <> bundle (Parent windowEntity)

    liftIO $ do
      putStrLn "Keys: D F J K. Escape quits."
      startSong audio

    runAccessGLFW $ do
      render
      -- The audio playback position is the game clock.
      now <- liftIO (songPosition audio)

      mKeys <- ECS.lookup @_ @Keys windowEntity
      forM_ mKeys $ \keys ->
        forM_ laneKeys $ \(lane, key) ->
          when (keyJustPressed key keys) . liftIO $ do
            playHit audio
            resolved <- readIORef resolvedRef
            case pressLane (fromMaybe now (keyPressTime key keys)) lane chart resolved of
              Just (i, j, d) -> do
                modifyIORef' resolvedRef (IntMap.insert i (Hit j d))
                putStrLn $ "lane " ++ show lane ++ ": " ++ show j ++ " (" ++ show (round (d * 1000) :: Int) ++ " ms)"
              Nothing -> putStrLn $ "lane " ++ show lane ++ ": no note"

      liftIO $ do
        resolved <- readIORef resolvedRef
        forM_ (expired now chart resolved) $ \i -> do
          modifyIORef' resolvedRef (IntMap.insert i Missed)
          putStrLn $ "lane " ++ show (noteLane (chart !! i)) ++ ": Miss"

      resolved <- liftIO (readIORef resolvedRef)
      _ <-
        system . runQuery $
          queryMapWith_
            ( \(NoteRef i) tr ->
                let n = chart !! i
                    y = case IntMap.lookup i resolved of
                      Just (Hit _ _) -> offscreen
                      _ -> round (judgeY + (noteTime n - now) * speed)
                 in (tr :: Transform2D) {transformTranslation = V2 (laneX (noteLane n)) y}
            )
            (query :: Query IO NoteRef)

      finished <- liftIO (songFinished audio)
      escape <- case mKeys of
        Just keys -> pure (keyJustPressed Key'Escape keys)
        Nothing -> pure False
      pure (finished || escape)
