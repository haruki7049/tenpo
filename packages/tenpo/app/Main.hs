{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Assets (fontBytes, fontLicense)
import Audio (bgmBytes, playHit, songFinished, songPosition, startSong, withAudio)
import Calibrate (Mode (Auto, Manual), calibrate)
import Chart
  ( Judgement (Good, Great, Perfect),
    Note (Note, noteLane, noteTime),
    Resolution (Hit, Missed),
    Score (scoreCombo, scorePoints),
    applyResolution,
    chart,
    expired,
    fadeAlpha,
    initialScore,
    pressLane,
    resolutionLabel,
  )
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString.Char8 qualified as BC
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import Tenpo.ECS (BundleT, Component, EntityID, Parent (Parent), Query, bundle, query, queryMapWith_, runAccess_, runQuery, spawn, system)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GL.D2
  ( Font,
    Material,
    Rectangle (Rectangle),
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
  ( Key (Key'Escape, Key'F, Key'J),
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
laneKeys = [(0, Key'F), (1, Key'J)]

-- | The projection puts the origin at the bottom left, with y pointing up.
laneX :: Int -> Int
laneX lane = 340 + 120 * lane

judgeY :: Double
judgeY = 100

-- | Pixels per second of song time.
speed :: Double
speed = 300

offscreen :: Int
offscreen = -200

-- | A text with its font, position and parent. White until it is given a color.
textBundle :: (MonadIO m) => Font -> String -> V2 Int -> EntityID -> BundleT m
textBundle font content position parent =
  bundle (Text font content)
    <> bundle (transform2d {transformTranslation = position} :: Transform2D)
    <> bundle (color 1 1 1 1)
    <> bundle (Parent parent)

-- | The color of a judgement, with the given opacity.
resolutionColor :: Resolution -> Float -> Material
resolutionColor (Hit Perfect _) = color 1 0.9 0.2
resolutionColor (Hit Great _) = color 0.3 1 0.4
resolutionColor (Hit Good _) = color 0.4 0.7 1
resolutionColor Missed = color 1 0.3 0.3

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
  scoreRef <- newIORef initialScore
  -- The last resolution, and the song time it was given at.
  lastRef <- newIORef Nothing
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

    scoreEntity <- spawn (textBundle font "" (V2 560 550) windowEntity)
    comboEntity <- spawn (textBundle font "" (V2 20 500) windowEntity)
    judgementEntity <- spawn (textBundle font "" (V2 340 60) windowEntity)

    liftIO $ do
      putStrLn "Keys: F J. Escape quits."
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
                modifyIORef' scoreRef (applyResolution (Hit j d))
                writeIORef lastRef (Just (Hit j d, fromMaybe now (keyPressTime key keys)))
                putStrLn $ "lane " ++ show lane ++ ": " ++ show j ++ " (" ++ show (round (d * 1000) :: Int) ++ " ms)"
              Nothing -> putStrLn $ "lane " ++ show lane ++ ": no note"

      liftIO $ do
        resolved <- readIORef resolvedRef
        forM_ (expired now chart resolved) $ \i -> do
          modifyIORef' resolvedRef (IntMap.insert i Missed)
          modifyIORef' scoreRef (applyResolution Missed)
          writeIORef lastRef (Just (Missed, now))
          putStrLn $ "lane " ++ show (noteLane (chart !! i)) ++ ": Miss"

      score <- liftIO (readIORef scoreRef)
      lastResolution <- liftIO (readIORef lastRef)
      ECS.insert scoreEntity (bundle (Text font ("Score " ++ show (scorePoints score))))
      ECS.insert comboEntity (bundle (Text font (if scoreCombo score > 0 then show (scoreCombo score) ++ " combo" else "")))
      forM_ lastResolution $ \(r, since) ->
        ECS.insert judgementEntity $
          bundle (Text font (resolutionLabel r))
            <> bundle (resolutionColor r (realToFrac (fadeAlpha now since)))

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
