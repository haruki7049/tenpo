{-# LANGUAGE OverloadedStrings #-}

-- | The chart file: JSON that places notes on beats. It is turned into notes
-- on the song clock (seconds) when it is read, so the judgement logic of
-- "Chart" does not know about beats. No IO.
--
-- > {
-- >   "title": "Prototype",
-- >   "bpm": 120,
-- >   "offset": 1.5,
-- >   "lanes": 2,
-- >   "notes": [{ "beat": 0, "lane": 0 }, { "beat": 1, "lane": 1 }]
-- > }
--
-- @offset@ is the song time, in seconds, of beat 0. A note is at
-- @offset + beat * 60 / bpm@. JSON has no comments; fields that are not listed
-- here are ignored, so a @"comment"@ field can carry a note. A note gives its
-- position as @beat@ only; a @time@ field is ignored like any other.
--
-- The optional @song@ is the audio file of the chart, a path relative to the
-- directory of the chart file. It must stay inside that directory: an absolute
-- path, or a path that climbs out with @..@, is refused. Without it the game
-- plays its embedded song. The file itself is not read here; see
-- 'chartSongPath'.
module ChartFile
  ( ChartFile (..),
    parseChart,
    chartSongPath,
  )
where

import Chart (Note (Note, noteTime))
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (parseJSON), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (sortOn)
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (</>))

-- | A chart that was read and checked.
data ChartFile = ChartFile
  { chartTitle :: String,
    chartBpm :: Double,
    -- | The song time of beat 0, in seconds.
    chartOffset :: Double,
    -- | The number of lanes; every note is in @0 .. chartLanes - 1@.
    chartLanes :: Int,
    -- | The notes in the order of their time.
    chartNotes :: [Note],
    -- | The audio file, relative to the directory of the chart file.
    chartSong :: Maybe FilePath
  }
  deriving (Eq, Show)

-- | A note as it is written in the file.
data RawNote = RawNote Double Int

instance FromJSON RawNote where
  parseJSON = withObject "note" $ \o ->
    RawNote <$> o .: "beat" <*> o .: "lane"

instance FromJSON ChartFile where
  parseJSON = withObject "chart" $ \o -> do
    title <- o .: "title"
    bpm <- o .: "bpm"
    offset <- o .: "offset"
    lanes <- o .: "lanes"
    raws <- o .: "notes"
    song <- o .:? "song"
    unless (finite bpm && bpm > 0) $ fail "bpm must be a number above 0"
    unless (finite offset) $ fail "offset must be a number"
    unless (lanes >= 1) $ fail "lanes must be at least 1"
    traverse_ checkSong song
    notes <- traverse (toNote bpm offset lanes) (zip [0 :: Int ..] raws)
    -- 'sortOn' is stable, so notes at the same time keep their order.
    pure (ChartFile title bpm offset lanes (sortOn noteTime notes) song)

toNote :: Double -> Double -> Int -> (Int, RawNote) -> Parser Note
toNote bpm offset lanes (i, RawNote beat lane) = do
  let prefix = "notes[" ++ show i ++ "]: "
      time = offset + beat * 60 / bpm
  unless (finite beat && beat >= 0) $ fail (prefix ++ "beat must be a number of at least 0")
  unless (lane >= 0 && lane < lanes) $
    fail (prefix ++ "lane " ++ show lane ++ " is outside 0.." ++ show (lanes - 1))
  unless (finite time) $ fail (prefix ++ "the time of the note is not a finite number")
  pure (Note time lane)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

-- | Read a chart from JSON. The error says what is wrong and where.
parseChart :: ByteString -> Either String ChartFile
parseChart = eitherDecodeStrict'

-- | Refuse a @song@ that is empty, absolute, or leaves the directory of the
-- chart file. The check follows the names only: a link inside the directory
-- may still point out of it.
checkSong :: FilePath -> Parser ()
checkSong path = do
  when (null path) $ fail "song must not be empty"
  when (isAbsolute path) $ fail "song must be a relative path"
  unless (staysInside path) $ fail "song must stay inside the directory of the chart file"

-- | Whether a relative path never climbs above its starting directory.
staysInside :: FilePath -> Bool
staysInside = go 0 . splitDirectories
  where
    go :: Int -> [FilePath] -> Bool
    go _ [] = True
    go depth (c : cs)
      | c == ".." = depth > 0 && go (depth - 1) cs
      | c == "." = go depth cs
      | otherwise = go (depth + 1) cs

-- | Where the song of a chart is: next to the chart file, whose path is given.
-- 'Nothing' when the chart names no song.
chartSongPath :: FilePath -> ChartFile -> Maybe FilePath
chartSongPath chartPath cf = (takeDirectory chartPath </>) <$> chartSong cf
