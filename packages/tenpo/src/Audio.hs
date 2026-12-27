{-# LANGUAGE TemplateHaskell #-}

-- | OpenAL playback with the audio files embedded in the executable.
module Audio
  ( Audio,
    bgmBytes,
    metronomeBytes,
    withAudio,
    startSong,
    songPosition,
    songPositionRaw,
    songFinished,
    playHit,
  )
where

import Clock (ClockState, startClock, stepClock)
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe qualified as BU
import Data.FileEmbed (embedFile)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Sound.ALUT
  ( Buffer,
    MemoryRegion (MemoryRegion),
    SoundDataSource (FileImage),
    Source,
    SourceState (Stopped),
    buffer,
    createBuffer,
    genObjectNames,
    get,
    play,
    runALUT,
    secOffset,
    sourceState,
    withProgNameAndArgs,
    ($=),
  )

bgmBytes, metronomeBytes, hitBytes :: ByteString
bgmBytes = $(embedFile "assets/bgm.wav")
metronomeBytes = $(embedFile "assets/metronome.wav")
hitBytes = $(embedFile "assets/hit.wav")

data Audio = Audio
  { audioSong :: !Source,
    -- | Round-robin pool, so overlapping hits do not cut each other off.
    audioHits :: [Source],
    audioNext :: !(IORef Int),
    -- | The song clock, set when the song starts.
    audioClock :: !(IORef (Maybe ClockState))
  }

-- | Decode an in-memory sound file (the format is detected by ALUT).
loadBuffer :: ByteString -> IO Buffer
loadBuffer bytes =
  BU.unsafeUseAsCStringLen bytes $ \(p, len) ->
    createBuffer (FileImage (MemoryRegion (castPtr p) (fromIntegral len)))

-- | Initialise OpenAL and load the given song and the embedded hit sound.
withAudio :: ByteString -> (Audio -> IO a) -> IO a
withAudio song act = withProgNameAndArgs runALUT $ \_ _ -> do
  bgm <- loadBuffer song
  hit <- loadBuffer hitBytes
  [songSrc] <- genObjectNames 1
  hitSrcs <- genObjectNames 4
  buffer songSrc $= Just bgm
  mapM_ (\s -> buffer s $= Just hit) hitSrcs
  next <- newIORef 0
  clock <- newIORef Nothing
  act (Audio songSrc hitSrcs next clock)

-- | Start the song and anchor the song clock to the monotonic clock. The
-- delay between the two does not matter, see "Clock".
startSong :: Audio -> IO ()
startSong a = do
  play [audioSong a]
  start <- monotonicSeconds
  atomicWriteIORef (audioClock a) (Just (startClock start))

monotonicSeconds :: IO Double
monotonicSeconds = (/ 1e9) . fromIntegral <$> getMonotonicTimeNSec

-- | Playback position of the song in seconds. This is the game clock. It
-- follows the audio, but moves smoothly, unlike 'songPositionRaw'. Safe to
-- call from any thread.
songPosition :: Audio -> IO Double
songPosition a = do
  raw <- songPositionRaw a
  now <- monotonicSeconds
  atomicModifyIORef' (audioClock a) $ \state -> case state of
    Nothing -> (Nothing, raw)
    Just s -> let (s', position) = stepClock raw now s in (Just s', position)

-- | The playback position as OpenAL reports it, in seconds. It moves in steps
-- of the mixer update, about 5.33 ms.
songPositionRaw :: Audio -> IO Double
songPositionRaw a = realToFrac <$> get (secOffset (audioSong a))

songFinished :: Audio -> IO Bool
songFinished a = (== Stopped) <$> get (sourceState (audioSong a))

playHit :: Audio -> IO ()
playHit a = do
  i <- atomicModifyIORef' (audioNext a) (\n -> (n + 1, n))
  play [audioHits a !! (i `mod` length (audioHits a))]
