{-# LANGUAGE TemplateHaskell #-}

-- | OpenAL playback with the audio files embedded in the executable.
module Audio
  ( Audio,
    bgmBytes,
    metronomeBytes,
    withAudio,
    startSong,
    songPosition,
    songFinished,
    playHit,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Unsafe qualified as BU
import Data.FileEmbed (embedFile)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Foreign.Ptr (castPtr)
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
    audioNext :: !(IORef Int)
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
  act (Audio songSrc hitSrcs next)

startSong :: Audio -> IO ()
startSong a = play [audioSong a]

-- | Playback position of the song in seconds. This is the game clock.
songPosition :: Audio -> IO Double
songPosition a = realToFrac <$> get (secOffset (audioSong a))

songFinished :: Audio -> IO Bool
songFinished a = (== Stopped) <$> get (sourceState (audioSong a))

playHit :: Audio -> IO ()
playHit a = do
  i <- atomicModifyIORef' (audioNext a) (\n -> (n + 1, n))
  play [audioHits a !! (i `mod` length (audioHits a))]
