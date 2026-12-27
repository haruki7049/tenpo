-- | A GLFW window, keyboard and cursor for tenpo-ecs.
--
-- Spawning an entity with a 'Window' creates the window. The same entity then
-- gets a 'RawWindow', 'Keys' and 'Cursor', which 'runAccessGLFW' keeps up to
-- date. Only one window is supported: its OpenGL context stays current.
module Tenpo.ECS.GLFW
  ( GLFW.Key (..),
    GLFW.KeyState (..),
    Keys (..),
    KeyStates (..),
    keyPressed,
    keyJustPressed,
    keyJustUnpressed,
    keyPressTime,
    Cursor (..),
    Window (..),
    RawWindow (..),
    injectKey,
    runAccessGLFW,
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V
import GHC.Clock (getMonotonicTimeNSec)
import Graphics.UI.GLFW qualified as GLFW
import Tenpo.ECS.Access (system)
import Tenpo.ECS.Component (Component (componentOnInsert, componentOnRemove), insertComponent, lookupComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.Query (entity, query)
import Tenpo.ECS.System (runQuery)
import Tenpo.ECS.World.Internal (Access)

-- | The keys that changed state since the previous frame.
data KeyStates = KeyStates
  { keysJustPressed :: !(Set GLFW.Key),
    keysJustUnpressed :: !(Set GLFW.Key),
    -- | When each key in 'keysJustPressed' was pressed, read from the window's
    -- clock inside the key callback. If a key was pressed more than once since
    -- the previous frame, this is the earliest time.
    keysPressTimes :: !(Map GLFW.Key Double)
  }
  deriving (Eq, Show)

instance Semigroup KeyStates where
  KeyStates p1 u1 t1 <> KeyStates p2 u2 t2 = KeyStates (p1 <> p2) (u1 <> u2) (Map.unionWith min t1 t2)

instance Monoid KeyStates where
  mempty = KeyStates Set.empty Set.empty Map.empty

-- | The keyboard state of a window.
data Keys = Keys
  { keysPressed :: !(Set GLFW.Key),
    keyStates :: !KeyStates
  }
  deriving (Eq, Show)

instance Semigroup Keys where
  Keys p1 s1 <> Keys p2 s2 = Keys (p1 <> p2) (s1 <> s2)

instance Monoid Keys where
  mempty = Keys Set.empty mempty

instance (Monad m) => Component m Keys

-- | Is the key held down?
keyPressed :: GLFW.Key -> Keys -> Bool
keyPressed key = Set.member key . keysPressed

-- | Was the key pressed since the previous frame?
keyJustPressed :: GLFW.Key -> Keys -> Bool
keyJustPressed key = Set.member key . keysJustPressed . keyStates

-- | Was the key released since the previous frame?
keyJustUnpressed :: GLFW.Key -> Keys -> Bool
keyJustUnpressed key = Set.member key . keysJustUnpressed . keyStates

-- | When the key was pressed, in the window's clock, if it was pressed since
-- the previous frame. This is the time the key callback ran, not the time of
-- the frame that reads it.
keyPressTime :: GLFW.Key -> Keys -> Maybe Double
keyPressTime key = Map.lookup key . keysPressTimes . keyStates

-- | The cursor position in the window.
data Cursor = Cursor
  { cursorX :: !Double,
    cursorY :: !Double
  }
  deriving (Eq, Show)

instance (Monad m) => Component m Cursor

-- | A window to create.
data Window = Window
  { windowTitle :: String,
    windowWidth :: Int,
    windowHeight :: Int,
    -- | The clock that stamps key presses, in seconds. It runs inside the key
    -- callback, so it must be cheap. It also runs on the thread that calls
    -- 'injectKey'.
    windowClock :: IO Double
  }

-- | The created window.
data RawWindow = RawWindow
  { rawWindowHandle :: GLFW.Window,
    rawWindowKeyStates :: IORef KeyStates,
    rawWindowClock :: IO Double
  }

instance (MonadIO m) => Component m RawWindow where
  componentOnRemove _ raw = liftIO (GLFW.destroyWindow (rawWindowHandle raw))

instance (MonadIO m) => Component m Window where
  componentOnInsert e (Window title width height clock) = do
    raw <- liftIO (createRawWindow title width height clock)
    insertComponent e raw
    insertComponent e (mempty :: Keys)
    insertComponent e (Cursor 0 0)

createRawWindow :: String -> Int -> Int -> IO Double -> IO RawWindow
createRawWindow title width height clock = do
  initialised <- GLFW.init
  unless initialised (ioError (userError "GLFW.init failed"))
  created <- GLFW.createWindow width height title Nothing Nothing
  window <- maybe (ioError (userError "GLFW.createWindow failed")) pure created
  GLFW.makeContextCurrent (Just window)
  -- Vertical sync stays off: a swap that waits for the vertical blank would
  -- keep runAccessGLFW from polling events. It paces the frames itself.
  GLFW.swapInterval 0
  states <- newIORef mempty
  GLFW.setKeyCallback window (Just (\_ key _ keyState _ -> recordKey clock states key keyState))
  pure (RawWindow window states clock)

-- | What the key callback does with an event. The clock is read first, so the
-- stamp is as close to the event as the callback can get. Atomic, because
-- 'injectKey' may be called from another thread.
recordKey :: IO Double -> IORef KeyStates -> GLFW.Key -> GLFW.KeyState -> IO ()
recordKey clock states key keyState = do
  time <- case keyState of
    GLFW.KeyState'Pressed -> clock
    _ -> pure 0
  atomicModifyIORef' states (\s -> (record time s, ()))
  where
    record time s = case keyState of
      GLFW.KeyState'Pressed ->
        s
          { keysJustPressed = Set.insert key (keysJustPressed s),
            keysPressTimes = Map.insertWith min key time (keysPressTimes s)
          }
      GLFW.KeyState'Released -> s {keysJustUnpressed = Set.insert key (keysJustUnpressed s)}
      GLFW.KeyState'Repeating -> s

-- | Deliver a key event to the window as if GLFW had reported it: it takes the
-- same path as a real event, from the key callback onwards. The operating
-- system and the compositor are not involved, so this is for tests and
-- measurements of the code from the callback on. Safe to call from any thread.
injectKey :: RawWindow -> GLFW.Key -> GLFW.KeyState -> IO ()
injectKey raw = recordKey (rawWindowClock raw) (rawWindowKeyStates raw)

-- | Fold what the callbacks collected since the last frame into the entity's
-- 'Keys' and 'Cursor'.
updateInput :: (MonadIO m) => (EntityID, RawWindow) -> Access m ()
updateInput (e, raw) = do
  collected <- liftIO (atomicModifyIORef' (rawWindowKeyStates raw) (\s -> (mempty, s)))
  previous <- maybe mempty id <$> lookupComponent e
  insertComponent
    e
    Keys
      { keysPressed =
          (keysPressed previous `Set.union` keysJustPressed collected)
            `Set.difference` keysJustUnpressed collected,
        keyStates = collected
      }
  (x, y) <- liftIO (GLFW.getCursorPos (rawWindowHandle raw))
  insertComponent e (Cursor x y)

-- | Run a frame loop. Events are polled about every millisecond, so the key
-- callback stamps a press soon after it happens. A frame runs once per refresh
-- period of the primary monitor (60 Hz if it cannot be read): it updates
-- 'Keys' and 'Cursor', runs the action, then swaps buffers. The loop ends when
-- the action returns 'True' or a window is asked to close.
--
-- Vertical sync is off, because a swap that waits for the vertical blank would
-- keep the loop from polling. The frames follow the refresh rate but not the
-- phase of the display, so tearing is possible.
--
-- Because the input is updated before the action runs, the action sees the
-- presses of the same frame.
runAccessGLFW :: (MonadIO m) => Access m Bool -> Access m ()
runAccessGLFW action = do
  period <- liftIO framePeriod
  first <- liftIO monotonicSeconds
  loop period first
  where
    loop period deadline = do
      liftIO GLFW.pollEvents
      now <- liftIO monotonicSeconds
      if now < deadline
        then do
          liftIO (threadDelay (pollMicroseconds (deadline - now)))
          loop period deadline
        else do
          windows <- V.toList <$> system (runQuery ((,) <$> entity <*> query))
          forM_ windows updateInput
          done <- action
          closing <- liftIO (or <$> mapM (GLFW.windowShouldClose . rawWindowHandle . snd) windows)
          liftIO (forM_ windows (GLFW.swapBuffers . rawWindowHandle . snd))
          after <- liftIO monotonicSeconds
          -- After an overrun, start again from now instead of catching up.
          unless (done || closing) (loop period (max (deadline + period) after))

-- | How long to sleep before polling again: at most 1 ms, and not past the
-- deadline.
pollMicroseconds :: Double -> Int
pollMicroseconds remaining = max 0 (min 1000 (floor (remaining * 1e6)))

-- | The time of one frame, from the refresh rate of the primary monitor.
framePeriod :: IO Double
framePeriod = do
  monitor <- GLFW.getPrimaryMonitor
  mode <- maybe (pure Nothing) GLFW.getVideoMode monitor
  pure (1 / fromIntegral (maybe fallbackRate rateOf mode))
  where
    rateOf m = if GLFW.videoModeRefreshRate m > 0 then GLFW.videoModeRefreshRate m else fallbackRate
    fallbackRate = 60 :: Int

monotonicSeconds :: IO Double
monotonicSeconds = (/ 1e9) . fromIntegral <$> getMonotonicTimeNSec
