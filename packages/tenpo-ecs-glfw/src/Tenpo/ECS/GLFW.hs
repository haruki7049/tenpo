-- | A GLFW window, keyboard and cursor for tenpo-ecs.
--
-- GLFW wants the window, the events and the cursor on the main thread, and
-- a swap that waits for the vertical blank would keep that thread from polling
-- events. So the work is split in two:
--
-- * The main thread, inside 'withGLFW', creates and destroys windows and
--   polls events at least every millisecond. The key callback stamps each
--   press there.
-- * Everything else, the ECS world and the drawing included, runs on a second
--   (bound) thread. The OpenGL context is current there, and the swap waits
--   for the vertical blank there.
--
-- Spawning an entity with a 'Window' creates the window. The same entity then
-- gets a 'RawWindow', 'Keys' and 'Cursor', which 'runAccessGLFW' keeps up to
-- date. Only one window is supported.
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
    updateInput,
    withGLFW,
    runAccessGLFW,
  )
where

import Control.Concurrent (forkOS)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V
import Graphics.UI.GLFW qualified as GLFW
import System.IO.Unsafe (unsafePerformIO)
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

instance (MonadIO m) => Component m Keys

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

instance (MonadIO m) => Component m Cursor

-- | A window to create.
data Window = Window
  { windowTitle :: String,
    windowWidth :: Int,
    windowHeight :: Int,
    -- | The clock that stamps key presses, in seconds. It runs inside the key
    -- callback on the main thread, so it must be cheap and safe to call from
    -- any thread. It also runs on the thread that calls 'injectKey'.
    windowClock :: IO Double
  }

-- | The created window. Only the handle is for the thread that draws (to swap
-- its buffers); do not call GLFW functions that need the main thread on it.
data RawWindow = RawWindow
  { rawWindowHandle :: GLFW.Window,
    rawWindowKeyStates :: IORef KeyStates,
    rawWindowClock :: IO Double,
    -- | The cursor position, kept up to date by a callback on the main thread.
    rawWindowCursor :: IORef (Double, Double),
    -- | The framebuffer size, kept up to date by a callback on the main thread.
    rawWindowFramebufferSize :: IORef (Int, Int)
  }

instance (MonadIO m) => Component m RawWindow where
  componentOnRemove _ raw = liftIO $ do
    -- The context must not be current on this thread when the window goes.
    GLFW.makeContextCurrent Nothing
    onMainThread (GLFW.destroyWindow (rawWindowHandle raw))

instance (MonadIO m) => Component m Window where
  componentOnInsert e (Window title width height clock) = do
    raw <- liftIO (createRawWindow title width height clock)
    insertComponent e raw
    insertComponent e (mempty :: Keys)
    insertComponent e (Cursor 0 0)

-- | Jobs for the main thread, newest first.
{-# NOINLINE mainJobs #-}
mainJobs :: IORef [IO ()]
mainJobs = unsafePerformIO (newIORef [])

-- | Is 'withGLFW' running its main loop?
{-# NOINLINE mainLoopRunning #-}
mainLoopRunning :: IORef Bool
mainLoopRunning = unsafePerformIO (newIORef False)

-- | Run an action on the main thread and wait for its result. Needs the loop
-- of 'withGLFW'; without it nothing would ever run the job.
onMainThread :: IO a -> IO a
onMainThread act = do
  running <- readIORef mainLoopRunning
  unless running (ioError (userError "Tenpo.ECS.GLFW: run the program inside withGLFW"))
  result <- newEmptyMVar
  atomicModifyIORef' mainJobs (\jobs -> ((try act >>= putMVar result) : jobs, ()))
  GLFW.postEmptyEvent
  takeMVar result >>= either (\e -> throwIO (e :: SomeException)) pure

-- | Run the jobs that were handed to the main thread, oldest first.
runMainJobs :: IO ()
runMainJobs = do
  jobs <- atomicModifyIORef' mainJobs (\js -> ([], reverse js))
  sequence_ jobs

-- | Run a program that uses this module. Call it from @main@: it takes the
-- main thread, and runs the given action on a second, bound thread. Until the
-- action ends, the main thread creates and destroys windows for it and polls
-- events, waking at least every millisecond and at once when an event
-- arrives. The result of the action, or the exception it threw, is returned.
--
-- The program has to be linked with @-threaded@.
withGLFW :: IO a -> IO a
withGLFW program = do
  initialised <- GLFW.init
  unless initialised (ioError (userError "GLFW.init failed"))
  atomicWriteIORef mainLoopRunning True
  finished <- newEmptyMVar
  _ <- forkOS (try program >>= putMVar finished)
  result <- loop finished
  atomicWriteIORef mainLoopRunning False
  GLFW.terminate
  either (\e -> throwIO (e :: SomeException)) pure result
  where
    loop finished = do
      GLFW.waitEventsTimeout 0.001
      runMainJobs
      done <- tryTakeMVar finished
      maybe (loop finished) pure done

-- | Create the window on the main thread, and make its context current on the
-- calling thread, with vertical sync on.
createRawWindow :: String -> Int -> Int -> IO Double -> IO RawWindow
createRawWindow title width height clock = do
  raw <- onMainThread $ do
    created <- GLFW.createWindow width height title Nothing Nothing
    window <- maybe (ioError (userError "GLFW.createWindow failed")) pure created
    states <- newIORef mempty
    cursor <- GLFW.getCursorPos window >>= newIORef
    framebuffer <- GLFW.getFramebufferSize window >>= newIORef
    GLFW.setKeyCallback window (Just (\_ key _ keyState _ -> recordKey clock states key keyState))
    GLFW.setCursorPosCallback window (Just (\_ x y -> atomicWriteIORef cursor (x, y)))
    GLFW.setFramebufferSizeCallback window (Just (\_ w h -> atomicWriteIORef framebuffer (w, h)))
    pure (RawWindow window states clock cursor framebuffer)
  GLFW.makeContextCurrent (Just (rawWindowHandle raw))
  -- The swap waits for the vertical blank, which paces the frames.
  GLFW.swapInterval 1
  pure raw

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
{-# INLINEABLE updateInput #-}
updateInput :: (MonadIO m) => (EntityID, RawWindow) -> Access m ()
updateInput (e, raw) = do
  collected <- liftIO (atomicModifyIORef' (rawWindowKeyStates raw) (mempty,))
  previous <- fromMaybe mempty <$> lookupComponent e
  insertComponent
    e
    Keys
      { keysPressed =
          (keysPressed previous `Set.union` keysJustPressed collected)
            `Set.difference` keysJustUnpressed collected,
        keyStates = collected
      }
  (x, y) <- liftIO (readIORef (rawWindowCursor raw))
  insertComponent e (Cursor x y)

-- | Run a frame loop on the calling thread, which must be the one inside
-- 'withGLFW'. Each frame updates 'Keys' and 'Cursor', runs the action, then
-- swaps buffers; the swap waits for the vertical blank. The loop ends when the
-- action returns 'True' or a window is asked to close.
--
-- The input is collected by the main thread meanwhile, and a press carries the
-- time at which its key callback ran ('keyPressTime'), not the time of the
-- frame. The action sees the presses collected up to the start of its frame.
{-# INLINEABLE runAccessGLFW #-}
runAccessGLFW :: (MonadIO m) => Access m Bool -> Access m ()
runAccessGLFW action = do
  windows <- V.toList <$> system (runQuery ((,) <$> entity <*> query))
  forM_ windows updateInput
  done <- action
  closing <- liftIO (or <$> mapM (GLFW.windowShouldClose . rawWindowHandle . snd) windows)
  liftIO (forM_ windows (GLFW.swapBuffers . rawWindowHandle . snd))
  unless (done || closing) (runAccessGLFW action)
