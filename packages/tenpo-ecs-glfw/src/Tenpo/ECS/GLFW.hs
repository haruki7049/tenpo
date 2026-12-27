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
    Cursor (..),
    Window (..),
    RawWindow (..),
    injectKey,
    runAccessGLFW,
  )
where

import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V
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
    keysJustUnpressed :: !(Set GLFW.Key)
  }
  deriving (Eq, Show)

instance Semigroup KeyStates where
  KeyStates p1 u1 <> KeyStates p2 u2 = KeyStates (p1 <> p2) (u1 <> u2)

instance Monoid KeyStates where
  mempty = KeyStates Set.empty Set.empty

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
    windowHeight :: Int
  }
  deriving (Eq, Show)

-- | The created window.
data RawWindow = RawWindow
  { rawWindowHandle :: GLFW.Window,
    rawWindowKeyStates :: IORef KeyStates
  }

instance (MonadIO m) => Component m RawWindow where
  componentOnRemove _ raw = liftIO (GLFW.destroyWindow (rawWindowHandle raw))

instance (MonadIO m) => Component m Window where
  componentOnInsert e (Window title width height) = do
    raw <- liftIO (createRawWindow title width height)
    insertComponent e raw
    insertComponent e (mempty :: Keys)
    insertComponent e (Cursor 0 0)

createRawWindow :: String -> Int -> Int -> IO RawWindow
createRawWindow title width height = do
  initialised <- GLFW.init
  unless initialised (ioError (userError "GLFW.init failed"))
  created <- GLFW.createWindow width height title Nothing Nothing
  window <- maybe (ioError (userError "GLFW.createWindow failed")) pure created
  GLFW.makeContextCurrent (Just window)
  -- Wait for the vertical blank, so the loop does not spin.
  GLFW.swapInterval 1
  states <- newIORef mempty
  GLFW.setKeyCallback window (Just (\_ key _ keyState _ -> recordKey states key keyState))
  pure (RawWindow window states)

-- | What the key callback does with an event. Atomic, because 'injectKey'
-- may be called from another thread.
recordKey :: IORef KeyStates -> GLFW.Key -> GLFW.KeyState -> IO ()
recordKey states key keyState = atomicModifyIORef' states (\s -> (record s, ()))
  where
    record s = case keyState of
      GLFW.KeyState'Pressed -> s {keysJustPressed = Set.insert key (keysJustPressed s)}
      GLFW.KeyState'Released -> s {keysJustUnpressed = Set.insert key (keysJustUnpressed s)}
      GLFW.KeyState'Repeating -> s

-- | Deliver a key event to the window as if GLFW had reported it: it takes the
-- same path as a real event, from the key callback onwards. The operating
-- system and the compositor are not involved, so this is for tests and
-- measurements of the code from the callback on. Safe to call from any thread.
injectKey :: RawWindow -> GLFW.Key -> GLFW.KeyState -> IO ()
injectKey = recordKey . rawWindowKeyStates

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

-- | Run a frame loop. Each frame polls events, updates 'Keys' and 'Cursor',
-- runs the action, then swaps buffers. The loop ends when the action returns
-- 'True' or a window is asked to close.
--
-- Because the input is updated before the action runs, the action sees the
-- presses of the same frame.
runAccessGLFW :: (MonadIO m) => Access m Bool -> Access m ()
runAccessGLFW action = do
  liftIO GLFW.pollEvents
  windows <- V.toList <$> system (runQuery ((,) <$> entity <*> query))
  forM_ windows updateInput
  done <- action
  closing <- liftIO (or <$> mapM (GLFW.windowShouldClose . rawWindowHandle . snd) windows)
  liftIO (forM_ windows (GLFW.swapBuffers . rawWindowHandle . snd))
  unless (done || closing) (runAccessGLFW action)
