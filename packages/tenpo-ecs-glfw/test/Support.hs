-- | A window without a GLFW window behind it, for the tests.
module Support (fakeWindow) where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Tenpo.ECS.GLFW
  ( KeyStates,
    RawWindow
      ( RawWindow,
        rawWindowClock,
        rawWindowCursor,
        rawWindowFramebufferSize,
        rawWindowHandle,
        rawWindowKeyStates
      ),
  )

-- | 'injectKey' only touches the key states and the clock, so the handle is
-- never forced. The clock gives 1, 2, 3 and so on.
fakeWindow :: IO (RawWindow, IORef KeyStates)
fakeWindow = do
  states <- newIORef mempty
  tick <- newIORef (0 :: Double)
  cursor <- newIORef (0, 0)
  framebuffer <- newIORef (0, 0)
  let clock = atomicModifyIORef' tick (\t -> (t + 1, t + 1))
  pure
    ( RawWindow
        { rawWindowHandle = error "no GLFW window in the tests",
          rawWindowKeyStates = states,
          rawWindowClock = clock,
          rawWindowCursor = cursor,
          rawWindowFramebufferSize = framebuffer
        },
      states
    )
