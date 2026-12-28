-- | Benchmarks of the input path: a key event, and the fold of the events into
-- the components of an entity once per frame. Run with
-- @cabal bench tenpo-ecs-glfw@.
module Main (main) where

import Control.DeepSeq (NFData (rnf), rwhnf)
import Control.Monad (forM_)
import Data.IORef (atomicModifyIORef', newIORef)
import Tenpo.ECS (EntityID, runAccess, spawn)
import Tenpo.ECS.GLFW
  ( Key (Key'D, Key'F, Key'J, Key'K),
    KeyState (KeyState'Pressed, KeyState'Released),
    RawWindow
      ( RawWindow,
        rawWindowClock,
        rawWindowCursor,
        rawWindowFramebufferSize,
        rawWindowHandle,
        rawWindowKeyStates
      ),
    injectKey,
    updateInput,
  )
import Tenpo.ECS.World.Internal (World, emptyWorld)
import Test.Tasty.Bench (bench, bgroup, defaultMain, env, whnfIO)

-- | A window without a GLFW window behind it. 'injectKey' and 'updateInput'
-- only touch the key states, the cursor and the clock, so the handle is never
-- forced.
fakeWindow :: IO RawWindow
fakeWindow = do
  states <- newIORef mempty
  tick <- newIORef (0 :: Double)
  cursor <- newIORef (0, 0)
  framebuffer <- newIORef (0, 0)
  pure
    RawWindow
      { rawWindowHandle = error "no GLFW window in the benchmarks",
        rawWindowKeyStates = states,
        rawWindowClock = atomicModifyIORef' tick (\t -> (t + 1, t + 1)),
        rawWindowCursor = cursor,
        rawWindowFramebufferSize = framebuffer
      }

-- | A window and a world with the entity that receives the input.
data Fixture = Fixture RawWindow (World IO) EntityID

-- | The window has no 'NFData' instance, and it is built before the
-- measurement, so the fixture is only evaluated to its head.
instance NFData Fixture where
  rnf = rwhnf

setup :: IO Fixture
setup = do
  raw <- fakeWindow
  (e, world) <- runAccess (spawn mempty) emptyWorld
  pure (Fixture raw world e)

lanes :: [Key]
lanes = [Key'D, Key'F, Key'J, Key'K]

main :: IO ()
main =
  defaultMain
    [ env setup $ \fixture ->
        let Fixture raw world e = fixture
         in bgroup
              "input"
              [ bench "injectKey" . whnfIO $ injectKey raw Key'D KeyState'Pressed,
                bench "updateInput, no events" . whnfIO $ fst <$> runAccess (updateInput (e, raw)) world,
                bench "updateInput, four keys pressed and released" . whnfIO $ do
                  forM_ lanes $ \k -> injectKey raw k KeyState'Pressed
                  forM_ lanes $ \k -> injectKey raw k KeyState'Released
                  fst <$> runAccess (updateInput (e, raw)) world
              ]
    ]
