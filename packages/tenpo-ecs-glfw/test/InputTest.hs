module InputTest (test_injectKey, test_runAccessGLFW, test_updateInput) where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Support (fakeWindow)
import Tenpo.ECS (Access, runAccess_, spawn)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GLFW
  ( Cursor (Cursor),
    Key (Key'A, Key'D),
    KeyState (KeyState'Pressed, KeyState'Released, KeyState'Repeating),
    KeyStates (keysJustPressed, keysJustUnpressed, keysPressTimes),
    Keys,
    RawWindow (rawWindowCursor),
    injectKey,
    keyJustPressed,
    keyJustUnpressed,
    keyPressTime,
    keyPressed,
    runAccessGLFW,
    updateInput,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_injectKey :: TestTree
test_injectKey =
  testGroup
    "injectKey"
    [ testCase "records a press with the time of the clock" $ do
        (raw, states) <- fakeWindow
        injectKey raw Key'D KeyState'Pressed
        s <- readIORef states
        keysJustPressed s @?= Set.fromList [Key'D]
        keysPressTimes s @?= Map.fromList [(Key'D, 1)],
      testCase "keeps the earliest time when a key is pressed twice" $ do
        (raw, states) <- fakeWindow
        injectKey raw Key'D KeyState'Pressed
        injectKey raw Key'D KeyState'Pressed
        s <- readIORef states
        keysPressTimes s @?= Map.fromList [(Key'D, 1)],
      testCase "records a release without a time" $ do
        (raw, states) <- fakeWindow
        injectKey raw Key'D KeyState'Released
        s <- readIORef states
        keysJustUnpressed s @?= Set.fromList [Key'D]
        keysPressTimes s @?= Map.empty
        keysJustPressed s @?= Set.empty,
      testCase "ignores key repeats" $ do
        (raw, states) <- fakeWindow
        injectKey raw Key'D KeyState'Repeating
        readIORef states >>= (@?= mempty),
      testCase "tracks keys separately" $ do
        (raw, states) <- fakeWindow
        injectKey raw Key'A KeyState'Pressed
        injectKey raw Key'D KeyState'Pressed
        s <- readIORef states
        keysPressTimes s @?= Map.fromList [(Key'A, 1), (Key'D, 2)]
    ]

test_runAccessGLFW :: TestTree
test_runAccessGLFW =
  testGroup
    "runAccessGLFW"
    [ testCase "runs the action every frame until it returns True, even without a window" $ do
        frames <- newIORef (0 :: Int)
        runAccess_ . runAccessGLFW $ do
          n <- liftIO (atomicModifyIORef' frames (\k -> (k + 1, k + 1)))
          pure (n >= 3)
        readIORef frames >>= (@?= 3)
    ]

test_updateInput :: TestTree
test_updateInput =
  testGroup
    "updateInput"
    [ testCase "makes a pressed key held and just pressed, with its press time" $ do
        (raw, _) <- fakeWindow
        keys <- runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'D KeyState'Pressed)
          updateInput (e, raw)
          ECS.lookup e :: Access IO (Maybe Keys)
        fmap (keyPressed Key'D) keys @?= Just True
        fmap (keyJustPressed Key'D) keys @?= Just True
        (keys >>= keyPressTime Key'D) @?= Just 1,
      testCase "keeps a key held in the next frame, but no longer just pressed" $ do
        (raw, _) <- fakeWindow
        keys <- runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'D KeyState'Pressed)
          updateInput (e, raw)
          updateInput (e, raw)
          ECS.lookup e :: Access IO (Maybe Keys)
        fmap (keyPressed Key'D) keys @?= Just True
        fmap (keyJustPressed Key'D) keys @?= Just False
        (keys >>= keyPressTime Key'D) @?= Nothing,
      testCase "releases a held key, and reports the release for one frame" $ do
        (raw, _) <- fakeWindow
        (released, later) <- runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'D KeyState'Pressed)
          updateInput (e, raw)
          liftIO (injectKey raw Key'D KeyState'Released)
          updateInput (e, raw)
          released <- ECS.lookup e :: Access IO (Maybe Keys)
          updateInput (e, raw)
          later <- ECS.lookup e :: Access IO (Maybe Keys)
          pure (released, later)
        fmap (keyPressed Key'D) released @?= Just False
        fmap (keyJustUnpressed Key'D) released @?= Just True
        fmap (keyJustUnpressed Key'D) later @?= Just False,
      testCase "reports a key that is pressed and released within one frame, but does not hold it" $ do
        (raw, _) <- fakeWindow
        keys <- runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'D KeyState'Pressed)
          liftIO (injectKey raw Key'D KeyState'Released)
          updateInput (e, raw)
          ECS.lookup e :: Access IO (Maybe Keys)
        fmap (keyJustPressed Key'D) keys @?= Just True
        fmap (keyJustUnpressed Key'D) keys @?= Just True
        fmap (keyPressed Key'D) keys @?= Just False,
      testCase "keeps other keys held when one is released" $ do
        (raw, _) <- fakeWindow
        keys <- runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'A KeyState'Pressed)
          liftIO (injectKey raw Key'D KeyState'Pressed)
          updateInput (e, raw)
          liftIO (injectKey raw Key'D KeyState'Released)
          updateInput (e, raw)
          ECS.lookup e :: Access IO (Maybe Keys)
        fmap (keyPressed Key'A) keys @?= Just True
        fmap (keyPressed Key'D) keys @?= Just False,
      testCase "empties what the callbacks collected" $ do
        (raw, states) <- fakeWindow
        runAccess_ $ do
          e <- spawn mempty
          liftIO (injectKey raw Key'D KeyState'Pressed)
          updateInput (e, raw)
        readIORef states >>= (@?= mempty),
      testCase "copies the cursor position the callback kept" $ do
        (raw, _) <- fakeWindow
        cursor <- runAccess_ $ do
          e <- spawn mempty
          liftIO (atomicWriteIORef (rawWindowCursor raw) (12.5, 7))
          updateInput (e, raw)
          ECS.lookup e :: Access IO (Maybe Cursor)
        cursor @?= Just (Cursor 12.5 7)
    ]
