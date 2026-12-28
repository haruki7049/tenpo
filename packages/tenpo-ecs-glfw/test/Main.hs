-- The monoid laws are what these tests check, so hlint must not simplify them.
{- HLINT ignore "Monoid law, left identity" -}
{- HLINT ignore "Monoid law, right identity" -}

module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Tenpo.ECS (Access, runAccess_, spawn)
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.GLFW
  ( Cursor (Cursor),
    Key (Key'A, Key'D),
    KeyState (KeyState'Pressed, KeyState'Released, KeyState'Repeating),
    KeyStates (KeyStates, keysJustPressed, keysJustUnpressed, keysPressTimes),
    Keys (Keys, keyStates, keysPressed),
    RawWindow
      ( RawWindow,
        rawWindowClock,
        rawWindowCursor,
        rawWindowFramebufferSize,
        rawWindowHandle,
        rawWindowKeyStates
      ),
    injectKey,
    keyJustPressed,
    keyJustUnpressed,
    keyPressTime,
    keyPressed,
    runAccessGLFW,
    updateInput,
  )
import Test.Hspec (describe, hspec, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, choose, elements, forAll, listOf)

-- | A window without a GLFW window behind it. 'injectKey' only touches the key
-- states and the clock, so the handle is never forced. The clock gives 1, 2,
-- 3 and so on.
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

main :: IO ()
main = hspec $ do
  describe "Keys queries" $ do
    let keys =
          Keys
            { keysPressed = Set.fromList [Key'A],
              keyStates =
                KeyStates
                  { keysJustPressed = Set.fromList [Key'D],
                    keysJustUnpressed = Set.fromList [Key'A],
                    keysPressTimes = Map.fromList [(Key'D, 1.5)]
                  }
            }
    it "keyPressed looks at the held keys" $ do
      keyPressed Key'A keys `shouldBe` True
      keyPressed Key'D keys `shouldBe` False
    it "keyJustPressed looks at the presses of the frame" $ do
      keyJustPressed Key'D keys `shouldBe` True
      keyJustPressed Key'A keys `shouldBe` False
    it "keyJustUnpressed looks at the releases of the frame" $ do
      keyJustUnpressed Key'A keys `shouldBe` True
      keyJustUnpressed Key'D keys `shouldBe` False
    it "keyPressTime gives the stamp of a press" $ do
      keyPressTime Key'D keys `shouldBe` Just 1.5
      keyPressTime Key'A keys `shouldBe` Nothing

  describe "KeyStates monoid" $ do
    it "has no keys in mempty" $
      (mempty :: KeyStates) `shouldBe` KeyStates Set.empty Set.empty Map.empty
    it "unites the sets and keeps the earliest press time" $ do
      let a = KeyStates (Set.fromList [Key'A]) Set.empty (Map.fromList [(Key'A, 5)])
          b = KeyStates (Set.fromList [Key'A, Key'D]) (Set.fromList [Key'D]) (Map.fromList [(Key'A, 2), (Key'D, 9)])
      a <> b
        `shouldBe` KeyStates
          (Set.fromList [Key'A, Key'D])
          (Set.fromList [Key'D])
          (Map.fromList [(Key'A, 2), (Key'D, 9)])

  describe "properties" $ do
    prop "KeyStates is a monoid" $
      forAll ((,,) <$> genStates <*> genStates <*> genStates) $ \(a, b, c) ->
        (a <> b) <> c == a <> (b <> c) && mempty <> a == a && a <> mempty == a
    prop "Keys is a monoid" $
      forAll ((,,) <$> genKeys <*> genKeys <*> genKeys) $ \(a, b, c) ->
        (a <> b) <> c == a <> (b <> c) && mempty <> a == a && a <> mempty == a
    prop "the press time of a combined KeyStates is the earlier one" $
      forAll ((,) <$> genStates <*> genStates) $ \(a, b) ->
        and
          [ Map.lookup k (keysPressTimes (a <> b)) == Just (minimum (catMaybes [Map.lookup k (keysPressTimes a), Map.lookup k (keysPressTimes b)]))
          | k <- Map.keys (keysPressTimes a <> keysPressTimes b)
          ]

  describe "injectKey" $ do
    it "records a press with the time of the clock" $ do
      (raw, states) <- fakeWindow
      injectKey raw Key'D KeyState'Pressed
      s <- readIORef states
      keysJustPressed s `shouldBe` Set.fromList [Key'D]
      keysPressTimes s `shouldBe` Map.fromList [(Key'D, 1)]

    it "keeps the earliest time when a key is pressed twice" $ do
      (raw, states) <- fakeWindow
      injectKey raw Key'D KeyState'Pressed
      injectKey raw Key'D KeyState'Pressed
      s <- readIORef states
      keysPressTimes s `shouldBe` Map.fromList [(Key'D, 1)]

    it "records a release without a time" $ do
      (raw, states) <- fakeWindow
      injectKey raw Key'D KeyState'Released
      s <- readIORef states
      keysJustUnpressed s `shouldBe` Set.fromList [Key'D]
      keysPressTimes s `shouldBe` Map.empty
      keysJustPressed s `shouldBe` Set.empty

    it "ignores key repeats" $ do
      (raw, states) <- fakeWindow
      injectKey raw Key'D KeyState'Repeating
      readIORef states `shouldBe'` mempty

    it "tracks keys separately" $ do
      (raw, states) <- fakeWindow
      injectKey raw Key'A KeyState'Pressed
      injectKey raw Key'D KeyState'Pressed
      s <- readIORef states
      keysPressTimes s `shouldBe` Map.fromList [(Key'A, 1), (Key'D, 2)]

  describe "runAccessGLFW" $
    it "runs the action every frame until it returns True, even without a window" $ do
      frames <- newIORef (0 :: Int)
      runAccess_ . runAccessGLFW $ do
        n <- liftIO (atomicModifyIORef' frames (\k -> (k + 1, k + 1)))
        pure (n >= 3)
      readIORef frames `shouldBe'` 3
  describe "updateInput" $ do
    it "makes a pressed key held and just pressed, with its press time" $ do
      (raw, _) <- fakeWindow
      keys <- runAccess_ $ do
        e <- spawn mempty
        liftIO (injectKey raw Key'D KeyState'Pressed)
        updateInput (e, raw)
        ECS.lookup e :: Access IO (Maybe Keys)
      fmap (keyPressed Key'D) keys `shouldBe` Just True
      fmap (keyJustPressed Key'D) keys `shouldBe` Just True
      (keys >>= keyPressTime Key'D) `shouldBe` Just 1

    it "keeps a key held in the next frame, but no longer just pressed" $ do
      (raw, _) <- fakeWindow
      keys <- runAccess_ $ do
        e <- spawn mempty
        liftIO (injectKey raw Key'D KeyState'Pressed)
        updateInput (e, raw)
        updateInput (e, raw)
        ECS.lookup e :: Access IO (Maybe Keys)
      fmap (keyPressed Key'D) keys `shouldBe` Just True
      fmap (keyJustPressed Key'D) keys `shouldBe` Just False
      (keys >>= keyPressTime Key'D) `shouldBe` Nothing

    it "releases a held key, and reports the release for one frame" $ do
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
      fmap (keyPressed Key'D) released `shouldBe` Just False
      fmap (keyJustUnpressed Key'D) released `shouldBe` Just True
      fmap (keyJustUnpressed Key'D) later `shouldBe` Just False

    it "reports a key that is pressed and released within one frame, but does not hold it" $ do
      (raw, _) <- fakeWindow
      keys <- runAccess_ $ do
        e <- spawn mempty
        liftIO (injectKey raw Key'D KeyState'Pressed)
        liftIO (injectKey raw Key'D KeyState'Released)
        updateInput (e, raw)
        ECS.lookup e :: Access IO (Maybe Keys)
      fmap (keyJustPressed Key'D) keys `shouldBe` Just True
      fmap (keyJustUnpressed Key'D) keys `shouldBe` Just True
      fmap (keyPressed Key'D) keys `shouldBe` Just False

    it "keeps other keys held when one is released" $ do
      (raw, _) <- fakeWindow
      keys <- runAccess_ $ do
        e <- spawn mempty
        liftIO (injectKey raw Key'A KeyState'Pressed)
        liftIO (injectKey raw Key'D KeyState'Pressed)
        updateInput (e, raw)
        liftIO (injectKey raw Key'D KeyState'Released)
        updateInput (e, raw)
        ECS.lookup e :: Access IO (Maybe Keys)
      fmap (keyPressed Key'A) keys `shouldBe` Just True
      fmap (keyPressed Key'D) keys `shouldBe` Just False

    it "empties what the callbacks collected" $ do
      (raw, states) <- fakeWindow
      runAccess_ $ do
        e <- spawn mempty
        liftIO (injectKey raw Key'D KeyState'Pressed)
        updateInput (e, raw)
      readIORef states `shouldBe'` mempty

    it "copies the cursor position the callback kept" $ do
      (raw, _) <- fakeWindow
      cursor <- runAccess_ $ do
        e <- spawn mempty
        liftIO (atomicWriteIORef (rawWindowCursor raw) (12.5, 7))
        updateInput (e, raw)
        ECS.lookup e :: Access IO (Maybe Cursor)
      cursor `shouldBe` Just (Cursor 12.5 7)
  where
    shouldBe' action expected = action >>= (`shouldBe` expected)

genKey :: Gen Key
genKey = elements [minBound .. maxBound]

genStates :: Gen KeyStates
genStates =
  KeyStates
    . Set.fromList
    <$> listOf genKey
    <*> (Set.fromList <$> listOf genKey)
    <*> (Map.fromList <$> listOf ((,) <$> genKey <*> (fromIntegral <$> choose (0, 100 :: Int))))

genKeys :: Gen Keys
genKeys = Keys . Set.fromList <$> listOf genKey <*> genStates
