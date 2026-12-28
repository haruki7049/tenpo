module HookTest (test_hooks) where

import Data.IORef (newIORef, readIORef)
import Support (Logged (Logged), Position (Position))
import Tenpo.ECS (Access, bundle, despawn, insert, remove, runAccess_, spawn)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_hooks :: TestTree
test_hooks =
  testGroup
    "hooks"
    [ testCase "runs insert, change and remove hooks after the world is updated" $ do
        ref <- newIORef []
        runAccess_ $ do
          e <- spawn (bundle (Logged ref 1))
          insert e (bundle (Logged ref 2))
          _ <- remove e :: Access IO (Maybe Logged)
          pure ()
        logged <- reverse <$> readIORef ref
        logged @?= ["insert 1 present=True", "change 1 2 present=True", "remove 2 present=False"],
      testCase "runs the remove hook of a component when its entity is despawned" $ do
        ref <- newIORef []
        runAccess_ $ do
          e <- spawn (bundle (Logged ref 7) <> bundle (Position 1))
          despawn e
        logged <- reverse <$> readIORef ref
        logged @?= ["insert 7 present=True", "remove 7 present=False"],
      testCase "does not run the remove hook when the component is absent" $ do
        ref <- newIORef ([] :: [String])
        runAccess_ $ do
          e <- spawn (bundle (Position 1))
          _ <- remove e :: Access IO (Maybe Logged)
          despawn e
        readIORef ref >>= (@?= [])
    ]
