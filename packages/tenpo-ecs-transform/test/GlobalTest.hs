module GlobalTest (test_globalTransform2D) where

import Support (at)
import Tenpo.ECS (Parent (Parent), bundle, despawn, insert, runAccess_, spawn)
import Tenpo.ECS.Transform
  ( Transform (transformRotation),
    Transform2D,
    globalTransform2D,
    transform2d,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_globalTransform2D :: TestTree
test_globalTransform2D =
  testGroup
    "globalTransform2D"
    [ testCase "is the identity for an entity without a transform or a parent" $ do
        result <- runAccess_ (spawn mempty >>= globalTransform2D)
        result @?= transform2d,
      testCase "is the own transform of an entity without a parent" $ do
        result <- runAccess_ (spawn (bundle (at 7 8)) >>= globalTransform2D)
        result @?= at 7 8,
      testCase "adds up the translations along a chain of parents" $ do
        result <- runAccess_ $ do
          grandparent <- spawn (bundle (at 100 0))
          parent <- spawn (bundle (at 10 0) <> bundle (Parent grandparent))
          child <- spawn (bundle (at 1 0) <> bundle (Parent parent))
          globalTransform2D child
        result @?= at 111 0,
      testCase "treats a parent without a transform as the identity" $ do
        result <- runAccess_ $ do
          parent <- spawn mempty
          child <- spawn (bundle (at 5 5) <> bundle (Parent parent))
          globalTransform2D child
        result @?= at 5 5,
      testCase "follows a change of the parent" $ do
        result <- runAccess_ $ do
          p1 <- spawn (bundle (at 100 0))
          p2 <- spawn (bundle (at 0 50))
          child <- spawn (bundle (at 1 1) <> bundle (Parent p1))
          before <- globalTransform2D child
          insert child (bundle (Parent p2))
          after <- globalTransform2D child
          pure (before, after)
        result @?= (at 101 1, at 1 51),
      testCase "follows a change of the parent transform" $ do
        result <- runAccess_ $ do
          parent <- spawn (bundle (at 10 10))
          child <- spawn (bundle (at 1 2) <> bundle (Parent parent))
          before <- globalTransform2D child
          insert parent (bundle (at 20 30))
          after <- globalTransform2D child
          pure (before, after)
        result @?= (at 11 12, at 21 32),
      testCase "treats a despawned parent as the identity" $ do
        result <- runAccess_ $ do
          parent <- spawn (bundle (at 100 100))
          child <- spawn (bundle (at 3 4) <> bundle (Parent parent))
          despawn parent
          globalTransform2D child
        result @?= at 3 4,
      testCase "gives siblings the same base and their own offsets" $ do
        result <- runAccess_ $ do
          parent <- spawn (bundle (at 10 20))
          a <- spawn (bundle (at 1 0) <> bundle (Parent parent))
          b <- spawn (bundle (at 0 1) <> bundle (Parent parent))
          (,) <$> globalTransform2D a <*> globalTransform2D b
        result @?= (at 11 20, at 10 21),
      testCase "applies the rotation of an ancestor" $ do
        result <- runAccess_ $ do
          grandparent <- spawn (bundle (transform2d {transformRotation = 90} :: Transform2D))
          parent <- spawn (bundle (Parent grandparent))
          child <- spawn (bundle (at 10 0) <> bundle (Parent parent))
          globalTransform2D child
        result @?= (at 0 10) {transformRotation = 90}
    ]
