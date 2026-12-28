module Main (main) where

import Tenpo.ECS (Parent (Parent), bundle, despawn, insert, runAccess_, spawn)
import Tenpo.ECS.Transform
  ( Transform (Transform, transformRotation, transformScale, transformTranslation),
    Transform2D,
    V2 (V2),
    composeTransform2D,
    globalTransform2D,
    transform2d,
  )
import Test.QuickCheck (Gen, choose, forAll)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

at :: Int -> Int -> Transform2D
at x y = transform2d {transformTranslation = V2 x y}

main :: IO ()
main =
  defaultMain $
    testGroup
      "tenpo-ecs-transform"
      [ testGroup
          "transform2d"
          [ testCase "is the identity" $
              transform2d @?= Transform (V2 0 0) (V2 1 1) 0
          ],
        testGroup
          "composeTransform2D"
          [ testCase "leaves a child alone under an identity parent" $ do
              let child = Transform (V2 3 4) (V2 2 5) 30
              composeTransform2D transform2d child @?= child,
            testCase "gives the parent back for an identity child" $ do
              let parent = Transform (V2 3 4) (V2 2 5) 30
              composeTransform2D parent transform2d @?= parent,
            testCase "adds the translations" $
              composeTransform2D (at 10 20) (at 3 4) @?= at 13 24,
            testCase "scales the child translation and multiplies the scales" $ do
              let parent = transform2d {transformScale = V2 2 3}
                  child = Transform (V2 5 7) (V2 4 5) 0
              composeTransform2D parent child @?= Transform (V2 10 21) (V2 8 15) 0,
            testCase "rotates the child translation by the parent rotation and adds the rotations" $ do
              let parent = transform2d {transformRotation = 90}
                  child = Transform (V2 10 0) (V2 1 1) 15
              composeTransform2D parent child @?= Transform (V2 0 10) (V2 1 1) 105,
            testCase "turns a translation around at 180 degrees" $
              composeTransform2D transform2d {transformRotation = 180} (at 10 5) @?= (at (-10) (-5)) {transformRotation = 180},
            testCase "scales before it rotates" $ do
              let parent = transform2d {transformScale = V2 2 1, transformRotation = 90}
              transformTranslation (composeTransform2D parent (at 10 0)) @?= V2 0 20
          ],
        testGroup
          "properties"
          [ testProperty "an identity parent leaves a child alone" $
              forAll genTransform $
                \c -> composeTransform2D transform2d c == c,
            testProperty "an identity child gives the parent back" $
              forAll genTransform $
                \p -> composeTransform2D p transform2d == p,
            testProperty "scales multiply and rotations add" $
              forAll ((,) <$> genTransform <*> genTransform) $ \(p, c) ->
                let r = composeTransform2D p c
                 in transformScale r == transformScale p * transformScale c && transformRotation r == transformRotation p + transformRotation c,
            testProperty "without rotation and scale, translations add" $
              forAll ((,,,) <$> genInt <*> genInt <*> genInt <*> genInt) $ \(px, py, cx, cy) ->
                composeTransform2D (at px py) (at cx cy) == at (px + cx) (py + cy),
            testProperty "a parent translation moves the child translation by exactly that much" $
              forAll ((,,) <$> genInt <*> genInt <*> genTransform) $ \(px, py, c) ->
                let V2 cx cy = transformTranslation c
                    V2 rx ry = transformTranslation (composeTransform2D (at px py) c)
                 in (rx, ry) == (px + cx, py + cy)
          ],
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
      ]

genInt :: Gen Int
genInt = choose (-100, 100)

-- | Quarters, so that products of scales stay exact.
genQuarter :: Gen Float
genQuarter = (/ 4) . fromIntegral <$> choose (-8, 8 :: Int)

genTransform :: Gen Transform2D
genTransform =
  Transform
    <$> (V2 <$> genInt <*> genInt)
    <*> (V2 <$> genQuarter <*> genQuarter)
    <*> (fromIntegral <$> choose (0, 360 :: Int))
