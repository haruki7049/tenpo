module ComposeTest (test_transform2d, test_composeTransform2D, test_properties) where

import Support (at)
import Tenpo.ECS.Transform
  ( Transform (Transform, transformRotation, transformScale, transformTranslation),
    Transform2D,
    V2 (V2),
    composeTransform2D,
    transform2d,
  )
import Test.QuickCheck (Gen, choose, forAll)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

test_transform2d :: TestTree
test_transform2d =
  testGroup
    "transform2d"
    [ testCase "is the identity" $
        transform2d @?= Transform (V2 0 0) (V2 1 1) 0
    ]

test_composeTransform2D :: TestTree
test_composeTransform2D =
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
    ]

test_properties :: TestTree
test_properties =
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
