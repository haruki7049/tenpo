module ShapeTest (test_shape, test_materialColor) where

import Tenpo.ECS.GL.D2.Shape (Circle (Circle), Rectangle (Rectangle), Triangle (Triangle), circleVertices, rectangleVertices, triangleVertices)
import Tenpo.ECS.GL.Material (Material (SolidColor), color)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_shape :: TestTree
test_shape =
  testGroup
    "Shape"
    [ testCase "lists the corners of a rectangle counter-clockwise from the lower left" $
        rectangleVertices (Rectangle 4 2) @?= [(-2, -1), (2, -1), (2, 1), (-2, 1)],
      testCase "centers a rectangle on the origin" $ do
        let vs = rectangleVertices (Rectangle 10 6)
        (sum (map fst vs), sum (map snd vs)) @?= (0, 0),
      testCase "keeps the corners of a triangle in order" $
        triangleVertices (Triangle 0 0 1 0 0 1) @?= [(0, 0), (1, 0), (0, 1)],
      testCase "makes a fan of the center and the closed rim for a circle" $ do
        let vs = circleVertices (Circle 5 8)
        length vs @?= 10
        take 1 vs @?= [(0, 0)]
        all (\(x, y) -> abs (sqrt (x * x + y * y) - 5) < 1e-4) (drop 1 vs) @?= True
        let (x0, y0) = vs !! 1
            (xn, yn) = last vs
        (abs (x0 - xn) < 1e-4 && abs (y0 - yn) < 1e-4) @?= True,
      testCase "uses at least three segments for a circle" $ do
        length (circleVertices (Circle 1 0)) @?= 5
        length (circleVertices (Circle 1 (-4))) @?= 5
    ]

test_materialColor :: TestTree
test_materialColor =
  testGroup
    "Material.color"
    [ testCase "makes a solid color" $
        color 1 0.5 0 1 @?= SolidColor 1 0.5 0 1
    ]
