-- | 2D shapes. Each shape is centered on the origin of its transform.
module Tenpo.ECS.GL.D2.Shape
  ( Rectangle (..),
    Circle (..),
    Triangle (..),
    rectangleVertices,
    circleVertices,
    triangleVertices,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Tenpo.ECS.Component (Component)

-- | Rectangle component.
data Rectangle = Rectangle
  { rectangleWidth :: !Float,
    rectangleHeight :: !Float
  }
  deriving (Eq, Show)

instance (MonadIO m) => Component m Rectangle

-- | Circle component.
data Circle = Circle
  { circleRadius :: !Float,
    -- | The number of segments the circle is approximated with.
    circleSegments :: !Int
  }
  deriving (Eq, Show)

instance (MonadIO m) => Component m Circle

-- | Triangle component, given by its three corners.
data Triangle = Triangle
  { triangleX1 :: !Float,
    triangleY1 :: !Float,
    triangleX2 :: !Float,
    triangleY2 :: !Float,
    triangleX3 :: !Float,
    triangleY3 :: !Float
  }
  deriving (Eq, Show)

instance (MonadIO m) => Component m Triangle

-- | The corners of a rectangle, counter-clockwise.
rectangleVertices :: Rectangle -> [(Float, Float)]
rectangleVertices (Rectangle w h) =
  [((-w) / 2, (-h) / 2), (w / 2, (-h) / 2), (w / 2, h / 2), ((-w) / 2, h / 2)]

-- | A triangle fan: the center, then the rim, closed back at the start.
circleVertices :: Circle -> [(Float, Float)]
circleVertices (Circle r n) =
  (0, 0) : [(r * cos theta, r * sin theta) | k <- [0 .. segments], let theta = 2 * pi * fromIntegral k / fromIntegral segments]
  where
    segments = max 3 n

triangleVertices :: Triangle -> [(Float, Float)]
triangleVertices (Triangle x1 y1 x2 y2 x3 y3) = [(x1, y1), (x2, y2), (x3, y3)]
