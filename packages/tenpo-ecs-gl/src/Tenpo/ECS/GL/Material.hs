-- | How a mesh is painted.
module Tenpo.ECS.GL.Material (Material (..), color) where

import Control.Monad.IO.Class (MonadIO)
import Tenpo.ECS.Component (Component)

-- | Material component.
data Material
  = -- | A solid RGBA color, each channel in @[0, 1]@.
    SolidColor !Float !Float !Float !Float
  deriving (Eq, Show)

instance (MonadIO m) => Component m Material

-- | A solid color material from RGBA values.
color :: Float -> Float -> Float -> Float -> Material
color = SolidColor
