-- | Transform components.
module Tenpo.ECS.Transform
  ( Transform (..),
    Transform2D,
    transform2d,
    GlobalTransform (..),
    GlobalTransform2D,
    Size (..),
    Size2D,
    V2 (..),
    composeTransform2D,
    globalTransform2D,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Data.Maybe (fromMaybe)
import Data.Typeable (Typeable)
import Linear (V2 (V2))
import Tenpo.ECS.Component (Component, lookupComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.Hierarchy (Parent (Parent))
import Tenpo.ECS.World.Internal (Access)

-- | Translation, scale and rotation relative to the parent.
data Transform t s r = Transform
  { transformTranslation :: !t,
    transformScale :: !s,
    transformRotation :: !r
  }
  deriving (Eq, Show)

-- | A 2D transform. The rotation is in degrees.
type Transform2D = Transform (V2 Int) (V2 Float) Float

-- | The identity transform.
transform2d :: Transform2D
transform2d = Transform (V2 0 0) (V2 1 1) 0

instance (MonadIO m, Typeable t, Typeable s, Typeable r) => Component m (Transform t s r)

-- | A transform relative to the world rather than to the parent.
newtype GlobalTransform t s r = GlobalTransform {unGlobalTransform :: Transform t s r}
  deriving (Eq, Show)

type GlobalTransform2D = GlobalTransform (V2 Int) (V2 Float) Float

instance (MonadIO m, Typeable t, Typeable s, Typeable r) => Component m (GlobalTransform t s r)

-- | The size of an entity.
newtype Size a = Size {unSize :: a}
  deriving (Eq, Show)

type Size2D = Size (V2 Float)

instance (MonadIO m, Typeable a) => Component m (Size a)

-- | Place a child transform inside a parent transform.
composeTransform2D :: Transform2D -> Transform2D -> Transform2D
composeTransform2D (Transform (V2 px py) (V2 psx psy) pr) (Transform (V2 cx cy) (V2 csx csy) cr) =
  Transform
    (V2 (px + round x) (py + round y))
    (V2 (psx * csx) (psy * csy))
    (pr + cr)
  where
    theta = pr * pi / 180
    sx = psx * fromIntegral cx
    sy = psy * fromIntegral cy
    x = cos theta * sx - sin theta * sy
    y = sin theta * sx + cos theta * sy

-- | The transform of an entity relative to the world: its own 'Transform2D'
-- (the identity if it has none), placed inside the global transform of its
-- 'Parent'.
{-# INLINEABLE globalTransform2D #-}
globalTransform2D :: (MonadIO m) => EntityID -> Access m Transform2D
globalTransform2D e = do
  local <- fromMaybe transform2d <$> lookupComponent e
  parent <- lookupComponent e
  case parent of
    Nothing -> pure local
    Just (Parent p) -> (`composeTransform2D` local) <$> globalTransform2D p
