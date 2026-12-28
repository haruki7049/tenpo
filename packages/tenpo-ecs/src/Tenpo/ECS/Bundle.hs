-- | Bundles of components, inserted together.
module Tenpo.ECS.Bundle (BundleT (..), bundle) where

import Tenpo.ECS.Component (Component, insertComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.World.Internal (Access)

-- | Components to insert into one entity. Bundles are inserted left to right.
newtype BundleT m = BundleT {runBundle :: EntityID -> Access m ()}

instance (Monad m) => Semigroup (BundleT m) where
  {-# INLINEABLE (<>) #-}
  BundleT f <> BundleT g = BundleT (\e -> f e >> g e)

instance (Monad m) => Monoid (BundleT m) where
  {-# INLINEABLE mempty #-}
  mempty = BundleT (\_ -> pure ())

-- | A bundle of a single component.
{-# INLINEABLE bundle #-}
bundle :: (Component m a) => a -> BundleT m
bundle component = BundleT (`insertComponent` component)
