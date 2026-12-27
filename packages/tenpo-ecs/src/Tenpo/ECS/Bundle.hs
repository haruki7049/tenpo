-- | Bundles of components, inserted together.
module Tenpo.ECS.Bundle (BundleT (..), Bundle, bundle) where

import Data.Functor.Identity (Identity)
import Tenpo.ECS.Component (Component, insertComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.World.Internal (Access)

-- | Components to insert into one entity. Bundles are inserted left to right.
newtype BundleT m = BundleT {runBundle :: EntityID -> Access m ()}

-- | Pure bundle of components.
type Bundle = BundleT Identity

instance (Monad m) => Semigroup (BundleT m) where
  BundleT f <> BundleT g = BundleT (\e -> f e >> g e)

instance (Monad m) => Monoid (BundleT m) where
  mempty = BundleT (\_ -> pure ())

-- | A bundle of a single component.
bundle :: (Component m a) => a -> BundleT m
bundle component = BundleT (\e -> insertComponent e component)
