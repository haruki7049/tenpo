-- | Parent and child relationships between entities.
--
-- Inserting a 'Parent' keeps the 'Children' of the parent up to date.
module Tenpo.ECS.Hierarchy (Parent (..), Children (..)) where

import Control.Monad.IO.Class (MonadIO)
import Data.Set (Set)
import Data.Set qualified as Set
import Tenpo.ECS.Component (Component (componentOnChange, componentOnInsert, componentOnRemove), insertComponent, lookupComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.World.Internal (Access)

-- | The parent of an entity.
newtype Parent = Parent {unParent :: EntityID}
  deriving (Eq, Show)

-- | The children of an entity. Maintained through 'Parent'.
newtype Children = Children {unChildren :: Set EntityID}
  deriving (Eq, Show)

instance (MonadIO m) => Component m Parent where
  {-# INLINEABLE componentOnInsert #-}
  {-# INLINEABLE componentOnChange #-}
  {-# INLINEABLE componentOnRemove #-}
  componentOnInsert child (Parent parent) = addChild parent child
  componentOnChange child (Parent old) (Parent new) = removeChild old child >> addChild new child
  componentOnRemove child (Parent parent) = removeChild parent child

instance (MonadIO m) => Component m Children

{-# INLINEABLE addChild #-}
addChild :: (MonadIO m) => EntityID -> EntityID -> Access m ()
addChild parent child = do
  existing <- lookupComponent parent
  insertComponent parent (Children (Set.insert child (maybe Set.empty unChildren existing)))

{-# INLINEABLE removeChild #-}
removeChild :: (MonadIO m) => EntityID -> EntityID -> Access m ()
removeChild parent child = do
  existing <- lookupComponent parent
  case existing of
    Nothing -> pure ()
    Just (Children children) -> insertComponent parent (Children (Set.delete child children))
