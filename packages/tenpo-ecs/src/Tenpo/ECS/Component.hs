-- | Components and the primitive operations on them.
module Tenpo.ECS.Component
  ( Component (..),
    lookupRaw,
    lookupComponent,
    insertComponent,
    removeComponent,
    newEntity,
    despawnEntity,
  )
where

import Control.Monad (void)
import Data.IntMap.Lazy qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (Proxy))
import Data.Typeable (Typeable, typeRep)
import Tenpo.ECS.Entity (EntityID (EntityID))
import Tenpo.ECS.World.Internal
  ( Access,
    World (worldEntities, worldNextId, worldRemovers, worldStores),
    getWorld,
    modifyWorld,
    putWorld,
  )
import Unsafe.Coerce (unsafeCoerce)

-- | A component, stored in a world that runs in the monad @m@.
--
-- The hooks run after the world has been updated.
class (Monad m, Typeable a) => Component m a where
  -- | Called when the component is inserted into an entity without one.
  componentOnInsert :: EntityID -> a -> Access m ()
  componentOnInsert _ _ = pure ()

  -- | Called with the old and new value when an existing component is replaced.
  componentOnChange :: EntityID -> a -> a -> Access m ()
  componentOnChange _ _ _ = pure ()

  -- | Called with the old value when the component is removed.
  componentOnRemove :: EntityID -> a -> Access m ()
  componentOnRemove _ _ = pure ()

-- | Look a component up in a world, without any hook.
lookupRaw :: forall m a. (Typeable a) => World m -> EntityID -> Maybe a
lookupRaw world (EntityID i) = do
  store <- Map.lookup (typeRep (Proxy @a)) (worldStores world)
  value <- IntMap.lookup i store
  pure (unsafeCoerce value)

lookupComponent :: forall m a. (Component m a) => EntityID -> Access m (Maybe a)
lookupComponent e = (`lookupRaw` e) <$> getWorld

insertComponent :: forall m a. (Component m a) => EntityID -> a -> Access m ()
insertComponent e@(EntityID i) new = do
  world <- getWorld
  let old = lookupRaw world e
  putWorld
    world
      { worldStores =
          Map.alter
            (Just . IntMap.insert i (unsafeCoerce new) . fromMaybe IntMap.empty)
            key
            (worldStores world),
        worldRemovers =
          if Map.member key (worldRemovers world)
            then worldRemovers world
            else Map.insert key (\target -> void (removeComponent target :: Access m (Maybe a))) (worldRemovers world)
      }
  case old of
    Nothing -> componentOnInsert e new
    Just previous -> componentOnChange e previous new
  where
    key = typeRep (Proxy @a)

removeComponent :: forall m a. (Component m a) => EntityID -> Access m (Maybe a)
removeComponent e@(EntityID i) = do
  world <- getWorld
  case lookupRaw world e of
    Nothing -> pure Nothing
    Just previous -> do
      putWorld world {worldStores = Map.adjust (IntMap.delete i) (typeRep (Proxy @a)) (worldStores world)}
      componentOnRemove e previous
      pure (Just previous)

-- | Allocate a new entity without components.
newEntity :: (Monad m) => Access m EntityID
newEntity = do
  world <- getWorld
  let i = worldNextId world
  modifyWorld $ \w -> w {worldNextId = i + 1, worldEntities = IntSet.insert i (worldEntities w)}
  pure (EntityID i)

-- | Remove an entity and all of its components, running their hooks.
despawnEntity :: (Monad m) => EntityID -> Access m ()
despawnEntity e@(EntityID i) = do
  removers <- worldRemovers <$> getWorld
  mapM_ ($ e) (Map.elems removers)
  modifyWorld $ \w -> w {worldEntities = IntSet.delete i (worldEntities w)}
