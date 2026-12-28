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

import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable)
import Tenpo.ECS.Entity (EntityID (EntityID))
import Tenpo.ECS.Store (Store, newStore, storeEntities, storeInsert, storeLookup, storeMember, storeRemove, storeSize)
import Tenpo.ECS.World.Internal
  ( Access,
    AnyStore (AnyStore),
    World (worldEntities, worldNextId, worldRemovers, worldStores),
    askWorld,
  )
import Type.Reflection (eqTypeRep, typeRep, (:~~:) (HRefl))
import Type.Reflection qualified as R

-- | A component, stored in a world that runs in the monad @m@.
--
-- The hooks run after the world has been updated.
class (MonadIO m, Typeable a) => Component m a where
  -- | Called when the component is inserted into an entity without one.
  componentOnInsert :: EntityID -> a -> Access m ()
  componentOnInsert _ _ = pure ()

  -- | Called with the old and new value when an existing component is replaced.
  componentOnChange :: EntityID -> a -> a -> Access m ()
  componentOnChange _ _ _ = pure ()

  -- | Called with the old value when the component is removed.
  componentOnRemove :: EntityID -> a -> Access m ()
  componentOnRemove _ _ = pure ()

-- | The store of the components of a type, if there is one.
storeOf :: forall m a. (Typeable a) => World m -> IO (Maybe (Store a))
storeOf world = do
  stores <- readIORef (worldStores world)
  pure $ case Map.lookup key stores of
    Just (AnyStore stored store _ _ _) -> case eqTypeRep (typeRep @a) stored of
      Just HRefl -> Just store
      Nothing -> Nothing
    Nothing -> Nothing
  where
    key = R.SomeTypeRep (typeRep @a)

-- | Look a component up in a world, without any hook.
lookupRaw :: forall m a. (Typeable a) => World m -> EntityID -> IO (Maybe a)
lookupRaw world (EntityID i) = do
  found <- storeOf world
  case found of
    Nothing -> pure Nothing
    Just store -> storeLookup store i

lookupComponent :: forall m a. (Component m a) => EntityID -> Access m (Maybe a)
lookupComponent e = do
  world <- askWorld
  liftIO (lookupRaw world e)

insertComponent :: forall m a. (Component m a) => EntityID -> a -> Access m ()
insertComponent e@(EntityID i) new = do
  world <- askWorld
  found <- liftIO (storeOf world)
  (store, created) <- case found of
    Just store -> pure (store, False)
    Nothing -> do
      store <- liftIO newStore
      liftIO $
        modifyIORef' (worldStores world) $
          Map.insert key (AnyStore (typeRep @a) store (storeSize store) (storeMember store) (storeEntities store))
      pure (store, True)
  old <- liftIO (storeInsert store i new)
  when created $
    liftIO $
      modifyIORef' (worldRemovers world) (Map.insert key (\target -> void (removeComponent target :: Access m (Maybe a))))
  case old of
    Nothing -> componentOnInsert e new
    Just previous -> componentOnChange e previous new
  where
    key = R.SomeTypeRep (typeRep @a)

removeComponent :: forall m a. (Component m a) => EntityID -> Access m (Maybe a)
removeComponent e@(EntityID i) = do
  world <- askWorld
  found <- liftIO (storeOf world)
  case found of
    Nothing -> pure Nothing
    Just store -> do
      old <- liftIO (storeRemove store i)
      case old of
        Nothing -> pure Nothing
        Just previous -> do
          componentOnRemove e previous
          pure (Just previous)

-- | Allocate a new entity without components.
newEntity :: (MonadIO m) => Access m EntityID
newEntity = do
  world <- askWorld
  liftIO $ do
    i <- atomicModifyIORef' (worldNextId world) (\next -> (next + 1, next))
    modifyIORef' (worldEntities world) (IntSet.insert i)
    pure (EntityID i)

-- | Remove an entity and all of its components, running their hooks.
despawnEntity :: (MonadIO m) => EntityID -> Access m ()
despawnEntity e@(EntityID i) = do
  world <- askWorld
  removers <- liftIO (readIORef (worldRemovers world))
  mapM_ ($ e) (Map.elems removers)
  liftIO (modifyIORef' (worldEntities world) (IntSet.delete i))
