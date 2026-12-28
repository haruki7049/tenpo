-- | Spawning, inserting, looking up and removing components.
module Tenpo.ECS.Access
  ( Access,
    runAccess,
    runAccess_,
    spawn,
    spawn_,
    insert,
    lookup,
    remove,
    despawn,
    system,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Tenpo.ECS.Bundle (BundleT (runBundle))
import Tenpo.ECS.Component (Component, despawnEntity, lookupComponent, newEntity, removeComponent)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.System (System (runSystem))
import Tenpo.ECS.World.Internal (Access, runAccess, runAccess_)
import Prelude (Maybe, pure)

-- | Spawn an entity with the components of a bundle.
spawn :: (MonadIO m) => BundleT m -> Access m EntityID
spawn b = do
  e <- newEntity
  runBundle b e
  pure e

spawn_ :: (MonadIO m) => BundleT m -> Access m ()
spawn_ b = do
  _ <- spawn b
  pure ()

-- | Insert the components of a bundle into an existing entity.
insert :: (MonadIO m) => EntityID -> BundleT m -> Access m ()
insert e b = runBundle b e

lookup :: (Component m a) => EntityID -> Access m (Maybe a)
lookup = lookupComponent

remove :: (Component m a) => EntityID -> Access m (Maybe a)
remove = removeComponent

despawn :: (MonadIO m) => EntityID -> Access m ()
despawn = despawnEntity

-- | Run a system.
system :: System m a -> Access m a
system = runSystem
