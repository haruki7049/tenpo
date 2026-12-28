-- | The world and the 'Access' monad that works on it.
--
-- They live in one module because the world stores hooks that run in
-- 'Access', and 'Access' runs on the world.
module Tenpo.ECS.World.Internal
  ( World (..),
    AnyStore (..),
    Access (..),
    newWorld,
    runAccess,
    runAccess_,
    askWorld,
  )
where

import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Class (MonadTrans (lift))
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Data.IORef (IORef, newIORef)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (TypeRep)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.Store (Store)
import Type.Reflection qualified as R

-- | World of entities and their components. It is mutable: running an
-- 'Access' on it changes it.
data World m = World
  { -- | The next unused entity id.
    worldNextId :: !(IORef Int),
    -- | All live entities.
    worldEntities :: !(IORef IntSet),
    -- | One store per component type, keyed by entity id.
    worldStores :: !(IORef (Map TypeRep AnyStore)),
    -- | Per component type: remove it from an entity, running its hook.
    worldRemovers :: !(IORef (Map TypeRep (EntityID -> Access m ())))
  }

-- | A store of components, with what can be done to it without knowing the
-- type of its components.
data AnyStore = forall a. AnyStore
  { -- | The type of the components, to check before the store is read back
    -- with it.
    anyType :: !(R.TypeRep a),
    -- | The store itself.
    anyTyped :: !(Store a),
    anySize :: !(IO Int),
    anyMember :: !(Int -> IO Bool),
    -- | The entity ids in ascending order.
    anyEntities :: !(IO [Int])
  }

-- | Access into a 'World'.
newtype Access m a = Access {unAccess :: ReaderT (World m) m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadTrans Access where
  lift = Access . lift

-- | A world without entities.
{-# INLINEABLE newWorld #-}
newWorld :: (MonadIO m) => m (World m)
newWorld =
  liftIO $
    World
      <$> newIORef 1
      <*> newIORef IntSet.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty

-- | Run an 'Access' on a world. The world keeps what the access did.
{-# INLINEABLE runAccess #-}
runAccess :: Access m a -> World m -> m a
runAccess access = runReaderT (unAccess access)

-- | Run an 'Access' on a new, empty world.
{-# INLINEABLE runAccess_ #-}
runAccess_ :: (MonadIO m) => Access m a -> m a
runAccess_ access = newWorld >>= runAccess access

{-# INLINEABLE askWorld #-}
askWorld :: (Monad m) => Access m (World m)
askWorld = Access ask
