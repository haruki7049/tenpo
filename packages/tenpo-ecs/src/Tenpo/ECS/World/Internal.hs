-- | The world and the 'Access' monad that works on it.
--
-- They live in one module because the world stores hooks that run in
-- 'Access', and 'Access' runs on the world.
module Tenpo.ECS.World.Internal
  ( World (..),
    Access (..),
    emptyWorld,
    runAccess,
    runAccess_,
    getWorld,
    modifyWorld,
    putWorld,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Class (MonadTrans (lift))
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, modify', put, runStateT)
import Data.IntMap.Lazy (IntMap)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (TypeRep)
import GHC.Exts (Any)
import Tenpo.ECS.Entity (EntityID)

-- | World of entities and their components.
data World m = World
  { -- | The next unused entity id.
    worldNextId :: !Int,
    -- | All live entities.
    worldEntities :: !IntSet,
    -- | One store per component type, keyed by entity id. The store of a type
    -- only holds values of that type, whatever the type of the elements says:
    -- 'insertComponent' is the only writer, and it keys the store by the type.
    worldStores :: !(Map TypeRep (IntMap Any)),
    -- | Per component type: remove it from an entity, running its hook.
    worldRemovers :: !(Map TypeRep (EntityID -> Access m ()))
  }

-- | Access into a 'World'.
newtype Access m a = Access {unAccess :: StateT (World m) m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadTrans Access where
  lift = Access . lift

-- | A world without entities.
emptyWorld :: World m
emptyWorld = World 1 IntSet.empty Map.empty Map.empty

-- | Run an 'Access' on a world, returning the result and the new world.
runAccess :: Access m a -> World m -> m (a, World m)
runAccess = runStateT . unAccess

-- | Run an 'Access' on an empty world.
runAccess_ :: (Monad m) => Access m a -> m a
runAccess_ access = evalStateT (unAccess access) emptyWorld

getWorld :: (Monad m) => Access m (World m)
getWorld = Access get

modifyWorld :: (Monad m) => (World m -> World m) -> Access m ()
modifyWorld = Access . modify'

-- | Replace the world, evaluating it to its head.
putWorld :: (Monad m) => World m -> Access m ()
putWorld world = Access (put $! world)
