-- | Systems: running queries against the world.
module Tenpo.ECS.System
  ( System (..),
    readQuery,
    readQueryFiltered,
    readQuerySingle,
    readQuerySingleMaybe,
    runQuery,
    runQueryFiltered,
    runQuerySingle,
    runQuerySingleMaybe,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Class (lift)
import Data.Foldable (traverse_)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (TypeRep)
import Data.Vector (Vector)
import Data.Vector qualified as V
import GHC.Stack (HasCallStack)
import Tenpo.ECS.Entity (EntityID (EntityID))
import Tenpo.ECS.Query (Query (queryNeeds, queryRun), QueryFilter (QueryFilter))
import Tenpo.ECS.World.Internal (Access, World (worldEntities, worldStores), getWorld)

-- | A system: an 'Access' that is allowed to run queries.
newtype System m a = System {runSystem :: Access m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO)

-- | Entities that match every needed type, every @with@ type, and no
-- @without@ type.
candidates :: World m -> Set TypeRep -> QueryFilter -> [EntityID]
candidates world needs (QueryFilter required excluded) =
  map EntityID $ case Set.toList (needs <> required) of
    [] -> IntSet.toAscList (worldEntities world `IntSet.difference` IntSet.unions (map keysOf (Set.toList excluded)))
    types -> IntMap.keys (foldl' IntMap.difference (foldr1 (IntMap.intersectionWith const) (map storeOf types)) (map storeOf (Set.toList excluded)))
  where
    storeOf t = fromMaybe IntMap.empty (Map.lookup t (worldStores world))
    keysOf t = IntMap.keysSet (storeOf t)

evaluate :: (Monad m) => Query m a -> QueryFilter -> Access m [(a, Access m ())]
evaluate q f = do
  world <- getWorld
  lift (catMaybes <$> traverse (queryRun q world) (candidates world (queryNeeds q) f))

-- | Match all entities, applying the writes of the query.
runQuery :: (Monad m) => Query m a -> System m (Vector a)
runQuery q = runQueryFiltered q mempty

runQueryFiltered :: (Monad m) => Query m a -> QueryFilter -> System m (Vector a)
runQueryFiltered q f = System $ do
  results <- evaluate q f
  traverse_ snd results
  pure (V.fromList (map fst results))

-- | Match the only entity. Fails unless exactly one entity matches.
runQuerySingle :: (HasCallStack, Monad m) => Query m a -> System m a
runQuerySingle q = do
  results <- runQuery q
  case V.toList results of
    [a] -> pure a
    other -> error ("runQuerySingle: expected 1 match, found " ++ show (length other))

runQuerySingleMaybe :: (Monad m) => Query m a -> System m (Maybe a)
runQuerySingleMaybe q = do
  results <- runQuery q
  pure $ case V.toList results of
    [a] -> Just a
    _ -> Nothing

-- | Match all entities without applying writes.
readQuery :: (Monad m) => Query m a -> System m (Vector a)
readQuery q = readQueryFiltered q mempty

readQueryFiltered :: (Monad m) => Query m a -> QueryFilter -> System m (Vector a)
readQueryFiltered q f = System $ V.fromList . map fst <$> evaluate q f

readQuerySingle :: (HasCallStack, Monad m) => Query m a -> System m a
readQuerySingle q = do
  results <- readQuery q
  case V.toList results of
    [a] -> pure a
    other -> error ("readQuerySingle: expected 1 match, found " ++ show (length other))

readQuerySingleMaybe :: (Monad m) => Query m a -> System m (Maybe a)
readQuerySingleMaybe q = do
  results <- readQuery q
  pure $ case V.toList results of
    [a] -> Just a
    _ -> Nothing
