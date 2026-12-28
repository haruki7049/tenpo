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

import Control.Monad (filterM)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Class (lift)
import Data.Foldable (traverse_)
import Data.IORef (readIORef)
import Data.IntSet qualified as IntSet
import Data.List (minimumBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (TypeRep)
import Data.Vector (Vector)
import Data.Vector qualified as V
import GHC.Stack (HasCallStack)
import Tenpo.ECS.Entity (EntityID (EntityID))
import Tenpo.ECS.Query (Query (queryNeeds, queryPrepare), QueryFilter (QueryFilter))
import Tenpo.ECS.World.Internal (Access, AnyStore (anyEntities, anyMember, anySize), World (worldEntities, worldStores), askWorld)

-- | A system: an 'Access' that is allowed to run queries.
newtype System m a = System {runSystem :: Access m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO)

-- | Entities that match every needed type, every @with@ type, and no
-- @without@ type, in ascending order.
{-# INLINEABLE candidates #-}
candidates :: World m -> Set TypeRep -> QueryFilter -> IO [EntityID]
candidates world needs (QueryFilter required excluded) = do
  stores <- readIORef (worldStores world)
  let storeOf t = Map.lookup t stores
      excludedStores = mapMaybe storeOf (Set.toList excluded)
      notExcluded i = and <$> traverse (\s -> not <$> anyMember s i) excludedStores
  ids <- case traverse storeOf (Set.toList (needs <> required)) of
    Nothing -> pure []
    Just [] -> IntSet.toAscList <$> readIORef (worldEntities world)
    Just needed -> do
      sized <- traverse (\s -> (,s) <$> anySize s) needed
      found <- anyEntities (snd (minimumBy (comparing fst) sized))
      filterM (\i -> and <$> traverse (`anyMember` i) needed) found
  map EntityID <$> filterM notExcluded ids

{-# INLINEABLE evaluate #-}
evaluate :: (MonadIO m) => Query m a -> QueryFilter -> Access m [(a, Access m ())]
evaluate q f = do
  world <- askWorld
  ids <- liftIO (candidates world (queryNeeds q) f)
  run <- liftIO (queryPrepare q world)
  lift (catMaybes <$> traverse run ids)

-- | Match all entities, applying the writes of the query.
{-# INLINEABLE runQuery #-}
runQuery :: (MonadIO m) => Query m a -> System m (Vector a)
runQuery q = runQueryFiltered q mempty

{-# INLINEABLE runQueryFiltered #-}
runQueryFiltered :: (MonadIO m) => Query m a -> QueryFilter -> System m (Vector a)
runQueryFiltered q f = System $ do
  results <- evaluate q f
  traverse_ snd results
  pure (V.fromList (map fst results))

-- | Match the only entity. Fails unless exactly one entity matches.
runQuerySingle :: (HasCallStack, MonadIO m) => Query m a -> System m a
runQuerySingle q = do
  results <- runQuery q
  case V.toList results of
    [a] -> pure a
    other -> error ("runQuerySingle: expected 1 match, found " ++ show (length other))

runQuerySingleMaybe :: (MonadIO m) => Query m a -> System m (Maybe a)
runQuerySingleMaybe q = do
  results <- runQuery q
  pure $ case V.toList results of
    [a] -> Just a
    _ -> Nothing

-- | Match all entities without applying writes.
{-# INLINEABLE readQuery #-}
readQuery :: (MonadIO m) => Query m a -> System m (Vector a)
readQuery q = readQueryFiltered q mempty

{-# INLINEABLE readQueryFiltered #-}
readQueryFiltered :: (MonadIO m) => Query m a -> QueryFilter -> System m (Vector a)
readQueryFiltered q f = System $ V.fromList . map fst <$> evaluate q f

readQuerySingle :: (HasCallStack, MonadIO m) => Query m a -> System m a
readQuerySingle q = do
  results <- readQuery q
  case V.toList results of
    [a] -> pure a
    other -> error ("readQuerySingle: expected 1 match, found " ++ show (length other))

readQuerySingleMaybe :: (MonadIO m) => Query m a -> System m (Maybe a)
readQuerySingleMaybe q = do
  results <- readQuery q
  pure $ case V.toList results of
    [a] -> Just a
    _ -> Nothing
