{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Queries over the components of one entity at a time.
module Tenpo.ECS.Query
  ( Query (..),
    QueryFilter (..),
    entity,
    query,
    queryMaybe,
    queryMap,
    queryMapM,
    queryMapWith,
    queryMapWithM,
    queryMapWith_,
    queryFilter,
    with,
    without,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (bimap, first)
import Data.Proxy (Proxy (Proxy))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (TypeRep, Typeable, typeRep)
import Tenpo.ECS.Component (Component, insertComponent, lookupRaw)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.World.Internal (Access, World)

-- | A query. For one entity it either does not match, or yields a value and
-- the writes to apply once every matched entity has been read.
data Query m a = Query
  { -- | Component types an entity must have to match.
    queryNeeds :: !(Set TypeRep),
    queryRun :: World m -> EntityID -> m (Maybe (a, Access m ()))
  }

instance (Functor m) => Functor (Query m) where
  fmap f (Query needs run) =
    Query needs (\world e -> fmap (fmap (first f)) (run world e))

instance (Monad m) => Applicative (Query m) where
  pure a = Query Set.empty (\_ _ -> pure (Just (a, pure ())))
  Query needsF runF <*> Query needsA runA =
    Query (needsF <> needsA) $ \world e -> do
      resultF <- runF world e
      case resultF of
        Nothing -> pure Nothing
        Just (f, writesF) -> do
          resultA <- runA world e
          pure (fmap (bimap f (writesF >>)) resultA)

-- | Restricts which entities a query runs on.
data QueryFilter = QueryFilter
  { filterWith :: !(Set TypeRep),
    filterWithout :: !(Set TypeRep)
  }

instance Semigroup QueryFilter where
  QueryFilter a b <> QueryFilter c d = QueryFilter (a <> c) (b <> d)

instance Monoid QueryFilter where
  mempty = QueryFilter Set.empty Set.empty

-- | Only entities that have a component of this type.
with :: forall a. (Typeable a) => QueryFilter
with = QueryFilter (Set.singleton (typeRep (Proxy @a))) Set.empty

-- | Only entities that have no component of this type.
without :: forall a. (Typeable a) => QueryFilter
without = QueryFilter Set.empty (Set.singleton (typeRep (Proxy @a)))

-- | The matched entity.
entity :: (Monad m) => Query m EntityID
entity = Query Set.empty (\_ e -> pure (Just (e, pure ())))

-- | Read a component.
query :: forall m a. (Component m a) => Query m a
query =
  Query
    (Set.singleton (typeRep (Proxy @a)))
    (\world e -> liftIO (fmap (fmap (,pure ())) (lookupRaw world e)))

-- | Read a component if the entity has one.
queryMaybe :: forall m a. (Component m a) => Query m (Maybe a)
queryMaybe = Query Set.empty (\world e -> liftIO (fmap (\found -> Just (found, pure ())) (lookupRaw world e)))

-- | Update a component, yielding the new value.
queryMap :: (Component m a) => (a -> a) -> Query m a
queryMap f = queryMapM (pure . f)

-- | Update a component with an action in @m@, yielding the new value.
queryMapM :: forall m a. (Component m a) => (a -> m a) -> Query m a
queryMapM f =
  Query (Set.singleton (typeRep (Proxy @a))) $ \world e -> do
    found <- liftIO (lookupRaw world e)
    case found of
      Nothing -> pure Nothing
      Just a -> do
        a' <- f a
        pure (Just (a', insertComponent e a'))

-- | Update a component using the result of another query.
queryMapWith :: (Component m b) => (a -> b -> b) -> Query m a -> Query m b
queryMapWith f = queryMapWithM (\a b -> pure (f a b))

-- | Like 'queryMapWith', with an action in @m@.
queryMapWithM :: forall m a b. (Component m b) => (a -> b -> m b) -> Query m a -> Query m b
queryMapWithM f (Query needs run) =
  Query (Set.insert (typeRep (Proxy @b)) needs) $ \world e -> do
    result <- run world e
    found <- liftIO (lookupRaw world e)
    case (result, found) of
      (Just (a, writes), Just b) -> do
        b' <- f a b
        pure (Just (b', writes >> insertComponent e b'))
      _ -> pure Nothing

-- | Like 'queryMapWith', ignoring the new value.
queryMapWith_ :: (Component m b) => (a -> b -> b) -> Query m a -> Query m ()
queryMapWith_ f q = void (queryMapWith f q)

-- | Keep only the entities whose value satisfies the predicate.
queryFilter :: (Monad m) => (a -> Bool) -> Query m a -> Query m a
queryFilter p (Query needs run) =
  Query needs $ \world e -> do
    result <- run world e
    pure $ case result of
      Just (a, _) | not (p a) -> Nothing
      other -> other
