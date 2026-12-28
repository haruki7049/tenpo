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
import Tenpo.ECS.Component (Component, findStore, insertInto)
import Tenpo.ECS.Entity (EntityID (EntityID))
import Tenpo.ECS.Store (storeLookup)
import Tenpo.ECS.World.Internal (Access, World)

-- | A query. For one entity it either does not match, or yields a value and
-- the writes to apply once every matched entity has been read.
data Query m a = Query
  { -- | Component types an entity must have to match.
    queryNeeds :: !(Set TypeRep),
    -- | Resolve what the query needs once, giving the function that runs it
    -- on one entity.
    queryPrepare :: World m -> IO (EntityID -> m (Maybe (a, Access m ())))
  }

instance (Functor m) => Functor (Query m) where
  {-# INLINEABLE fmap #-}
  fmap f (Query needs prepare) =
    Query needs (fmap (\run e -> fmap (fmap (first f)) (run e)) . prepare)

instance (Monad m) => Applicative (Query m) where
  {-# INLINEABLE pure #-}
  {-# INLINEABLE (<*>) #-}
  pure a = Query Set.empty (\_ -> pure (\_ -> pure (Just (a, pure ()))))
  Query needsF prepareF <*> Query needsA prepareA =
    Query (needsF <> needsA) $ \world -> do
      runF <- prepareF world
      runA <- prepareA world
      pure $ \e -> do
        resultF <- runF e
        case resultF of
          Nothing -> pure Nothing
          Just (f, writesF) -> do
            resultA <- runA e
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
{-# INLINEABLE with #-}
with :: forall a. (Typeable a) => QueryFilter
with = QueryFilter (Set.singleton (typeRep (Proxy @a))) Set.empty

-- | Only entities that have no component of this type.
{-# INLINEABLE without #-}
without :: forall a. (Typeable a) => QueryFilter
without = QueryFilter Set.empty (Set.singleton (typeRep (Proxy @a)))

-- | The matched entity.
{-# INLINEABLE entity #-}
entity :: (Monad m) => Query m EntityID
entity = Query Set.empty (\_ -> pure (\e -> pure (Just (e, pure ()))))

-- | Read a component.
{-# INLINEABLE query #-}
query :: forall m a. (Component m a) => Query m a
query =
  Query (Set.singleton (typeRep (Proxy @a))) $ \world -> do
    found <- findStore world
    pure $ case found of
      Nothing -> \_ -> pure Nothing
      Just store -> \(EntityID i) -> liftIO (fmap (fmap (,pure ())) (storeLookup store i))

-- | Read a component if the entity has one.
{-# INLINEABLE queryMaybe #-}
queryMaybe :: forall m a. (Component m a) => Query m (Maybe a)
queryMaybe = Query Set.empty $ \world -> do
  found <- findStore world
  pure $ case found of
    Nothing -> \_ -> pure (Just (Nothing, pure ()))
    Just store -> \(EntityID i) -> liftIO (fmap (\a -> Just (a, pure ())) (storeLookup store i))

-- | Update a component, yielding the new value.
{-# INLINEABLE queryMap #-}
queryMap :: (Component m a) => (a -> a) -> Query m a
queryMap f = queryMapM (pure . f)

-- | Update a component with an action in @m@, yielding the new value.
{-# INLINEABLE queryMapM #-}
queryMapM :: forall m a. (Component m a) => (a -> m a) -> Query m a
queryMapM f =
  Query (Set.singleton (typeRep (Proxy @a))) $ \world -> do
    found <- findStore world
    pure $ case found of
      Nothing -> \_ -> pure Nothing
      Just store -> \e@(EntityID i) -> do
        old <- liftIO (storeLookup store i)
        case old of
          Nothing -> pure Nothing
          Just a -> do
            a' <- f a
            pure (Just (a', insertInto store e a'))

-- | Update a component using the result of another query.
{-# INLINEABLE queryMapWith #-}
queryMapWith :: (Component m b) => (a -> b -> b) -> Query m a -> Query m b
queryMapWith f = queryMapWithM (\a b -> pure (f a b))

-- | Like 'queryMapWith', with an action in @m@.
{-# INLINEABLE queryMapWithM #-}
queryMapWithM :: forall m a b. (Component m b) => (a -> b -> m b) -> Query m a -> Query m b
queryMapWithM f (Query needs prepare) =
  Query (Set.insert (typeRep (Proxy @b)) needs) $ \world -> do
    run <- prepare world
    found <- findStore world
    pure $ case found of
      Nothing -> \_ -> pure Nothing
      Just store -> \e@(EntityID i) -> do
        result <- run e
        old <- liftIO (storeLookup store i)
        case (result, old) of
          (Just (a, writes), Just b) -> do
            b' <- f a b
            pure (Just (b', writes >> insertInto store e b'))
          _ -> pure Nothing

-- | Like 'queryMapWith', ignoring the new value.
{-# INLINEABLE queryMapWith_ #-}
queryMapWith_ :: (Component m b) => (a -> b -> b) -> Query m a -> Query m ()
queryMapWith_ f q = void (queryMapWith f q)

-- | Keep only the entities whose value satisfies the predicate.
{-# INLINEABLE queryFilter #-}
queryFilter :: (Monad m) => (a -> Bool) -> Query m a -> Query m a
queryFilter p (Query needs prepare) =
  Query needs $ \world -> do
    run <- prepare world
    pure $ \e -> do
      result <- run e
      pure $ case result of
        Just (a, _) | not (p a) -> Nothing
        other -> other
