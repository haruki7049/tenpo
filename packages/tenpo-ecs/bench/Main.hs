-- | Benchmarks of the world: entities, components, queries and the hierarchy,
-- at three sizes. Run with @cabal bench tenpo-ecs@.
module Main (main) where

import Control.DeepSeq (NFData (rnf), rwhnf)
import Control.Monad (foldM, forM_, replicateM, replicateM_)
import Data.Vector qualified as V
import Tenpo.ECS
  ( Access,
    Component,
    EntityID,
    Parent (Parent),
    Query,
    bundle,
    despawn,
    insert,
    query,
    queryMap,
    remove,
    runAccess,
    runAccess_,
    runQuery,
    spawn,
    spawn_,
    system,
  )
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.World.Internal (World, emptyWorld)
import Test.Tasty.Bench (Benchmark, bench, bgroup, defaultMain, env, whnfIO)

newtype Position = Position Int

newtype Velocity = Velocity Int

data Marker = Marker

instance (Monad m) => Component m Position

instance (Monad m) => Component m Velocity

instance (Monad m) => Component m Marker

-- | A world with entities that have a 'Position' and a 'Velocity'.
data Fixture = Fixture (World IO) [EntityID]

-- | The world is built before the measurement, and 'World' has no deep
-- 'NFData' instance, so the fixture is only evaluated to its head.
instance NFData Fixture where
  rnf = rwhnf

populate :: Int -> IO Fixture
populate n = do
  (ids, world) <- runAccess (replicateM n (spawn (bundle (Position 1) <> bundle (Velocity 1)))) emptyWorld
  pure (Fixture world ids)

-- | Run an action on the world of the fixture. (tasty-bench builds the tree before
-- the fixture exists, so the fixture is only matched lazily.) The world itself is not
-- changed, so every run of a benchmark starts from the same state.
onWorld :: Fixture -> Access IO Int -> IO Int
onWorld (Fixture world _) action = fst <$> runAccess action world

-- | The entities of the fixture.
entitiesOf :: Fixture -> [EntityID]
entitiesOf (Fixture _ ids) = ids

main :: IO ()
main = defaultMain [bgroup (show n) (benchmarksOf n) | n <- [100, 1000, 10000]]

benchmarksOf :: Int -> [Benchmark]
benchmarksOf n =
  [ bench "spawn" $
      whnfIO (runAccess_ (replicateM_ n (spawn_ (bundle (Position 1))) >> pure (0 :: Int))),
    bench "spawn children of one parent" $
      whnfIO . runAccess_ $ do
        root <- spawn mempty
        replicateM_ n (spawn_ (bundle (Parent root)))
        pure (0 :: Int),
    env (populate n) $ \fixture ->
      bgroup
        "entities that have a Position and a Velocity"
        [ bench "lookup" . whnfIO . onWorld fixture $
            foldM
              ( \total e -> do
                  found <- ECS.lookup e
                  pure $! maybe total (\(Position p) -> total + p) found
              )
              0
              (entitiesOf fixture),
          bench "insert a new component" . whnfIO . onWorld fixture $ do
            forM_ (entitiesOf fixture) (\e -> insert e (bundle Marker))
            pure 0,
          bench "insert over an existing component" . whnfIO . onWorld fixture $ do
            forM_ (entitiesOf fixture) (\e -> insert e (bundle (Position 2)))
            pure 0,
          bench "remove" . whnfIO . onWorld fixture $ do
            forM_ (entitiesOf fixture) (\e -> remove e :: Access IO (Maybe Velocity))
            pure 0,
          bench "despawn" . whnfIO . onWorld fixture $ do
            forM_ (entitiesOf fixture) despawn
            pure 0,
          bench "query one component" . whnfIO . onWorld fixture $ do
            found <- system (runQuery (query :: Query IO Position))
            pure $! V.length found,
          bench "query two components" . whnfIO . onWorld fixture $ do
            found <- system (runQuery ((,) <$> (query :: Query IO Position) <*> (query :: Query IO Velocity)))
            pure $! V.length found,
          bench "queryMap" . whnfIO . onWorld fixture $ do
            found <- system (runQuery (queryMap (\(Position p) -> Position (p + 1))))
            pure $! V.length found
        ]
  ]
