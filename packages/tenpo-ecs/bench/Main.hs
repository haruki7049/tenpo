-- | Benchmarks of the world: entities, components, queries and the hierarchy,
-- at three sizes. Run with @cabal bench tenpo-ecs@.
--
-- The world is mutable. The benchmarks that only read, or that write the same
-- values again, share one world. Those that add or remove components start
-- with a new world on every run, and the time of "populate" is the time of
-- that part, so it is to be subtracted from them.
module Main (main) where

import Control.DeepSeq (NFData (rnf), rwhnf)
import Control.Monad (foldM, forM_, replicateM, replicateM_)
import Control.Monad.IO.Class (MonadIO)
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
import Tenpo.ECS.World.Internal (World, newWorld)
import Test.Tasty.Bench (Benchmark, bench, bgroup, defaultMain, env, whnfIO)

newtype Position = Position Int

newtype Velocity = Velocity Int

data Marker = Marker

instance (MonadIO m) => Component m Position

instance (MonadIO m) => Component m Velocity

instance (MonadIO m) => Component m Marker

-- | A world with entities that have a 'Position' and a 'Velocity'.
data Fixture = Fixture (World IO) [EntityID]

-- | The world is built before the measurement, and 'World' has no deep
-- 'NFData' instance, so the fixture is only evaluated to its head.
instance NFData Fixture where
  rnf = rwhnf

populate :: Int -> IO Fixture
populate n = do
  world <- newWorld
  ids <- runAccess (replicateM n (spawn (bundle (Position 1) <> bundle (Velocity 1)))) world
  pure (Fixture world ids)

-- | Run an action on the world of the fixture.
onWorld :: Fixture -> Access IO Int -> IO Int
onWorld (Fixture world _) action = runAccess action world

-- | The entities of the fixture.
entitiesOf :: Fixture -> [EntityID]
entitiesOf (Fixture _ ids) = ids

-- | Run an action on a new world with the entities of 'populate'.
onNewWorld :: Int -> (Fixture -> Access IO Int) -> IO Int
onNewWorld n action = do
  fixture@(Fixture world _) <- populate n
  runAccess (action fixture) world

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
    bench "populate" $ whnfIO (populate n >>= \(Fixture _ ids) -> pure $! length ids),
    bgroup
      "on a new world"
      [ bench "insert a new component" . whnfIO . onNewWorld n $ \fixture -> do
          forM_ (entitiesOf fixture) (\e -> insert e (bundle Marker))
          pure 0,
        bench "remove" . whnfIO . onNewWorld n $ \fixture -> do
          forM_ (entitiesOf fixture) (\e -> remove e :: Access IO (Maybe Velocity))
          pure 0,
        bench "despawn" . whnfIO . onNewWorld n $ \fixture -> do
          forM_ (entitiesOf fixture) despawn
          pure 0
      ],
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
          bench "insert over an existing component" . whnfIO . onWorld fixture $ do
            forM_ (entitiesOf fixture) (\e -> insert e (bundle (Position 2)))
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
