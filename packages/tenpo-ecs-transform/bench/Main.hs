-- | Benchmarks of composing transforms and of the global transform of an
-- entity in a chain of parents. Run with @cabal bench tenpo-ecs-transform@.
module Main (main) where

import Control.DeepSeq (NFData (rnf), rwhnf)
import Control.Monad (foldM)
import Tenpo.ECS (EntityID, Parent (Parent), bundle, runAccess, spawn)
import Tenpo.ECS.Transform
  ( Transform (Transform),
    Transform2D,
    V2 (V2),
    composeTransform2D,
    globalTransform2D,
  )
import Tenpo.ECS.World.Internal (World, emptyWorld)
import Test.Tasty.Bench (Benchmark, bench, bgroup, defaultMain, env, whnf, whnfIO)

-- | A chain of entities, each the child of the one before. The last is the
-- one that is asked for.
data Chain = Chain (World IO) EntityID

-- | 'World' has no deep 'NFData' instance, and the world is built before the
-- measurement, so the chain is only evaluated to its head.
instance NFData Chain where
  rnf = rwhnf

-- | A chain of the given depth: the root has no parent.
chain :: Int -> IO Chain
chain depth = do
  (leaf, world) <- runAccess build emptyWorld
  pure (Chain world leaf)
  where
    build = do
      root <- spawn (bundle (place 1))
      foldM (\parent k -> spawn (bundle (place k) <> bundle (Parent parent))) root [2 .. depth]
    place k = Transform (V2 k k) (V2 1.5 0.5) (fromIntegral k) :: Transform2D

-- | Every number of the transform, added up, so that the result is evaluated
-- completely.
checksum :: Transform2D -> Float
checksum (Transform (V2 x y) (V2 sx sy) r) = fromIntegral x + fromIntegral y + sx + sy + r

main :: IO ()
main =
  defaultMain
    [ bench "composeTransform2D" $
        whnf
          (\parent -> checksum (composeTransform2D parent (Transform (V2 3 4) (V2 2 5) 30)))
          (Transform (V2 10 20) (V2 1.5 0.5) 45),
      bgroup "globalTransform2D" (map globalAt [1, 4, 16])
    ]

globalAt :: Int -> Benchmark
globalAt depth = env (chain depth) $ \fixture ->
  bench ("depth " ++ show depth) . whnfIO $ do
    let Chain world leaf = fixture
    (result, _) <- runAccess (globalTransform2D leaf) world
    pure $! checksum result
