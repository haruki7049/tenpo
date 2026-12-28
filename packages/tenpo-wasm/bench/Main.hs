-- | Benchmarks of the interpreter. Run with @cabal bench tenpo-wasm@.
--
-- A game calls its program once per frame, so the numbers that matter are the
-- time of one call and how far it strays: add @--stdev 5@ to see the spread,
-- and @+RTS -s@ for the garbage collector's pauses, which were the likely
-- cause of the worst frames in the first trials.
module Main (main) where

import Control.Monad (void)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Support (Mod (mCodes, mExports, mFuncs, mImports, mMems, mTypes), block, br, brIf, call, emptyMod, encode, export, fn, fuelPlenty, funcBody, funcType, i32c, ifElse, limits, localGet, localSet, loop, name, tI32)
import Tenpo.Wasm
  ( FuncType (FuncType),
    Instance,
    NumType (I32),
    Store,
    ValType (NumT),
    Value (I32Val),
    defaultConfig,
    instantiate,
    invokeExport,
    newHostFunc,
    newStore,
    validateModule,
  )
import Tenpo.Wasm.Binary (decodeModule)
import Test.Tasty.Bench (Benchmark, bench, defaultMain, whnfIO)

-- | f(n) adds the numbers below n.
sumLoop :: Mod
sumLoop =
  fn
    [tI32]
    [tI32]
    [(1, tI32)]
    [ block
        [0x40]
        [ loop
            [0x40]
            [ localGet 0,
              [0x45],
              brIf 1,
              localGet 1,
              localGet 0,
              [0x6A],
              localSet 1,
              localGet 0,
              i32c 1,
              [0x6B],
              localSet 0,
              br 0
            ]
        ],
      localGet 1
    ]

-- | f(n) is the n-th Fibonacci number, by recursion: many calls.
fib :: Mod
fib =
  fn
    [tI32]
    [tI32]
    []
    [ localGet 0,
      i32c 2,
      [0x49],
      ifElse [tI32] [localGet 0] [localGet 0, i32c 1, [0x6B], call 0, localGet 0, i32c 2, [0x6B], call 0, [0x6A]]
    ]

-- | f(n) stores and loads n words of memory.
memoryLoop :: Mod
memoryLoop =
  (fn [tI32] [tI32] [(1, tI32)] code) {mMems = [limits 1 Nothing]}
  where
    code =
      [ block
          [0x40]
          [ loop
              [0x40]
              [ localGet 0,
                [0x45],
                brIf 1,
                localGet 0,
                i32c 4,
                [0x6C],
                localGet 0,
                [0x36, 2, 0],
                localGet 1,
                localGet 0,
                i32c 4,
                [0x6C],
                [0x28, 2, 0],
                [0x6A],
                localSet 1,
                localGet 0,
                i32c 1,
                [0x6B],
                localSet 0,
                br 0
              ]
          ],
        localGet 1
      ]

-- | f(n) calls a function of the host n times, as a game would to draw.
hostLoop :: Mod
hostLoop =
  emptyMod
    { mTypes = [funcType [tI32] [tI32], funcType [tI32] [tI32]],
      mImports = [name (T.pack "env") ++ name (T.pack "id") ++ [0, 0]],
      mFuncs = [1],
      mExports = [export (T.pack "f") 0 1],
      mCodes =
        [ funcBody
            [(1, tI32)]
            [ block
                [0x40]
                [ loop
                    [0x40]
                    [ localGet 0,
                      [0x45],
                      brIf 1,
                      localGet 1,
                      call 0,
                      localSet 1,
                      localGet 0,
                      i32c 1,
                      [0x6B],
                      localSet 0,
                      br 0
                    ]
                ],
              localGet 1
            ]
        ]
    }

load :: Store -> Mod -> IO Instance
load st m = case decodeModule (encode m) >>= validateModule of
  Left e -> fail e
  Right vm -> do
    host <- newHostFunc st (FuncType [NumT I32] [NumT I32]) pure
    r <- instantiate st (M.singleton (T.pack "env", T.pack "id") host) vm fuelPlenty
    either fail pure r

call' :: Store -> Instance -> Text -> Int -> Int -> Benchmark
call' st inst label n fuel =
  bench (T.unpack label ++ " " ++ show n) $
    whnfIO (void <$> invokeExport st inst (T.pack "f") [I32Val (fromIntegral n)] fuel)

main :: IO ()
main = do
  st <- newStore defaultConfig
  sumI <- load st sumLoop
  fibI <- load st fib
  memI <- load st memoryLoop
  hostI <- load st hostLoop
  defaultMain
    [ call' st sumI (T.pack "sum loop") 1000 fuelPlenty,
      call' st sumI (T.pack "sum loop") 100000 fuelPlenty,
      call' st fibI (T.pack "fib") 20 fuelPlenty,
      call' st memI (T.pack "memory loop") 1000 fuelPlenty,
      call' st hostI (T.pack "host calls") 10 fuelPlenty,
      call' st hostI (T.pack "host calls") 1000 fuelPlenty
    ]
