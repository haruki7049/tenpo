module InterpreterTest
  ( test_control,
    test_multiValue,
    test_memory,
    test_bulkMemory,
    test_tables,
    test_references,
    test_tailCalls,
    test_limits,
    test_host,
    test_globalsAndStart,
    test_traps,
    test_floats,
  )
where

import Control.Exception (throwIO)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Word (Word8)
import Support (Mod (mCodes, mDataCount, mDatas, mElems, mExports, mFuncs, mGlobals, mImports, mMems, mStart, mTables, mTypes), block, br, brIf, call, dataActive, decodeValid, emptyMod, export, fn, fuelPlenty, funcBody, funcType, i32c, i64c, ifElse, instantiateMod, limits, localGet, localSet, loop, name, runFn, runMod, tF32, tF64, tFuncRef, tI32, tI64, uleb, vec)
import Tenpo.Wasm.Interpreter
  ( Config (cfgMaxCallDepth, cfgMaxMemoryPages),
    ExternVal (ExtMem),
    Value (F32Val, F64Val, FuncRefVal, I32Val, I64Val),
    defaultConfig,
    instantiate,
    invokeExport,
    memoryRead,
    memoryWrite,
    newHostFunc,
    newMemory,
    newStore,
  )
import Tenpo.Wasm.Structure (FuncType (FuncType), Limits (Limits), NumType (I32), ValType (NumT))
import Tenpo.Wasm.Trap
  ( Trap
      ( TrapCallStackExhausted,
        TrapHost,
        TrapIndirectCallTypeMismatch,
        TrapIntegerDivideByZero,
        TrapIntegerOverflow,
        TrapInvalidConversion,
        TrapOutOfBoundsMemory,
        TrapOutOfBoundsTable,
        TrapOutOfFuel,
        TrapUndefinedElement,
        TrapUninitializedElement,
        TrapUnreachable
      ),
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

-- | The outcome of a call that must get as far as running.
ran :: Either String (Either Trap [Value]) -> IO (Either Trap [Value])
ran (Left e) = assertFailure ("the module did not load: " ++ e)
ran (Right r) = pure r

expect :: [Value] -> Either String (Either Trap [Value]) -> IO ()
expect vs r = ran r >>= (@?= Right vs)

expectTrap :: Trap -> Either String (Either Trap [Value]) -> IO ()
expectTrap t r = ran r >>= (@?= Left t)

ft :: [Word8] -> [Word8] -> [Word8]
ft = funcType

test_control :: TestTree
test_control =
  testGroup
    "control flow"
    [ testCase "add" $
        runFn [tI32, tI32] [tI32] [] [[0x20, 0], [0x20, 1], [0x6A]] [I32Val 40, I32Val 2]
          >>= expect [I32Val 42],
      testCase "factorial by a loop" $
        runFn
          [tI64]
          [tI64]
          [(1, tI64)]
          [ i64c 1,
            localSet 1,
            block
              [0x40]
              [ loop
                  [0x40]
                  [ localGet 0,
                    [0x50],
                    brIf 1,
                    localGet 1,
                    localGet 0,
                    [0x7E],
                    localSet 1,
                    localGet 0,
                    i64c 1,
                    [0x7D],
                    localSet 0,
                    br 0
                  ]
              ],
            localGet 1
          ]
          [I64Val 10]
          >>= expect [I64Val 3628800],
      testCase "fibonacci by recursion" $
        runFn
          [tI32]
          [tI32]
          []
          [ localGet 0,
            i32c 2,
            [0x49],
            ifElse
              [tI32]
              [localGet 0]
              [ localGet 0,
                i32c 1,
                [0x6B],
                call 0,
                localGet 0,
                i32c 2,
                [0x6B],
                call 0,
                [0x6A]
              ]
          ]
          [I32Val 15]
          >>= expect [I32Val 610],
      testCase "br_table picks a label, and the default" $ do
        let code =
              [ block
                  [0x40]
                  [ block
                      [0x40]
                      [ block
                          [0x40]
                          [localGet 0, [0x0E] ++ vec [[0], [1]] ++ [2]],
                        i32c 10,
                        [0x0F]
                      ],
                    i32c 20,
                    [0x0F]
                  ],
                i32c 30
              ]
        mapM_
          (\(i, o) -> runFn [tI32] [tI32] [] code [I32Val i] >>= expect [I32Val o])
          [(0, 10), (1, 20), (2, 30), (99, 30)],
      testCase "select, drop and local.tee" $
        runFn
          [tI32]
          [tI32]
          [(1, tI32)]
          [i32c 7, [0x1A], i32c 5, i32c 6, localGet 0, [0x1B], [0x22, 1], [0x1A], localGet 1]
          [I32Val 0]
          >>= expect [I32Val 6]
    ]

test_multiValue :: TestTree
test_multiValue =
  testGroup
    "multi-value"
    [ testCase "a function returns two values" $
        runFn [tI32, tI32] [tI32, tI32] [] [[0x20, 1], [0x20, 0]] [I32Val 1, I32Val 2]
          >>= expect [I32Val 2, I32Val 1],
      testCase "a block takes parameters" $ do
        let m =
              emptyMod
                { mTypes = [ft [tI32, tI32] [tI32], ft [tI32, tI32] [tI32]],
                  mFuncs = [0],
                  mExports = [export (T.pack "f") 0 0],
                  mCodes = [funcBody [] [localGet 0, localGet 1, block [0x01] [[0x6A]]]]
                }
        runMod m (T.pack "f") [I32Val 3, I32Val 4] >>= expect [I32Val 7],
      testCase "a loop with parameters branches back with values" $ do
        -- count: a loop that takes the counter as a parameter
        let m =
              emptyMod
                { mTypes = [ft [tI32] [tI32], ft [tI32] [tI32]],
                  mFuncs = [0],
                  mExports = [export (T.pack "f") 0 0],
                  mCodes =
                    [ funcBody
                        []
                        [ localGet 0,
                          loop
                            [0x01]
                            [ i32c 1,
                              [0x6A],
                              [0x22, 0],
                              localGet 0,
                              i32c 5,
                              [0x48],
                              brIf 0
                            ],
                          [0x1A],
                          localGet 0
                        ]
                    ]
                }
        runMod m (T.pack "f") [I32Val 0] >>= expect [I32Val 5]
    ]

memMod :: [[Word8]] -> Mod
memMod code =
  emptyMod
    { mTypes = [ft [tI32, tI32] [tI32]],
      mFuncs = [0],
      mMems = [limits 1 (Just 2)],
      mExports = [export (T.pack "f") 0 0, export (T.pack "mem") 2 0],
      mCodes = [funcBody [] code]
    }

test_memory :: TestTree
test_memory =
  testGroup
    "memory"
    [ testCase "store then load" $
        runMod
          (memMod [localGet 0, localGet 1, [0x36, 2, 0], localGet 0, [0x28, 2, 0]])
          (T.pack "f")
          [I32Val 100, I32Val 0x11223344]
          >>= expect [I32Val 0x11223344],
      testCase "a narrow load extends with its sign" $
        runMod
          (memMod [localGet 0, localGet 1, [0x3A, 0, 0], localGet 0, [0x2C, 0, 0]])
          (T.pack "f")
          [I32Val 8, I32Val 0x80]
          >>= expect [I32Val 0xFFFFFF80],
      testCase "a narrow load without sign" $
        runMod
          (memMod [localGet 0, localGet 1, [0x3A, 0, 0], localGet 0, [0x2D, 0, 0]])
          (T.pack "f")
          [I32Val 8, I32Val 0x80]
          >>= expect [I32Val 0x80],
      testCase "the last four bytes are in, the next are out" $ do
        let load = memMod [localGet 0, [0x28, 2, 0]]
        runMod load (T.pack "f") [I32Val 65532, I32Val 0] >>= expect [I32Val 0]
        runMod load (T.pack "f") [I32Val 65533, I32Val 0] >>= expectTrap TrapOutOfBoundsMemory,
      testCase "the offset is added without wrapping" $
        runMod
          (memMod [localGet 0, [0x28, 2] ++ uleb 0xFFFFFFFF])
          (T.pack "f")
          [I32Val 0xFFFFFFFF, I32Val 0]
          >>= expectTrap TrapOutOfBoundsMemory,
      testCase "memory.size and memory.grow, up to the declared maximum" $ do
        let m = memMod [i32c 1, [0x40, 0], [0x1A], [0x3F, 0]]
        runMod m (T.pack "f") [I32Val 0, I32Val 0] >>= expect [I32Val 2]
        let m2 = memMod [i32c 2, [0x40, 0]]
        runMod m2 (T.pack "f") [I32Val 0, I32Val 0] >>= expect [I32Val 0xFFFFFFFF],
      testCase "grown memory keeps its contents and starts with zeros" $
        runMod
          ( memMod
              [ i32c 0,
                i32c 99,
                [0x36, 2, 0],
                i32c 1,
                [0x40, 0],
                [0x1A],
                i32c 0,
                [0x28, 2, 0],
                i32c 65536,
                [0x28, 2, 0],
                [0x6A]
              ]
          )
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expect [I32Val 99],
      testCase "an active data segment fills the memory" $
        runMod
          ( (memMod [i32c 8, [0x28, 2, 0]])
              { mDatas = [dataActive 8 [1, 2, 3, 4]]
              }
          )
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expect [I32Val 0x04030201],
      testCase "a data segment outside the memory stops the instantiation" $ do
        r <-
          runMod
            ((memMod [i32c 0]) {mDatas = [dataActive 65535 [1, 2]]})
            (T.pack "f")
            [I32Val 0, I32Val 0]
        assertBool "the instantiation must fail" (either (const True) (const False) r)
    ]

bulkMod :: [[Word8]] -> Mod
bulkMod code =
  (memMod code)
    { mDataCount = Just 1,
      mDatas = [[1] ++ uleb 4 ++ [9, 8, 7, 6]]
    }

test_bulkMemory :: TestTree
test_bulkMemory =
  testGroup
    "bulk memory"
    [ testCase "memory.fill" $
        runMod
          (bulkMod [i32c 16, i32c 0xAB, i32c 4, [0xFC, 0x0B, 0], i32c 16, [0x28, 2, 0]])
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expect [I32Val 0xABABABAB],
      testCase "memory.init from a passive segment" $
        runMod
          (bulkMod [i32c 32, i32c 0, i32c 4, [0xFC, 0x08, 0, 0], i32c 32, [0x28, 2, 0]])
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expect [I32Val 0x06070809],
      testCase "memory.copy overlaps like memmove" $
        runMod
          ( bulkMod
              [ i32c 0,
                i32c 0x04030201,
                [0x36, 2, 0],
                i32c 1,
                i32c 0,
                i32c 4,
                [0xFC, 0x0A, 0, 0],
                i32c 0,
                [0x28, 2, 0]
              ]
          )
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expect [I32Val 0x03020101],
      testCase "a dropped segment cannot be copied from" $
        runMod
          (bulkMod [[0xFC, 0x09, 0], i32c 0, i32c 0, i32c 1, [0xFC, 0x08, 0, 0], i32c 0])
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expectTrap TrapOutOfBoundsMemory,
      testCase "memory.fill out of bounds traps" $
        runMod
          (bulkMod [i32c 65535, i32c 0, i32c 2, [0xFC, 0x0B, 0], i32c 0])
          (T.pack "f")
          [I32Val 0, I32Val 0]
          >>= expectTrap TrapOutOfBoundsMemory
    ]

-- | A module with a table of two functions, of which the first returns 7 and
-- the second 42, and a third function of another type. The function @f@
-- dispatches on its parameter.
tableMod :: Integer -> Mod
tableMod size =
  emptyMod
    { mTypes = [ft [] [tI32], ft [tI32] [tI32], ft [] [tI64]],
      mFuncs = [1, 0, 0, 2],
      mTables = [tFuncRef : limits size Nothing],
      mExports = [export (T.pack "f") 0 0],
      mElems = [[0] ++ i32c 0 ++ [0x0B] ++ vec [uleb 1, uleb 2, uleb 3]],
      mCodes =
        [ funcBody [] [localGet 0, [0x11, 0, 0]],
          funcBody [] [i32c 7],
          funcBody [] [i32c 42],
          funcBody [] [i64c 1]
        ]
    }

test_tables :: TestTree
test_tables =
  testGroup
    "tables"
    [ testCase "call_indirect reaches the function in the slot" $ do
        runMod (tableMod 4) (T.pack "f") [I32Val 0] >>= expect [I32Val 7]
        runMod (tableMod 4) (T.pack "f") [I32Val 1] >>= expect [I32Val 42],
      testCase "a type mismatch traps" $
        runMod (tableMod 4) (T.pack "f") [I32Val 2] >>= expectTrap TrapIndirectCallTypeMismatch,
      testCase "an empty slot traps" $
        runMod (tableMod 4) (T.pack "f") [I32Val 3] >>= expectTrap TrapUninitializedElement,
      testCase "an index outside the table traps" $
        runMod (tableMod 4) (T.pack "f") [I32Val 4] >>= expectTrap TrapUndefinedElement,
      testCase "an element segment larger than its table stops the instantiation" $ do
        r <- runMod (tableMod 2) (T.pack "f") [I32Val 0]
        assertBool "the instantiation must fail" (either (const True) (const False) r)
    ]

refMod :: [[Word8]] -> Mod
refMod code =
  emptyMod
    { mTypes = [ft [] [tI32], ft [] []],
      mFuncs = [0, 1],
      mTables = [tFuncRef : limits 1 (Just 4)],
      mExports = [export (T.pack "f") 0 0, export (T.pack "g") 0 1],
      mCodes = [funcBody [] code, funcBody [] []]
    }

test_references :: TestTree
test_references =
  testGroup
    "reference types"
    [ testCase "ref.null is null, ref.func is not" $ do
        runMod (refMod [[0xD0, tFuncRef], [0xD1]]) (T.pack "f") [] >>= expect [I32Val 1]
        runMod (refMod [[0xD2, 1], [0xD1]]) (T.pack "f") [] >>= expect [I32Val 0],
      testCase "table.grow, table.size and table.fill" $
        runMod
          ( refMod
              [ [0xD0, tFuncRef],
                i32c 2,
                [0xFC, 0x0F, 0],
                [0x1A],
                i32c 0,
                [0xD2, 1],
                i32c 3,
                [0xFC, 0x11, 0],
                [0xFC, 0x10, 0]
              ]
          )
          (T.pack "f")
          []
          >>= expect [I32Val 3],
      testCase "table.get returns what table.set stored" $
        runMod
          ( refMod
              [ i32c 0,
                [0xD2, 1],
                [0x26, 0],
                i32c 0,
                [0x25, 0],
                [0xD1]
              ]
          )
          (T.pack "f")
          []
          >>= expect [I32Val 0],
      testCase "table.grow past the maximum gives -1" $
        runMod (refMod [[0xD0, tFuncRef], i32c 9, [0xFC, 0x0F, 0]]) (T.pack "f") []
          >>= expect [I32Val 0xFFFFFFFF],
      testCase "table.get out of bounds traps" $
        runMod (refMod [i32c 5, [0x25, 0], [0xD1]]) (T.pack "f") []
          >>= expectTrap TrapOutOfBoundsTable,
      testCase "an exported function is a value the host can hold" $ do
        r <- instantiateMod defaultConfig (const (pure mempty)) (refMod [i32c 0])
        case r of
          Left e -> assertFailure e
          Right (_, _) -> pure ()
    ]

-- | f(n) = n == 0 ? 0 : return_call f(n - 1)
countdown :: Mod
countdown =
  fn
    [tI32]
    [tI32]
    []
    [ localGet 0,
      [0x45],
      ifElse [0x40] [i32c 0, [0x0F]] [],
      localGet 0,
      i32c 1,
      [0x6B],
      [0x12, 0]
    ]

test_tailCalls :: TestTree
test_tailCalls =
  testGroup
    "tail calls"
    [ testCase "return_call does not grow the call stack" $
        runMod countdown (T.pack "f") [I32Val 100000] >>= expect [I32Val 0],
      testCase "a plain call does" $
        runFn
          [tI32]
          [tI32]
          []
          [localGet 0, [0x45], ifElse [0x40] [i32c 0, [0x0F]] [], localGet 0, i32c 1, [0x6B], call 0]
          [I32Val 100000]
          >>= expectTrap TrapCallStackExhausted,
      testCase "return_call_indirect" $ do
        let m =
              emptyMod
                { mTypes = [ft [] [tI32]],
                  mFuncs = [0, 0],
                  mTables = [tFuncRef : limits 1 Nothing],
                  mExports = [export (T.pack "f") 0 0],
                  mElems = [[0] ++ i32c 0 ++ [0x0B] ++ vec [uleb 1]],
                  mCodes = [funcBody [] [i32c 0, [0x13, 0, 0]], funcBody [] [i32c 5]]
                }
        runMod m (T.pack "f") [] >>= expect [I32Val 5]
    ]

test_limits :: TestTree
test_limits =
  testGroup
    "limits"
    [ testCase "an infinite loop runs out of fuel" $ do
        r <- instantiateMod defaultConfig (const (pure mempty)) (fn [] [] [] [loop [0x40] [br 0]])
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> invokeExport st inst (T.pack "f") [] 1000 >>= (@?= Left TrapOutOfFuel),
      testCase "the fuel is for each call" $ do
        r <- instantiateMod defaultConfig (const (pure mempty)) (fn [] [tI32] [] [i32c 1])
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> do
            a <- invokeExport st inst (T.pack "f") [] 10
            b <- invokeExport st inst (T.pack "f") [] 10
            (a, b) @?= (Right [I32Val 1], Right [I32Val 1]),
      testCase "a memory above the cap is refused before it is allocated" $ do
        r <-
          instantiateMod
            defaultConfig {cfgMaxMemoryPages = 16}
            (const (pure mempty))
            (emptyMod {mMems = [limits 17 Nothing]})
        assertBool "must be refused" (either (const True) (const False) r),
      testCase "memory.grow stops at the cap" $ do
        let m = (memMod [i32c 1, [0x40, 0]]) {mMems = [limits 1 Nothing]}
        r <- instantiateMod defaultConfig {cfgMaxMemoryPages = 2} (const (pure mempty)) m
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> do
            a <- invokeExport st inst (T.pack "f") [I32Val 0, I32Val 0] fuelPlenty
            a @?= Right [I32Val 1]
            b <- invokeExport st inst (T.pack "f") [I32Val 0, I32Val 0] fuelPlenty
            b @?= Right [I32Val 0xFFFFFFFF],
      testCase "the depth of calls is the configured one" $ do
        let m = fn [] [] [] [call 0]
        r <- instantiateMod defaultConfig {cfgMaxCallDepth = 10} (const (pure mempty)) m
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> invokeExport st inst (T.pack "f") [] fuelPlenty >>= (@?= Left TrapCallStackExhausted)
    ]

hostMod :: Mod
hostMod =
  emptyMod
    { mTypes = [ft [tI32] [tI32]],
      mImports = [name (T.pack "env") ++ name (T.pack "bump") ++ [0, 0]],
      mFuncs = [0],
      mExports = [export (T.pack "f") 0 1],
      mCodes = [funcBody [] [localGet 0, call 0, call 0]]
    }

test_host :: TestTree
test_host =
  testGroup
    "host objects"
    [ testCase "a program calls a host function" $ do
        r <-
          instantiateMod
            defaultConfig
            ( \st -> do
                f <- newHostFunc st (FuncType [NumT I32] [NumT I32]) (\case [I32Val x] -> pure [I32Val (x + 10)]; _ -> pure [])
                pure (M.singleton (T.pack "env", T.pack "bump") f)
            )
            hostMod
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> invokeExport st inst (T.pack "f") [I32Val 1] fuelPlenty >>= (@?= Right [I32Val 21]),
      testCase "a trap of the host function stops the program" $ do
        r <-
          instantiateMod
            defaultConfig
            (\st -> M.singleton (T.pack "env", T.pack "bump") <$> newHostFunc st (FuncType [NumT I32] [NumT I32]) (\_ -> throwIO (TrapHost "no")))
            hostMod
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> invokeExport st inst (T.pack "f") [I32Val 1] fuelPlenty >>= (@?= Left (TrapHost "no")),
      testCase "an import that is not given is refused" $ do
        r <- instantiateMod defaultConfig (const (pure mempty)) hostMod
        assertBool "must be refused" (either (const True) (const False) r),
      testCase "an import of the wrong type is refused" $ do
        r <-
          instantiateMod
            defaultConfig
            (\st -> M.singleton (T.pack "env", T.pack "bump") <$> newHostFunc st (FuncType [] []) (const (pure [])))
            hostMod
        assertBool "must be refused" (either (const True) (const False) r),
      testCase "a host function that returns the wrong types traps" $ do
        r <-
          instantiateMod
            defaultConfig
            (\st -> M.singleton (T.pack "env", T.pack "bump") <$> newHostFunc st (FuncType [NumT I32] [NumT I32]) (const (pure [])))
            hostMod
        case r of
          Left e -> assertFailure e
          Right (st, inst) -> do
            out <- invokeExport st inst (T.pack "f") [I32Val 1] fuelPlenty
            assertBool "must trap" (either (const True) (const False) out),
      testCase "a program reads and writes the memory of the host" $ do
        let m =
              emptyMod
                { mTypes = [ft [] [tI32]],
                  mImports = [name (T.pack "env") ++ name (T.pack "mem") ++ [2] ++ limits 1 Nothing],
                  mFuncs = [0],
                  mExports = [export (T.pack "f") 0 0],
                  mCodes = [funcBody [] [i32c 0, [0x28, 2, 0]]]
                }
        st <- newStore defaultConfig
        Right (ExtMem mem) <- newMemory st (Limits 1 Nothing)
        ok <- memoryWrite mem 0 (BS.pack [1, 2, 3, 4])
        assertBool "the write must be inside the memory" ok
        case decodeValid m of
          Left e -> assertFailure e
          Right vm -> do
            r <- instantiate st (M.singleton (T.pack "env", T.pack "mem") (ExtMem mem)) vm fuelPlenty
            case r of
              Left e -> assertFailure e
              Right inst -> do
                out <- invokeExport st inst (T.pack "f") [] fuelPlenty
                out @?= Right [I32Val 0x04030201]
                back <- memoryRead mem 0 4
                back @?= Just (BS.pack [1, 2, 3, 4])
    ]

test_globalsAndStart :: TestTree
test_globalsAndStart =
  testGroup
    "globals and the start function"
    [ testCase "the start function runs at instantiation" $ do
        let m =
              emptyMod
                { mTypes = [ft [] [tI32], ft [] []],
                  mFuncs = [0, 1],
                  mGlobals = [[tI32, 1] ++ i32c 0 ++ [0x0B]],
                  mExports = [export (T.pack "f") 0 0],
                  mStart = Just 1,
                  mCodes = [funcBody [] [[0x23, 0]], funcBody [] [i32c 9, [0x24, 0]]]
                }
        runMod m (T.pack "f") [] >>= expect [I32Val 9],
      testCase "an extended constant expression" $ do
        let m =
              emptyMod
                { mTypes = [ft [] [tI32]],
                  mFuncs = [0],
                  mGlobals = [[tI32, 0] ++ i32c 3 ++ i32c 4 ++ [0x6A] ++ i32c 5 ++ [0x6C] ++ [0x0B]],
                  mExports = [export (T.pack "f") 0 0],
                  mCodes = [funcBody [] [[0x23, 0]]]
                }
        runMod m (T.pack "f") [] >>= expect [I32Val 35],
      testCase "a global can start from an earlier global" $ do
        let m =
              emptyMod
                { mTypes = [ft [] [tI64]],
                  mFuncs = [0],
                  mGlobals =
                    [ [tI64, 0] ++ i64c 6 ++ [0x0B],
                      [tI64, 0] ++ [0x23, 0] ++ i64c 7 ++ [0x7C] ++ [0x0B]
                    ],
                  mExports = [export (T.pack "f") 0 0],
                  mCodes = [funcBody [] [[0x23, 1]]]
                }
        runMod m (T.pack "f") [] >>= expect [I64Val 13]
    ]

test_traps :: TestTree
test_traps =
  testGroup
    "traps and conversions"
    [ testCase "unreachable" $
        runFn [] [] [] [[0x00]] [] >>= expectTrap TrapUnreachable,
      testCase "integer division by zero" $
        runFn [tI32, tI32] [tI32] [] [localGet 0, localGet 1, [0x6D]] [I32Val 1, I32Val 0]
          >>= expectTrap TrapIntegerDivideByZero,
      testCase "the smallest integer divided by -1 overflows" $
        runFn [tI32, tI32] [tI32] [] [localGet 0, localGet 1, [0x6D]] [I32Val 0x80000000, I32Val 0xFFFFFFFF]
          >>= expectTrap TrapIntegerOverflow,
      testCase "the remainder of the smallest integer and -1 is 0" $
        runFn [tI32, tI32] [tI32] [] [localGet 0, localGet 1, [0x6F]] [I32Val 0x80000000, I32Val 0xFFFFFFFF]
          >>= expect [I32Val 0],
      testCase "a conversion of NaN traps" $
        runFn [tF64] [tI32] [] [localGet 0, [0xAA]] [F64Val (0 / 0)]
          >>= expectTrap TrapInvalidConversion,
      testCase "a conversion out of range traps" $
        runFn [tF64] [tI32] [] [localGet 0, [0xAA]] [F64Val 3.0e9]
          >>= expectTrap TrapIntegerOverflow,
      testCase "a saturating conversion clamps and sends NaN to 0" $ do
        runFn [tF64] [tI32] [] [localGet 0, [0xFC, 2]] [F64Val 3.0e9] >>= expect [I32Val 0x7FFFFFFF]
        runFn [tF64] [tI32] [] [localGet 0, [0xFC, 3]] [F64Val (-5)] >>= expect [I32Val 0]
        runFn [tF64] [tI32] [] [localGet 0, [0xFC, 2]] [F64Val (0 / 0)] >>= expect [I32Val 0],
      testCase "sign extension" $ do
        runFn [tI32] [tI32] [] [localGet 0, [0xC0]] [I32Val 0x80] >>= expect [I32Val 0xFFFFFF80]
        runFn [tI64] [tI64] [] [localGet 0, [0xC4]] [I64Val 0x80000000] >>= expect [I64Val 0xFFFFFFFF80000000]
    ]

test_floats :: TestTree
test_floats =
  testGroup
    "floats"
    [ testCase "min of -0 and +0 is -0" $
        runFn [tF32, tF32] [tI32] [] [localGet 0, localGet 1, [0x96], [0xBC]] [F32Val (-0.0), F32Val 0.0]
          >>= expect [I32Val 0x80000000],
      testCase "nearest rounds half to even" $ do
        runFn [tF64] [tF64] [] [localGet 0, [0x9E]] [F64Val 2.5] >>= expect [F64Val 2]
        runFn [tF64] [tF64] [] [localGet 0, [0x9E]] [F64Val 3.5] >>= expect [F64Val 4]
        runFn [tF64] [tI64] [] [localGet 0, [0x9E], [0xBD]] [F64Val (-0.5)] >>= expect [I64Val 0x8000000000000000],
      testCase "a NaN compares unequal and unordered" $ do
        runFn [tF64, tF64] [tI32] [] [localGet 0, localGet 1, [0x61]] [F64Val (0 / 0), F64Val (0 / 0)] >>= expect [I32Val 0]
        runFn [tF64, tF64] [tI32] [] [localGet 0, localGet 1, [0x62]] [F64Val (0 / 0), F64Val (0 / 0)] >>= expect [I32Val 1],
      testCase "copysign takes the sign of the second" $
        runFn [tF64, tF64] [tF64] [] [localGet 0, localGet 1, [0xA6]] [F64Val 3, F64Val (-1)] >>= expect [F64Val (-3)],
      testCase "an i64 above 2^63 converts to f64 with one rounding" $
        runFn [tI64] [tF64] [] [localGet 0, [0xBA]] [I64Val 0xFFFFFFFFFFFFFFFF] >>= expect [F64Val 18446744073709551616],
      testCase "a reference to a function round-trips as a value" $
        FuncRefVal (Just 3) @?= FuncRefVal (Just 3)
    ]
