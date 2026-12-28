module ValidateTest (test_validator) where

import Data.Text qualified as T
import Data.Word (Word8)
import Support (Mod (mCodes, mDataCount, mDatas, mElems, mExports, mFuncs, mGlobals, mMems, mStart, mTables, mTypes), block, br, call, decodeValid, emptyMod, export, fn, funcBody, funcType, i32c, i64c, ifElse, limits, localGet, tExternRef, tFuncRef, tI32, tI64, uleb, vec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

valid :: String -> Mod -> TestTree
valid label m = testCase label $ case decodeValid m of
  Left e -> assertBool ("must be valid: " ++ e) False
  Right _ -> pure ()

invalid :: String -> Mod -> TestTree
invalid label m = testCase label $ assertBool "must be invalid" (either (const True) (const False) (decodeValid m))

body :: [Word8] -> [Word8] -> [(Integer, Word8)] -> [[Word8]] -> Mod
body = fn

test_validator :: TestTree
test_validator =
  testGroup
    "validator"
    [ valid "an empty function" (body [] [] [] []),
      valid "an identity function" (body [tI32] [tI32] [] [localGet 0]),
      invalid "a missing result" (body [] [tI32] [] []),
      invalid "a value too many" (body [] [] [] [i32c 1]),
      invalid "an operand of the wrong type" (body [] [tI32] [] [i32c 1, i64c 2, [0x6A]]),
      invalid "an empty stack" (body [] [tI32] [] [[0x6A]]),
      invalid "an unknown local" (body [] [tI32] [] [localGet 3]),
      invalid "an unknown function" (body [] [] [] [call 7]),
      invalid "an unknown label" (body [] [] [] [br 1]),
      valid "code after unreachable is polymorphic" (body [] [tI32] [] [[0x00], [0x6A]]),
      valid "code after br is polymorphic" (body [] [tI32] [] [block [tI32] [i32c 1, br 0, [0x6A]]]),
      invalid "an if with a result and no else" (body [] [tI32] [] [i32c 1, ifElse [tI32] [i32c 2] []]),
      valid "an empty if" (body [] [] [] [i32c 1, ifElse [0x40] [] []]),
      invalid
        "br_table targets with different arity"
        ( body
            [tI32]
            [tI32]
            []
            [ block [tI32] [block [0x40] [localGet 0, [0x0E] ++ vec [[0]] ++ [1]], i32c 1]
            ]
        ),
      invalid
        "a store to an immutable global"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0], mGlobals = [[tI32, 0] ++ i32c 0 ++ [0x0B]], mCodes = [funcBody [] [i32c 1, [0x24, 0]]]}),
      valid
        "a store to a mutable global"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0], mGlobals = [[tI32, 1] ++ i32c 0 ++ [0x0B]], mCodes = [funcBody [] [i32c 1, [0x24, 0]]]}),
      invalid "a load without a memory" (body [] [tI32] [] [i32c 0, [0x28, 2, 0]]),
      invalid
        "an alignment above the natural one"
        ((body [] [tI32] [] [i32c 0, [0x28, 3, 0]]) {mMems = [limits 1 Nothing]}),
      invalid "a memory with minimum above maximum" (emptyMod {mMems = [limits 2 (Just 1)]}),
      invalid "a memory of more than 65536 pages" (emptyMod {mMems = [limits 65537 Nothing]}),
      invalid "two memories" (emptyMod {mMems = [limits 1 Nothing, limits 1 Nothing]}),
      invalid
        "a start function with parameters"
        (emptyMod {mTypes = [funcType [tI32] []], mFuncs = [0], mStart = Just 0, mCodes = [funcBody [] []]}),
      invalid
        "two exports of one name"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0], mExports = [export (T.pack "a") 0 0, export (T.pack "a") 0 0], mCodes = [funcBody [] []]}),
      invalid "an export of a function that does not exist" (emptyMod {mExports = [export (T.pack "a") 0 0]}),
      invalid
        "a global initialised by a non-constant"
        (emptyMod {mGlobals = [[tI32, 0] ++ i32c 1 ++ [0x45, 0x0B]]}),
      invalid
        "a global initialised by a mutable global"
        (emptyMod {mGlobals = [[tI32, 1] ++ i32c 1 ++ [0x0B], [tI32, 0, 0x23, 0, 0x0B]]}),
      valid "extended constants" (emptyMod {mGlobals = [[tI32, 0] ++ i32c 1 ++ i32c 2 ++ [0x6A, 0x0B]]}),
      invalid
        "an untyped select of references"
        (body [] [tFuncRef] [] [[0xD0, tFuncRef], [0xD0, tFuncRef], i32c 1, [0x1B]]),
      valid
        "a typed select of references"
        (body [] [tFuncRef] [] [[0xD0, tFuncRef], [0xD0, tFuncRef], i32c 1, 0x1C : vec [[tFuncRef]]]),
      invalid
        "ref.func of a function that is not declared"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0, 0], mExports = [export (T.pack "f") 0 0], mCodes = [funcBody [] [[0xD2, 1], [0x1A]], funcBody [] []]}),
      valid
        "ref.func of a function that is exported"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0, 0], mExports = [export (T.pack "f") 0 1], mCodes = [funcBody [] [[0xD2, 1], [0x1A]], funcBody [] []]}),
      invalid
        "return_call with other results"
        (emptyMod {mTypes = [funcType [] [tI32], funcType [] [tI64]], mFuncs = [0, 1], mCodes = [funcBody [] [[0x12, 1]], funcBody [] [i64c 0]]}),
      valid
        "return_call with the same results"
        (emptyMod {mTypes = [funcType [] [tI32]], mFuncs = [0, 0], mCodes = [funcBody [] [[0x12, 1]], funcBody [] [i32c 0]]}),
      invalid
        "call_indirect on a table of externref"
        (emptyMod {mTypes = [funcType [] []], mFuncs = [0], mTables = [tExternRef : limits 1 Nothing], mCodes = [funcBody [] [i32c 0, [0x11, 0, 0]]]}),
      invalid
        "memory.init without a data count"
        ((body [] [] [] [i32c 0, i32c 0, i32c 0, [0xFC, 8, 0, 0]]) {mMems = [limits 1 Nothing], mDatas = [1 : uleb 0]}),
      valid
        "memory.init with a data count"
        ((body [] [] [] [i32c 0, i32c 0, i32c 0, [0xFC, 8, 0, 0]]) {mMems = [limits 1 Nothing], mDataCount = Just 1, mDatas = [1 : uleb 0]}),
      invalid
        "an element segment of another type than its table"
        (emptyMod {mTables = [tFuncRef : limits 1 Nothing], mElems = [[6] ++ uleb 0 ++ i32c 0 ++ [0x0B] ++ [tExternRef] ++ vec []]})
    ]
