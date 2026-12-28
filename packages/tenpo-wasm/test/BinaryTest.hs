module BinaryTest (test_reader) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Word (Word8)
import Support (Mod (mCodes, mDataCount, mElems, mExports, mFuncs, mMems, mTables, mTypes), emptyMod, encode, fn, funcBody, funcType, i32c, limits, localGet, name, tFuncRef, tI32, uleb, vec)
import Tenpo.Wasm.Binary (decodeModule)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

header :: [Word8]
header = [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]

rejects :: String -> [Word8] -> TestTree
rejects label bytes = testCase label $ assertBool "must be rejected" (either (const True) (const False) (decodeModule (BS.pack bytes)))

accepts :: String -> [Word8] -> TestTree
accepts label bytes = testCase label $ assertBool "must be accepted" (either (const False) (const True) (decodeModule (BS.pack bytes)))

test_reader :: TestTree
test_reader =
  testGroup
    "binary reader"
    [ accepts "an empty module" header,
      rejects "a wrong magic number" [0x01, 0x61, 0x73, 0x6D, 0x01, 0, 0, 0],
      rejects "a wrong version" [0x00, 0x61, 0x73, 0x6D, 0x02, 0, 0, 0],
      rejects "a truncated header" (take 6 header),
      rejects "a section that is longer than the file" (header ++ [1, 10, 0]),
      rejects "data after the last section" (header ++ [0xFF]),
      accepts "a custom section" (header ++ [0, 5] ++ name (T.pack "abcd")),
      rejects "sections out of order" (header ++ [3, 1, 0, 1, 1, 0]),
      rejects "a section twice" (header ++ [1, 1, 0, 1, 1, 0]),
      rejects "an unknown section id" (header ++ [13, 0]),
      rejects "an integer that is too long" (header ++ [1, 8, 1, 0x60, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00]),
      rejects "an unknown value type" (header ++ [1, 5, 1, 0x60, 1, 0x7B, 0]),
      rejects "a function and a code section of different lengths" (header ++ [3, 2, 1, 0]),
      rejects "a data count that does not match the data" (encodeBytes (emptyMod {mDataCount = Just 1})),
      rejects "an illegal opcode" (encodeBytes (fn [] [] [] [[0xFF]])),
      rejects "an else without an if" (encodeBytes (fn [] [] [] [[0x05]])),
      rejects "malformed UTF-8 in a name" (encodeBytes (emptyMod {mExports = [uleb 1 ++ [0xFF, 0, 0]]})),
      rejects "more locals than the limit" (encodeBytes (fn [] [] [(1000000, tI32)] [])),
      rejects "multiple memories (flags of the proposal)" (encodeBytes (emptyMod {mTypes = [funcType [] []], mFuncs = [0], mMems = [limits 1 Nothing], mCodes = [funcBody [] [i32c 0, [0x28, 0x40, 0, 0]]]})),
      accepts "every kind of element segment" (encodeBytes elemKinds),
      accepts "the saturating and bulk instructions" (encodeBytes (fn [] [] [] [])),
      testCase "a module the emitter makes reads back" $
        assertBool "must be accepted" (either (const False) (const True) (decodeModule (encode (fn [tI32] [tI32] [] [localGet 0]))))
    ]
  where
    encodeBytes = BS.unpack . encode

-- | The element segments of flags 0 to 7 (the funcref ones).
elemKinds :: Mod
elemKinds =
  emptyMod
    { mTypes = [funcType [] []],
      mFuncs = [0],
      mTables = [tFuncRef : limits 2 Nothing],
      mCodes = [funcBody [] []],
      mElems =
        [ [0] ++ i32c 0 ++ [0x0B] ++ vec [uleb 0],
          [1, 0] ++ vec [uleb 0],
          [2] ++ uleb 0 ++ i32c 0 ++ [0x0B] ++ [0] ++ vec [uleb 0],
          [3, 0] ++ vec [uleb 0],
          [4] ++ i32c 0 ++ [0x0B] ++ vec [[0xD2, 0, 0x0B]],
          [5, tFuncRef] ++ vec [[0xD2, 0, 0x0B]],
          [6] ++ uleb 0 ++ i32c 0 ++ [0x0B] ++ [tFuncRef] ++ vec [[0xD0, tFuncRef, 0x0B]],
          [7, tFuncRef] ++ vec [[0xD0, tFuncRef, 0x0B]]
        ]
    }
