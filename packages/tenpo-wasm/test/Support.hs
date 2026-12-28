-- | Test helpers: a small emitter of the binary format, so that the tests can
-- make their own modules, and runners that take a module through the reader,
-- the validator and the interpreter.
module Support
  ( -- * Bytes
    uleb,
    sleb,
    vec,
    name,
    i32c,
    i64c,
    f32c,
    f64c,
    localGet,
    localSet,
    call,
    br,
    brIf,
    block,
    loop,
    ifElse,

    -- * Types
    tI32,
    tI64,
    tF32,
    tF64,
    tFuncRef,
    tExternRef,

    -- * Modules
    Mod (..),
    emptyMod,
    encode,
    funcBody,
    funcType,
    export,
    limits,
    dataActive,

    -- * Running
    decodeValid,
    instantiateMod,
    runMod,
    runFn,
    fn,
    fuelPlenty,
  )
where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word32, Word8)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import Tenpo.Wasm.Binary (decodeModule)
import Tenpo.Wasm.Interpreter
  ( Config,
    Imports,
    Instance,
    Store,
    Value,
    defaultConfig,
    instantiate,
    invokeExport,
    newStore,
  )
import Tenpo.Wasm.Trap (Trap)
import Tenpo.Wasm.Validate (ValidModule, validateModule)

uleb :: Integer -> [Word8]
uleb n
  | n < 0x80 = [fromInteger n]
  | otherwise = fromInteger (n .&. 0x7F .|. 0x80) : uleb (n `shiftR` 7)

sleb :: Integer -> [Word8]
sleb n =
  let b = fromInteger (n .&. 0x7F) :: Word8
      n' = n `shiftR` 7
   in if (n' == 0 && b .&. 0x40 == 0) || (n' == -1 && b .&. 0x40 /= 0)
        then [b]
        else (b .|. 0x80) : sleb n'

-- | A vector of entries, each already encoded.
vec :: [[Word8]] -> [Word8]
vec xs = uleb (fromIntegral (length xs)) ++ concat xs

-- | A name: its length and its UTF-8 bytes.
name :: Text -> [Word8]
name t = let b = BS.unpack (encodeUtf8 t) in uleb (fromIntegral (length b)) ++ b

i32c :: Integer -> [Word8]
i32c n = 0x41 : sleb n

i64c :: Integer -> [Word8]
i64c n = 0x42 : sleb n

f32c :: Float -> [Word8]
f32c f = 0x43 : le 4 (fromIntegral (castFloatToWord32 f))

f64c :: Double -> [Word8]
f64c d = 0x44 : le 8 (fromIntegral (castDoubleToWord64 d))

le :: Int -> Integer -> [Word8]
le n v = [fromInteger ((v `shiftR` (8 * k)) .&. 0xFF) | k <- [0 .. n - 1]]

localGet, localSet, call, br, brIf :: Integer -> [Word8]
localGet n = 0x20 : uleb n
localSet n = 0x21 : uleb n
call n = 0x10 : uleb n
br n = 0x0C : uleb n
brIf n = 0x0D : uleb n

-- | A block with a block type byte (or bytes), a body and its @end@.
block, loop :: [Word8] -> [[Word8]] -> [Word8]
block bt body = 0x02 : bt ++ concat body ++ [0x0B]
loop bt body = 0x03 : bt ++ concat body ++ [0x0B]

ifElse :: [Word8] -> [[Word8]] -> [[Word8]] -> [Word8]
ifElse bt a b = 0x04 : bt ++ concat a ++ (if null b then [] else 0x05 : concat b) ++ [0x0B]

tI32, tI64, tF32, tF64, tFuncRef, tExternRef :: Word8
tI32 = 0x7F
tI64 = 0x7E
tF32 = 0x7D
tF64 = 0x7C
tFuncRef = 0x70
tExternRef = 0x6F

-- | The parts of a module. Each list holds entries that are already encoded.
data Mod = Mod
  { mTypes :: [[Word8]],
    mImports :: [[Word8]],
    mFuncs :: [Word32],
    mTables :: [[Word8]],
    mMems :: [[Word8]],
    mGlobals :: [[Word8]],
    mExports :: [[Word8]],
    mStart :: Maybe Word32,
    mElems :: [[Word8]],
    mDataCount :: Maybe Word32,
    mCodes :: [[Word8]],
    mDatas :: [[Word8]]
  }

emptyMod :: Mod
emptyMod = Mod [] [] [] [] [] [] [] Nothing [] Nothing [] []

-- | A function type from the bytes of the parameter and result types.
funcType :: [Word8] -> [Word8] -> [Word8]
funcType ps rs = 0x60 : uleb (fromIntegral (length ps)) ++ ps ++ uleb (fromIntegral (length rs)) ++ rs

-- | A function body: groups of locals, the code, and the final @end@.
funcBody :: [(Integer, Word8)] -> [[Word8]] -> [Word8]
funcBody locals code =
  let body = vec [uleb n ++ [t] | (n, t) <- locals] ++ concat code ++ [0x0B]
   in uleb (fromIntegral (length body)) ++ body

-- | An export: its name, its kind (0 function, 1 table, 2 memory, 3 global)
-- and its index.
export :: Text -> Word8 -> Integer -> [Word8]
export n k i = name n ++ [k] ++ uleb i

limits :: Integer -> Maybe Integer -> [Word8]
limits mn Nothing = 0 : uleb mn
limits mn (Just mx) = 1 : uleb mn ++ uleb mx

-- | An active data segment of the memory 0, at a constant offset.
dataActive :: Integer -> [Word8] -> [Word8]
dataActive off bytes = 0 : i32c off ++ [0x0B] ++ uleb (fromIntegral (length bytes)) ++ bytes

section :: Word8 -> [Word8] -> [Word8]
section _ [] = []
section i body = i : uleb (fromIntegral (length body)) ++ body

nonEmptyVec :: [[Word8]] -> [Word8]
nonEmptyVec [] = []
nonEmptyVec xs = vec xs

-- | The bytes of the module.
encode :: Mod -> ByteString
encode m =
  BS.pack $
    [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
      ++ section 1 (nonEmptyVec (mTypes m))
      ++ section 2 (nonEmptyVec (mImports m))
      ++ section 3 (nonEmptyVec (map (uleb . fromIntegral) (mFuncs m)))
      ++ section 4 (nonEmptyVec (mTables m))
      ++ section 5 (nonEmptyVec (mMems m))
      ++ section 6 (nonEmptyVec (mGlobals m))
      ++ section 7 (nonEmptyVec (mExports m))
      ++ maybe [] (section 8 . uleb . fromIntegral) (mStart m)
      ++ section 9 (nonEmptyVec (mElems m))
      ++ maybe [] (section 12 . uleb . fromIntegral) (mDataCount m)
      ++ section 10 (nonEmptyVec (mCodes m))
      ++ section 11 (nonEmptyVec (mDatas m))

fuelPlenty :: Int
fuelPlenty = 10000000

-- | Read and validate a module.
decodeValid :: Mod -> Either String ValidModule
decodeValid m = decodeModule (encode m) >>= validateModule

-- | Instantiate a module in a new store.
instantiateMod :: Config -> Imports' -> Mod -> IO (Either String (Store, Instance))
instantiateMod cfg mkImports m = do
  st <- newStore cfg
  case decodeValid m of
    Left e -> pure (Left e)
    Right vm -> do
      imports <- mkImports st
      fmap (st,) <$> instantiate st imports vm fuelPlenty

type Imports' = Store -> IO Imports

-- | Instantiate a module without imports and call an export.
runMod :: Mod -> Text -> [Value] -> IO (Either String (Either Trap [Value]))
runMod m n args = do
  r <- instantiateMod defaultConfig (const (pure mempty)) m
  case r of
    Left e -> pure (Left e)
    Right (st, inst) -> Right <$> invokeExport st inst n args fuelPlenty

-- | The module of one function, exported as @f@: the parameter and result
-- types, the locals, and the code.
fn :: [Word8] -> [Word8] -> [(Integer, Word8)] -> [[Word8]] -> Mod
fn ps rs locals code =
  emptyMod
    { mTypes = [funcType ps rs],
      mFuncs = [0],
      mExports = [export (T.pack "f") 0 0],
      mCodes = [funcBody locals code]
    }

-- | Run a single function module on the arguments.
runFn :: [Word8] -> [Word8] -> [(Integer, Word8)] -> [[Word8]] -> [Value] -> IO (Either String (Either Trap [Value]))
runFn ps rs locals code = runMod (fn ps rs locals code) (T.pack "f")
