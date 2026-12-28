-- | The interpreter: instantiating a validated module and calling its
-- functions.
--
-- A program runs under three limits that the host chooses: a /fuel/ that every
-- executed instruction burns (when it is gone the call stops with
-- 'TrapOutOfFuel'), a cap on the size of every memory and table, and a cap on
-- the depth of calls. A program can reach only what the host puts in its
-- 'Imports'.
--
-- The memory is read and written with the byte order of the host, which must
-- be little-endian, as it is on every platform that tenpo supports.
module Tenpo.Wasm.Interpreter
  ( -- * The store
    Config (..),
    defaultConfig,
    Store,
    newStore,

    -- * Values
    Value (..),
    valueType,

    -- * Host objects
    ExternVal (..),
    Imports,
    Callable,
    callableType,
    MemInst,
    TableInst,
    GlobalInst,
    newHostFunc,
    newMemory,
    newGlobal,
    readGlobal,
    writeGlobal,
    memoryBytes,
    memoryRead,
    memoryWrite,

    -- * Running
    Instance,
    instanceExports,
    instantiate,
    invoke,
    invokeExport,
  )
where

import Control.Exception (throwIO, try)
import Control.Monad (foldM, forM, forM_, unless, void, when, zipWithM_)
import Data.Bits (shiftR, unsafeShiftL, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes, fillBytes, moveBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import Tenpo.Wasm.MemOp (MemAccess (MemAccess), loadAccess, storeAccess)
import Tenpo.Wasm.Numeric (NumOp (Binary, BinaryTrap, Unary, UnaryTrap), numericOp)
import Tenpo.Wasm.Structure
  ( BlockType,
    DataMode (DataActive, DataPassive),
    DataSegment (dsBytes, dsMode),
    ElemMode (ElemActive, ElemDeclarative, ElemPassive),
    ElemSegment (esInit, esMode),
    Export (Export),
    ExportDesc (ExportFunc, ExportGlobal, ExportMem, ExportTable),
    Func (Func),
    FuncType (FuncType),
    Global (Global),
    GlobalType (GlobalType),
    HeapType (ExternHeap, FuncHeap),
    Import (Import),
    ImportDesc (ImportFunc, ImportGlobal, ImportMem, ImportTable),
    Instr
      ( Block,
        Br,
        BrIf,
        BrTable,
        Call,
        CallIndirect,
        DataDrop,
        Drop,
        ElemDrop,
        F32Const,
        F64Const,
        GlobalGet,
        GlobalSet,
        I32Const,
        I64Const,
        If,
        Load,
        LocalGet,
        LocalSet,
        LocalTee,
        Loop,
        MemoryCopy,
        MemoryFill,
        MemoryGrow,
        MemoryInit,
        MemorySize,
        Nop,
        Numeric,
        RefFunc,
        RefIsNull,
        RefNull,
        Return,
        ReturnCall,
        ReturnCallIndirect,
        Select,
        Store,
        TableCopy,
        TableFill,
        TableGet,
        TableGrow,
        TableInit,
        TableSet,
        TableSize,
        Unreachable
      ),
    Limits (Limits),
    MemArg (maOffset),
    MemType (MemType),
    Module
      ( modDatas,
        modElems,
        modExports,
        modFuncs,
        modGlobals,
        modImports,
        modMems,
        modStart,
        modTables,
        modTypes
      ),
    NumType (F32, F64, I32, I64),
    RefType (RefType),
    TableType (TableType),
    ValType (NumT, RefT),
  )
import Tenpo.Wasm.Trap
  ( Trap
      ( TrapCallStackExhausted,
        TrapHost,
        TrapIndirectCallTypeMismatch,
        TrapInvalidCall,
        TrapOutOfBoundsMemory,
        TrapOutOfBoundsTable,
        TrapOutOfFuel,
        TrapUndefinedElement,
        TrapUninitializedElement,
        TrapUnreachable
      ),
  )
import Tenpo.Wasm.Validate (ValidModule, blockSig, validModule)

-- * The store

-- | The limits that every program in a store runs under.
data Config = Config
  { -- | The most pages (64 KiB each) that a memory may have.
    cfgMaxMemoryPages :: !Word64,
    -- | The most elements that a table may have.
    cfgMaxTableSize :: !Word64,
    -- | The deepest nesting of calls.
    cfgMaxCallDepth :: !Int
  }
  deriving (Eq, Show)

-- | 64 MiB of memory, a million table elements and 1000 nested calls. These
-- are provisional numbers without a measured basis.
defaultConfig :: Config
defaultConfig = Config 1024 1000000 1000

data Store = MkStore
  { stConfig :: !Config,
    stFuel :: !(IORef Int),
    stNext :: !(IORef Int),
    -- | Every function that a reference may name, by its id.
    stFuncs :: !(IORef (IntMap Callable))
  }

newStore :: Config -> IO Store
newStore cfg = MkStore cfg <$> newIORef 0 <*> newIORef 0 <*> newIORef IM.empty

freshId :: Store -> IO Int
freshId st = do
  n <- readIORef (stNext st)
  writeIORef (stNext st) (n + 1)
  pure n

-- * Values

-- | A value that crosses the border between the host and a program.
data Value
  = I32Val !Word32
  | I64Val !Word64
  | F32Val !Float
  | F64Val !Double
  | -- | A reference to a function, by its id; 'Nothing' is null.
    FuncRefVal !(Maybe Int)
  | -- | An opaque handle that the host defines; 'Nothing' is null. The handle
    -- 'maxBound' is reserved.
    ExternRefVal !(Maybe Word64)
  deriving (Eq, Show)

-- | The type of a value.
valueType :: Value -> ValType
valueType v = case v of
  I32Val _ -> NumT I32
  I64Val _ -> NumT I64
  F32Val _ -> NumT F32
  F64Val _ -> NumT F64
  FuncRefVal _ -> RefT (RefType True FuncHeap)
  ExternRefVal _ -> RefT (RefType True ExternHeap)

-- | The null reference in the raw representation.
nullRef :: Word64
nullRef = maxBound

toRaw :: Value -> Word64
toRaw v = case v of
  I32Val w -> fromIntegral w
  I64Val w -> w
  F32Val f -> fromIntegral (castFloatToWord32 f)
  F64Val d -> castDoubleToWord64 d
  FuncRefVal m -> maybe nullRef fromIntegral m
  ExternRefVal m -> fromMaybe nullRef m

fromRaw :: ValType -> Word64 -> Value
fromRaw t w = case t of
  NumT I32 -> I32Val (fromIntegral w)
  NumT I64 -> I64Val w
  NumT F32 -> F32Val (castWord32ToFloat (fromIntegral w))
  NumT F64 -> F64Val (castWord64ToDouble w)
  RefT (RefType _ FuncHeap) -> FuncRefVal (if w == nullRef then Nothing else Just (fromIntegral w))
  RefT (RefType _ ExternHeap) -> ExternRefVal (if w == nullRef then Nothing else Just w)

-- | The value that a local starts with.
zeroOf :: ValType -> Word64
zeroOf (NumT _) = 0
zeroOf (RefT _) = nullRef

-- * Instances

-- | A function: one of a module (its id, its type, its instance, the initial
-- values of its parameters and locals, and its code), or one of the host (its
-- id, its type and its meaning).
data Callable
  = WasmC !Int !FuncType Instance !(VU.Vector Word64) [Op]
  | HostC !Int !FuncType ([Value] -> IO [Value])

cId :: Callable -> Int
cId (WasmC i _ _ _ _) = i
cId (HostC i _ _) = i

cType :: Callable -> FuncType
cType (WasmC _ t _ _ _) = t
cType (HostC _ t _) = t

callableType :: Callable -> FuncType
callableType = cType

data MemData = MemData
  { mdPtr :: !(ForeignPtr Word8),
    mdPages :: !Word64
  }

data MemInst = MemInst
  { miData :: !(IORef MemData),
    miMax :: !(Maybe Word64)
  }

data TableInst = TableInst
  { tiElems :: !(IORef (VUM.IOVector Word64)),
    tiMax :: !(Maybe Word64),
    tiType :: !RefType
  }

data GlobalInst = GlobalInst
  { giType :: !GlobalType,
    giRef :: !(IORef Word64)
  }

data ExternVal
  = ExtFunc Callable
  | ExtTable TableInst
  | ExtMem MemInst
  | ExtGlobal GlobalInst

-- | What a module imports, by module name and name.
type Imports = Map (Text, Text) ExternVal

data Instance = Instance
  { iStore :: Store,
    iFuncs :: Vector Callable,
    iTables :: Vector TableInst,
    iMems :: Vector MemInst,
    iGlobals :: Vector GlobalInst,
    iElems :: Vector (IORef (VU.Vector Word64)),
    iDatas :: Vector (IORef ByteString),
    iExports :: Map Text ExternVal
  }

instanceExports :: Instance -> Map Text ExternVal
instanceExports = iExports

-- | A function of the host, for a program to import.
newHostFunc :: Store -> FuncType -> ([Value] -> IO [Value]) -> IO ExternVal
newHostFunc st ft f = do
  i <- freshId st
  let c = HostC i ft f
  modifyIORef' (stFuncs st) (IM.insert i c)
  pure (ExtFunc c)

pageSize :: Word64
pageSize = 65536

-- | A memory of the host, within the cap of the store.
newMemory :: Store -> Limits -> IO (Either String ExternVal)
newMemory st (Limits mn mx)
  | mn > 65536 || maybe False (> 65536) mx = pure (Left "memory size must be at most 65536 pages")
  | mn > cfgMaxMemoryPages (stConfig st) = pure (Left "memory exceeds the limit of the store")
  | maybe False (< mn) mx = pure (Left "size minimum must not be greater than maximum")
  | otherwise = do
      d <- allocMem mn
      ref <- newIORef d
      pure (Right (ExtMem (MemInst ref mx)))

allocMem :: Word64 -> IO MemData
allocMem pages = do
  let n = fromIntegral (pages * pageSize)
  p <- mallocForeignPtrBytes n
  withForeignPtr p $ \q -> fillBytes q 0 n
  pure (MemData p pages)

-- | A global of the host, for a program to import.
newGlobal :: GlobalType -> Value -> IO (Either String ExternVal)
newGlobal gt@(GlobalType _ t) v
  | valueType v /= t = pure (Left "the value does not have the type of the global")
  | otherwise = do
      r <- newIORef (toRaw v)
      pure (Right (ExtGlobal (GlobalInst gt r)))

readGlobal :: GlobalInst -> IO Value
readGlobal (GlobalInst (GlobalType _ t) r) = fromRaw t <$> readIORef r

-- | Set a mutable global; 'False' if it is immutable or the type differs.
writeGlobal :: GlobalInst -> Value -> IO Bool
writeGlobal (GlobalInst (GlobalType m t) r) v
  | m && valueType v == t = writeIORef r (toRaw v) >> pure True
  | otherwise = pure False

-- | The size of a memory in bytes.
memoryBytes :: MemInst -> IO Word64
memoryBytes m = (* pageSize) . mdPages <$> readIORef (miData m)

-- | Copy bytes out of a memory; 'Nothing' if the range is outside it.
memoryRead :: MemInst -> Word64 -> Int -> IO (Maybe ByteString)
memoryRead m addr len = do
  MemData p pages <- readIORef (miData m)
  if len < 0 || addr + fromIntegral len > pages * pageSize
    then pure Nothing
    else withForeignPtr p $ \q -> Just <$> BS.packCStringLen (castPtr q `plusPtr` fromIntegral addr, len)

-- | Copy bytes into a memory; 'False' if the range is outside it.
memoryWrite :: MemInst -> Word64 -> ByteString -> IO Bool
memoryWrite m addr bs = do
  MemData p pages <- readIORef (miData m)
  if addr + fromIntegral (BS.length bs) > pages * pageSize
    then pure False
    else do
      withForeignPtr p $ \q -> unsafeUseAsCStringLen bs $ \(src, n) ->
        copyBytes (q `plusPtr` fromIntegral addr) (castPtr src) n
      pure True

-- * Compiled code

-- | An instruction with what the interpreter would otherwise look up on every
-- step: the meaning of numeric instructions, the arity of every block and
-- label, and the function type of an indirect call.
data Op
  = OUnreachable
  | ONop
  | -- | The number of parameters and of results, and the body.
    OBlock !Int !Int [Op]
  | OLoop !Int !Int [Op]
  | OIf !Int !Int [Op] [Op]
  | -- | The depth of the label and its arity.
    OBr !Int !Int
  | OBrIf !Int !Int
  | OBrTable !(Vector (Int, Int)) !(Int, Int)
  | OCall !Int
  | OCallIndirect !FuncType !Int
  | OReturnCall !Int
  | OReturnCallIndirect !FuncType !Int
  | ODrop
  | OSelect
  | OLocalGet !Int
  | OLocalSet !Int
  | OLocalTee !Int
  | OGlobalGet !Int
  | OGlobalSet !Int
  | OLoad !MemAccess !Word64
  | OStore !MemAccess !Word64
  | OConst !Word64
  | OUn !(Word64 -> Word64)
  | OBin !(Word64 -> Word64 -> Word64)
  | OUnTrap !(Word64 -> Either Trap Word64)
  | OBinTrap !(Word64 -> Word64 -> Either Trap Word64)
  | -- | The rest, which are rare: reference, table and bulk instructions, and
    -- @memory.size@ and @memory.grow@.
    OOther !Instr

-- | Compile a body. The list holds the arities of the labels around it,
-- innermost first.
compileBody :: Vector FuncType -> [Int] -> [Instr] -> [Op]
compileBody tys labels = map (compileInstr tys labels)

compileInstr :: Vector FuncType -> [Int] -> Instr -> Op
compileInstr tys labels i = case i of
  Unreachable -> OUnreachable
  Nop -> ONop
  Block bt body -> let (np, nr) = arity bt in OBlock np nr (sub (nr : labels) body)
  Loop bt body -> let (np, nr) = arity bt in OLoop np nr (sub (np : labels) body)
  If bt a b -> let (np, nr) = arity bt in OIf np nr (sub (nr : labels) a) (sub (nr : labels) b)
  Br l -> uncurry OBr (target l)
  BrIf l -> uncurry OBrIf (target l)
  BrTable ls d -> OBrTable (V.fromList (map target ls)) (target d)
  Return -> OBr (length labels - 1) (last labels)
  Call f -> OCall (fromIntegral f)
  CallIndirect ty t -> OCallIndirect (tyOf ty) (fromIntegral t)
  ReturnCall f -> OReturnCall (fromIntegral f)
  ReturnCallIndirect ty t -> OReturnCallIndirect (tyOf ty) (fromIntegral t)
  Drop -> ODrop
  Select _ -> OSelect
  LocalGet n -> OLocalGet (fromIntegral n)
  LocalSet n -> OLocalSet (fromIntegral n)
  LocalTee n -> OLocalTee (fromIntegral n)
  GlobalGet n -> OGlobalGet (fromIntegral n)
  GlobalSet n -> OGlobalSet (fromIntegral n)
  Load op ma -> maybe (OOther i) (\a -> OLoad a (maOffset ma)) (loadAccess op)
  Store op ma -> maybe (OOther i) (\a -> OStore a (maOffset ma)) (storeAccess op)
  I32Const w -> OConst (fromIntegral w)
  I64Const w -> OConst w
  F32Const w -> OConst (fromIntegral w)
  F64Const w -> OConst w
  Numeric op -> case numericOp op of
    Just (_, Unary f) -> OUn f
    Just (_, Binary f) -> OBin f
    Just (_, UnaryTrap f) -> OUnTrap f
    Just (_, BinaryTrap f) -> OBinTrap f
    Nothing -> OOther i
  _ -> OOther i
  where
    sub = compileBody tys
    target l = let l' = fromIntegral l in (l', labels !! l')
    tyOf ty = fromMaybe (FuncType [] []) (tys V.!? fromIntegral ty)
    arity :: BlockType -> (Int, Int)
    arity bt = case blockSig tys bt of
      Right (ps, rs) -> (length ps, length rs)
      Left _ -> (0, 0)

-- * Execution

data Env = Env
  { eInst :: Instance,
    eLocals :: VUM.IOVector Word64,
    eDepth :: !Int
  }

-- | How a run of instructions ends.
data Res
  = -- | It fell through; the stack has the values, top first.
    Fall [Word64]
  | -- | A branch to a label that many levels out, with the values it takes.
    Jump !Int [Word64]
  | -- | A tail call, with the arguments in order.
    Tail Callable [Word64]

burn :: Store -> IO ()
burn st = do
  f <- readIORef (stFuel st)
  if f <= 0 then throwIO TrapOutOfFuel else writeIORef (stFuel st) (f - 1)

w32 :: Word64 -> Word32
w32 = fromIntegral

bad :: IO a
bad = error "tenpo-wasm: the stack does not match the validated code"

orTrap :: Either Trap a -> IO a
orTrap = either throwIO pure

-- | Call a function with its arguments in order; the results come in order.
callC :: Int -> Callable -> [Word64] -> IO [Word64]
callC depth c args = case c of
  HostC _ (FuncType ps rs) f -> do
    out <- f (zipWith fromRaw ps args)
    unless (map valueType out == rs) $ throwIO (TrapHost "the host function returned values of the wrong types")
    forM_ out $ \case
      ExternRefVal (Just h) | h == nullRef -> throwIO (TrapHost "the handle maxBound is reserved")
      _ -> pure ()
    pure (map toRaw out)
  WasmC _ (FuncType ps _) inst initial body -> do
    let st = iStore inst
    when (depth > cfgMaxCallDepth (stConfig st)) $ throwIO TrapCallStackExhausted
    locals <- VU.thaw initial
    zipWithM_ (VUM.write locals) [0 .. length ps - 1] args
    r <- run (Env inst locals depth) body []
    case r of
      Fall s -> pure (reverse s)
      Jump _ s -> pure (reverse s)
      Tail c' args' -> callC depth c' args'

run :: Env -> [Op] -> [Word64] -> IO Res
run env = go
  where
    inst = eInst env
    store = iStore inst

    go [] st = pure (Fall st)
    go (o : os) st = burn store >> step o os st

    step o os st = case o of
      ONop -> go os st
      OUnreachable -> throwIO TrapUnreachable
      OConst c -> go os (c : st)
      OUn f -> case st of
        a : r -> go os (f a : r)
        _ -> bad
      OBin f -> case st of
        b : a : r -> go os (f a b : r)
        _ -> bad
      OUnTrap f -> case st of
        a : r -> orTrap (f a) >>= \v -> go os (v : r)
        _ -> bad
      OBinTrap f -> case st of
        b : a : r -> orTrap (f a b) >>= \v -> go os (v : r)
        _ -> bad
      ODrop -> case st of
        _ : r -> go os r
        _ -> bad
      OSelect -> case st of
        c : b : a : r -> go os ((if w32 c /= 0 then a else b) : r)
        _ -> bad
      OLocalGet n -> VUM.read (eLocals env) n >>= \v -> go os (v : st)
      OLocalSet n -> case st of
        v : r -> VUM.write (eLocals env) n v >> go os r
        _ -> bad
      OLocalTee n -> case st of
        v : _ -> VUM.write (eLocals env) n v >> go os st
        _ -> bad
      OGlobalGet n -> readIORef (giRef (iGlobals inst V.! n)) >>= \v -> go os (v : st)
      OGlobalSet n -> case st of
        v : r -> writeIORef (giRef (iGlobals inst V.! n)) v >> go os r
        _ -> bad
      OBlock np _ body -> do
        let (args, rest) = splitAt np st
        r <- run env body args
        case r of
          Fall s -> go os (s ++ rest)
          Jump 0 vs -> go os (vs ++ rest)
          Jump n vs -> pure (Jump (n - 1) vs)
          Tail {} -> pure r
      OLoop np _ body -> do
        let (args0, rest) = splitAt np st
            loop args = do
              r <- run env body args
              case r of
                Fall s -> go os (s ++ rest)
                Jump 0 vs -> burn store >> loop vs
                Jump n vs -> pure (Jump (n - 1) vs)
                Tail {} -> pure r
        loop args0
      OIf np _ a b -> case st of
        c : r -> do
          let (args, rest) = splitAt np r
          res <- run env (if w32 c /= 0 then a else b) args
          case res of
            Fall s -> go os (s ++ rest)
            Jump 0 vs -> go os (vs ++ rest)
            Jump n vs -> pure (Jump (n - 1) vs)
            Tail {} -> pure res
        _ -> bad
      OBr l n -> pure (Jump l (take n st))
      OBrIf l n -> case st of
        c : r -> if w32 c /= 0 then pure (Jump l (take n r)) else go os r
        _ -> bad
      OBrTable ts d -> case st of
        c : r ->
          let (l, n) = fromMaybe d (ts V.!? fromIntegral (w32 c))
           in pure (Jump l (take n r))
        _ -> bad
      OCall f -> do
        let c = iFuncs inst V.! f
            (args, rest) = takeArgs c st
        out <- callC (eDepth env + 1) c args
        go os (pushAll out rest)
      OReturnCall f -> do
        let c = iFuncs inst V.! f
            (args, _) = takeArgs c st
        pure (Tail c args)
      OCallIndirect ty t -> case st of
        i : r -> do
          c <- indirect ty t i
          let (args, rest) = takeArgs c r
          out <- callC (eDepth env + 1) c args
          go os (pushAll out rest)
        _ -> bad
      OReturnCallIndirect ty t -> case st of
        i : r -> do
          c <- indirect ty t i
          let (args, _) = takeArgs c r
          pure (Tail c args)
        _ -> bad
      OLoad acc off -> case st of
        a : r -> loadMem inst acc off a >>= \v -> go os (v : r)
        _ -> bad
      OStore acc off -> case st of
        v : a : r -> storeMem inst acc off a v >> go os r
        _ -> bad
      OOther i -> other inst i st >>= go os

    indirect ty t i = do
      let tbl = iTables inst V.! t
      elems <- readIORef (tiElems tbl)
      let idx = fromIntegral (w32 i)
      when (idx >= VUM.length elems) $ throwIO TrapUndefinedElement
      ref <- VUM.read elems idx
      when (ref == nullRef) $ throwIO TrapUninitializedElement
      reg <- readIORef (stFuncs store)
      case IM.lookup (fromIntegral ref) reg of
        Nothing -> throwIO TrapUninitializedElement
        Just c -> do
          when (cType c /= ty) $ throwIO TrapIndirectCallTypeMismatch
          pure c

-- | The arguments of a call, in order, and the stack below them.
takeArgs :: Callable -> [Word64] -> ([Word64], [Word64])
takeArgs c st =
  let FuncType ps _ = cType c
      (a, r) = splitAt (length ps) st
   in (reverse a, r)

-- | Push results that are in order.
pushAll :: [Word64] -> [Word64] -> [Word64]
pushAll out st = foldl (flip (:)) st out

-- * Memory access

effective :: Word64 -> Word64 -> Word64
effective off a = off + fromIntegral (w32 a)

loadMem :: Instance -> MemAccess -> Word64 -> Word64 -> IO Word64
loadMem inst (MemAccess ty bytes signed) off a = do
  MemData p pages <- readIORef (miData (iMems inst V.! 0))
  let ea = effective off a
  when (ea + fromIntegral bytes > pages * pageSize) $ throwIO TrapOutOfBoundsMemory
  raw <- withForeignPtr p $ \q -> peekSized q (fromIntegral ea) bytes
  pure (extend ty bytes signed raw)

peekSized :: Ptr Word8 -> Int -> Int -> IO Word64
peekSized q o bytes = case bytes of
  1 -> fromIntegral <$> (peekByteOff q o :: IO Word8)
  2 -> fromIntegral <$> (peekByteOff q o :: IO Word16)
  4 -> fromIntegral <$> (peekByteOff q o :: IO Word32)
  _ -> peekByteOff q o

extend :: NumType -> Int -> Bool -> Word64 -> Word64
extend ty bytes signed w
  | not signed = w
  | otherwise =
      let s = 64 - 8 * bytes
          v = fromIntegral ((fromIntegral (w `unsafeShiftL` s) :: Int64) `shiftR` s) :: Word64
       in if ty == I32 then v .&. 0xFFFFFFFF else v

storeMem :: Instance -> MemAccess -> Word64 -> Word64 -> Word64 -> IO ()
storeMem inst (MemAccess _ bytes _) off a v = do
  MemData p pages <- readIORef (miData (iMems inst V.! 0))
  let ea = effective off a
  when (ea + fromIntegral bytes > pages * pageSize) $ throwIO TrapOutOfBoundsMemory
  withForeignPtr p $ \q -> case bytes of
    1 -> pokeByteOff q (fromIntegral ea) (fromIntegral v :: Word8)
    2 -> pokeByteOff q (fromIntegral ea) (fromIntegral v :: Word16)
    4 -> pokeByteOff q (fromIntegral ea) (fromIntegral v :: Word32)
    _ -> pokeByteOff q (fromIntegral ea) v

-- * The rare instructions

-- | Run one of the rare instructions on the stack.
other :: Instance -> Instr -> [Word64] -> IO [Word64]
other inst i st = case (i, st) of
  (MemorySize, _) -> do
    MemData _ pages <- readIORef (miData mem0)
    pure (pages : st)
  (MemoryGrow, d : r) -> do
    md@(MemData p pages) <- readIORef (miData mem0)
    let new = pages + fromIntegral (w32 d)
        cap = min (fromMaybe 65536 (miMax mem0)) (cfgMaxMemoryPages cfg)
    if new > cap
      then pure (0xFFFFFFFF : r)
      else do
        nd <- allocMem new
        withForeignPtr p $ \src -> withForeignPtr (mdPtr nd) $ \dst ->
          copyBytes dst src (fromIntegral (mdPages md * pageSize))
        writeIORef (miData mem0) nd
        pure (pages : r)
  (MemoryInit d, n : s : dst : r) -> do
    seg <- readIORef (iDatas inst V.! fromIntegral d)
    MemData p pages <- readIORef (miData mem0)
    let (n', s', dst') = (fromIntegral (w32 n), fromIntegral (w32 s), fromIntegral (w32 dst)) :: (Word64, Word64, Word64)
    when (s' + n' > fromIntegral (BS.length seg) || dst' + n' > pages * pageSize) $ throwIO TrapOutOfBoundsMemory
    withForeignPtr p $ \q -> unsafeUseAsCStringLen seg $ \(src, _) ->
      copyBytes (q `plusPtr` fromIntegral dst') (castPtr src `plusPtr` fromIntegral s') (fromIntegral n')
    pure r
  (DataDrop d, _) -> writeIORef (iDatas inst V.! fromIntegral d) BS.empty >> pure st
  (MemoryCopy, n : s : d : r) -> do
    MemData p pages <- readIORef (miData mem0)
    let (n', s', d') = (fromIntegral (w32 n), fromIntegral (w32 s), fromIntegral (w32 d)) :: (Word64, Word64, Word64)
    when (s' + n' > pages * pageSize || d' + n' > pages * pageSize) $ throwIO TrapOutOfBoundsMemory
    withForeignPtr p $ \q -> moveBytes (q `plusPtr` fromIntegral d') (q `plusPtr` fromIntegral s') (fromIntegral n')
    pure r
  (MemoryFill, n : v : d : r) -> do
    MemData p pages <- readIORef (miData mem0)
    let (n', d') = (fromIntegral (w32 n), fromIntegral (w32 d)) :: (Word64, Word64)
    when (d' + n' > pages * pageSize) $ throwIO TrapOutOfBoundsMemory
    withForeignPtr p $ \q -> fillBytes (q `plusPtr` fromIntegral d') (fromIntegral v) (fromIntegral n')
    pure r
  (RefNull _, _) -> pure (nullRef : st)
  (RefIsNull, v : r) -> pure ((if v == nullRef then 1 else 0) : r)
  (RefFunc f, _) -> pure (fromIntegral (cId (iFuncs inst V.! fromIntegral f)) : st)
  (TableGet t, ix : r) -> do
    es <- readIORef (tiElems (table t))
    let k = fromIntegral (w32 ix)
    when (k >= VUM.length es) $ throwIO TrapOutOfBoundsTable
    v <- VUM.read es k
    pure (v : r)
  (TableSet t, v : ix : r) -> do
    es <- readIORef (tiElems (table t))
    let k = fromIntegral (w32 ix)
    when (k >= VUM.length es) $ throwIO TrapOutOfBoundsTable
    VUM.write es k v
    pure r
  (TableSize t, _) -> do
    es <- readIORef (tiElems (table t))
    pure (fromIntegral (VUM.length es) : st)
  (TableGrow t, n : v : r) -> do
    let tbl = table t
    es <- readIORef (tiElems tbl)
    let old = VUM.length es
        new = fromIntegral old + fromIntegral (w32 n) :: Word64
        cap = min (fromMaybe 0xFFFFFFFF (tiMax tbl)) (cfgMaxTableSize cfg)
    if new > cap
      then pure (0xFFFFFFFF : r)
      else do
        es' <- VUM.grow es (fromIntegral (w32 n))
        forM_ [old .. fromIntegral new - 1] $ \k -> VUM.write es' k v
        writeIORef (tiElems tbl) es'
        pure (fromIntegral old : r)
  (TableFill t, n : v : ix : r) -> do
    es <- readIORef (tiElems (table t))
    let (n', k) = (fromIntegral (w32 n), fromIntegral (w32 ix)) :: (Int, Int)
    when (k + n' > VUM.length es) $ throwIO TrapOutOfBoundsTable
    forM_ [k .. k + n' - 1] $ \j -> VUM.write es j v
    pure r
  (TableInit t e, n : s : d : r) -> do
    es <- readIORef (tiElems (table t))
    seg <- readIORef (iElems inst V.! fromIntegral e)
    let (n', s', d') = (fromIntegral (w32 n), fromIntegral (w32 s), fromIntegral (w32 d)) :: (Int, Int, Int)
    when (s' + n' > VU.length seg || d' + n' > VUM.length es) $ throwIO TrapOutOfBoundsTable
    forM_ [0 .. n' - 1] $ \j -> VUM.write es (d' + j) (seg VU.! (s' + j))
    pure r
  (ElemDrop e, _) -> writeIORef (iElems inst V.! fromIntegral e) VU.empty >> pure st
  (TableCopy dt stbl, n : s : d : r) -> do
    des <- readIORef (tiElems (table dt))
    ses <- readIORef (tiElems (table stbl))
    let (n', s', d') = (fromIntegral (w32 n), fromIntegral (w32 s), fromIntegral (w32 d)) :: (Int, Int, Int)
    when (s' + n' > VUM.length ses || d' + n' > VUM.length des) $ throwIO TrapOutOfBoundsTable
    VUM.move (VUM.slice d' n' des) (VUM.slice s' n' ses)
    pure r
  _ -> bad
  where
    cfg = stConfig (iStore inst)
    mem0 = iMems inst V.! 0
    table t = iTables inst V.! fromIntegral t

-- * Instantiation

-- | Instantiate a module. The start function runs on the given fuel. The
-- result is an error message if an import is missing or has the wrong type, if
-- a memory or a table is above the cap, or if the module traps while it is set
-- up.
instantiate :: Store -> Imports -> ValidModule -> Int -> IO (Either String Instance)
instantiate st imports vm fuel = do
  let m = validModule vm
      tys = V.fromList (modTypes m)
  case mapM (resolveImport tys imports) (modImports m) of
    Left e -> pure (Left e)
    Right resolved -> do
      let impFuncs = [c | ExtFunc c <- resolved]
          impTables = [t | ExtTable t <- resolved]
          impMems = [x | ExtMem x <- resolved]
          impGlobals = [g | ExtGlobal g <- resolved]
          cfg = stConfig st
      -- Check the caps before anything is allocated.
      let tooBigMem = any (\(MemType (Limits mn _)) -> mn > cfgMaxMemoryPages cfg) (modMems m)
          tooBigTable = any (\(TableType (Limits mn _) _) -> mn > cfgMaxTableSize cfg) (modTables m)
      if tooBigMem
        then pure (Left "memory exceeds the limit of the store")
        else
          if tooBigTable
            then pure (Left "table exceeds the limit of the store")
            else do
              fids <- forM (modFuncs m) (const (freshId st))
              mems <- forM (modMems m) $ \(MemType (Limits mn mx)) -> do
                d <- allocMem mn
                r <- newIORef d
                pure (MemInst r mx)
              tables <- forM (modTables m) $ \(TableType (Limits mn mx) rt) -> do
                v <- VUM.replicate (fromIntegral mn) nullRef
                r <- newIORef v
                pure (TableInst r mx rt)
              let funcIds0 = V.fromList (map cId impFuncs)
                  funcIds = funcIds0 V.++ V.fromList fids
              globalsDef <-
                foldM
                  ( \acc (Global gt@(GlobalType _ _) ex) -> do
                      let gsSoFar = V.fromList (impGlobals ++ acc)
                      v <- evalConst funcIds gsSoFar ex
                      r <- newIORef v
                      pure (acc ++ [GlobalInst gt r])
                  )
                  []
                  (modGlobals m)
              let allGlobals = V.fromList (impGlobals ++ globalsDef)
              elemVals <- forM (modElems m) $ \e -> VU.fromList <$> mapM (evalConst funcIds allGlobals) (esInit e)
              elemRefs <- mapM newIORef elemVals
              dataRefs <- mapM (newIORef . dsBytes) (modDatas m)
              let funcs =
                    V.fromList impFuncs
                      V.++ V.fromList
                        [ WasmC i ft inst (VU.fromList (map zeroOf (ps ++ locals))) (compileBody tys [length rs] body)
                        | (i, Func tyIdx locals body) <- zip fids (modFuncs m),
                          let ft@(FuncType ps rs) = tys V.! fromIntegral tyIdx
                        ]
                  exportsMap =
                    M.fromList
                      [ (n, ev)
                      | Export n d <- modExports m,
                        let ev = case d of
                              ExportFunc i -> ExtFunc (funcs V.! fromIntegral i)
                              ExportTable i -> ExtTable (tablesAll V.! fromIntegral i)
                              ExportMem i -> ExtMem (memsAll V.! fromIntegral i)
                              ExportGlobal i -> ExtGlobal (allGlobals V.! fromIntegral i)
                      ]
                  tablesAll = V.fromList (impTables ++ tables)
                  memsAll = V.fromList (impMems ++ mems)
                  inst =
                    Instance
                      { iStore = st,
                        iFuncs = funcs,
                        iTables = tablesAll,
                        iMems = memsAll,
                        iGlobals = allGlobals,
                        iElems = V.fromList elemRefs,
                        iDatas = V.fromList dataRefs,
                        iExports = exportsMap
                      }
              forM_ (V.toList funcs) $ \c -> modifyIORef' (stFuncs st) (IM.insert (cId c) c)
              writeIORef (stFuel st) fuel
              r <- try (initialise inst m funcIds allGlobals)
              case r of
                Left t -> pure (Left ("trap while instantiating: " ++ show (t :: Trap)))
                Right () -> pure (Right inst)

-- | The segments and the start function.
initialise :: Instance -> Module -> Vector Int -> Vector GlobalInst -> IO ()
initialise inst m funcIds globals = do
  forM_ (zip [0 ..] (modElems m)) $ \(k, e) -> case esMode e of
    ElemActive t off -> do
      o <- evalConst funcIds globals off
      seg <- readIORef (iElems inst V.! k)
      _ <- other inst (TableInit (fromIntegral t) (fromIntegral k)) [fromIntegral (VU.length seg), 0, o]
      writeIORef (iElems inst V.! k) VU.empty
    ElemDeclarative -> writeIORef (iElems inst V.! k) VU.empty
    ElemPassive -> pure ()
  forM_ (zip [0 ..] (modDatas m)) $ \(k, d) -> case dsMode d of
    DataActive _ off -> do
      o <- evalConst funcIds globals off
      _ <- other inst (MemoryInit (fromIntegral k)) [fromIntegral (BS.length (dsBytes d)), 0, o]
      writeIORef (iDatas inst V.! k) BS.empty
    DataPassive -> pure ()
  case modStart m of
    Nothing -> pure ()
    Just s -> void (callC 0 (iFuncs inst V.! fromIntegral s) [])

-- | Evaluate a constant expression to its raw value.
evalConst :: Vector Int -> Vector GlobalInst -> [Instr] -> IO Word64
evalConst funcIds globals body = do
  s <- foldM stepC [] body
  case s of
    v : _ -> pure v
    [] -> bad
  where
    stepC s i = case i of
      I32Const w -> pure (fromIntegral w : s)
      I64Const w -> pure (w : s)
      F32Const w -> pure (fromIntegral w : s)
      F64Const w -> pure (w : s)
      RefNull _ -> pure (nullRef : s)
      RefFunc f -> pure (fromIntegral (funcIds V.! fromIntegral f) : s)
      GlobalGet n -> (: s) <$> readIORef (giRef (globals V.! fromIntegral n))
      Numeric op -> case (numericOp op, s) of
        (Just (_, Binary f), b : a : r) -> pure (f a b : r)
        _ -> bad
      _ -> bad

-- | Find an import and check its type.
resolveImport :: Vector FuncType -> Imports -> Import -> Either String ExternVal
resolveImport tys imports (Import mn n desc) = case M.lookup (mn, n) imports of
  Nothing -> Left ("unknown import " ++ show (mn, n))
  Just ev -> case (desc, ev) of
    (ImportFunc t, ExtFunc c)
      | Just ft <- tys V.!? fromIntegral t, ft == cType c -> Right ev
      | otherwise -> Left ("incompatible import type of " ++ show (mn, n))
    (ImportTable (TableType l rt), ExtTable ti)
      | rt == tiType ti && limitsMatch l (tiMax ti) -> Right ev
      | otherwise -> Left ("incompatible import type of " ++ show (mn, n))
    (ImportMem (MemType l), ExtMem mi)
      | limitsMatch l (miMax mi) -> Right ev
      | otherwise -> Left ("incompatible import type of " ++ show (mn, n))
    (ImportGlobal gt, ExtGlobal gi)
      | gt == giType gi -> Right ev
      | otherwise -> Left ("incompatible import type of " ++ show (mn, n))
    _ -> Left ("incompatible import kind of " ++ show (mn, n))
  where
    -- The size is checked when the import is used by the program that runs, so
    -- only the maximum is compared here.
    limitsMatch (Limits _ want) have = case want of
      Nothing -> True
      Just w -> maybe False (<= w) have

-- * Calling

-- | Call a function. The arguments must have the types of its parameters. The
-- fuel is what the call may burn.
invoke :: Store -> Callable -> [Value] -> Int -> IO (Either Trap [Value])
invoke st c args fuel
  | map valueType args /= ps = pure (Left (TrapInvalidCall "the arguments do not have the parameter types"))
  | otherwise = do
      writeIORef (stFuel st) fuel
      r <- try (callC 0 c (map toRaw args))
      pure (fmap (zipWith fromRaw rs) r)
  where
    FuncType ps rs = cType c

-- | Call an exported function.
invokeExport :: Store -> Instance -> Text -> [Value] -> Int -> IO (Either Trap [Value])
invokeExport st inst name args fuel = case M.lookup name (iExports inst) of
  Just (ExtFunc c) -> invoke st c args fuel
  _ -> pure (Left (TrapInvalidCall ("no exported function " ++ show name)))
