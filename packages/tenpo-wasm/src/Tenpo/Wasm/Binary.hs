-- | The binary reader: bytes of a @.wasm@ file to a 'Module'. It checks the
-- structure of the file (sections, sizes, encodings), not the types; that is
-- the job of "Tenpo.Wasm.Validate".
module Tenpo.Wasm.Binary
  ( decodeModule,
    maxLocals,
  )
where

import Control.Monad (replicateM, unless, when)
import Data.Binary.Get
  ( Get,
    getByteString,
    getWord32le,
    getWord64le,
    getWord8,
    isEmpty,
    isolate,
    lookAhead,
    runGetOrFail,
  )
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word32, Word64, Word8)
import Tenpo.Wasm.Structure
  ( BlockType (BlockEmpty, BlockIndex, BlockValue),
    DataMode (DataActive, DataPassive),
    DataSegment (DataSegment),
    ElemMode (ElemActive, ElemDeclarative, ElemPassive),
    ElemSegment (ElemSegment),
    Export (Export),
    ExportDesc (ExportFunc, ExportGlobal, ExportMem, ExportTable),
    Func (Func),
    FuncType (FuncType),
    Global (Global),
    GlobalType (GlobalType),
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
        LocalGet,
        LocalSet,
        LocalTee,
        Load,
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
    MemArg (MemArg),
    MemType (MemType),
    Module
      ( Module,
        modDataCount,
        modDatas,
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
    RefType (refHeap),
    TableType (TableType),
    ValType (NumT, RefT),
    externRefType,
    funcRefType,
  )

-- | The most locals (parameters not counted) that a function may declare. The
-- specification allows 2^32 - 1; a module that declares more is refused so
-- that it cannot make the reader allocate without bound.
maxLocals :: Int
maxLocals = 50000

-- | Read a module from its bytes.
decodeModule :: ByteString -> Either String Module
decodeModule bytes = case runGetOrFail getModule (LBS.fromStrict bytes) of
  Left (_, off, msg) -> Left ("offset " ++ show off ++ ": " ++ msg)
  Right (rest, off, m)
    | LBS.null rest -> Right m
    | otherwise -> Left ("offset " ++ show off ++ ": unexpected data after the last section")

-- * Numbers

-- | A LEB128 integer of at most @bits@ bits. The encoding may be longer than
-- needed, but not longer than the width allows, and the value must fit.
getLEB :: Bool -> Int -> Get Integer
getLEB signed bits = go 0 0 (0 :: Int)
  where
    maxBytes = (bits + 6) `div` 7
    go acc shift n = do
      b <- getWord8
      let n' = n + 1
          acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift) :: Integer
      if b .&. 0x80 /= 0
        then do
          when (n' >= maxBytes) $ fail "integer representation too long"
          go acc' (shift + 7) n'
        else do
          let value
                | signed && b .&. 0x40 /= 0 = acc' - (1 `shiftL` (shift + 7))
                | otherwise = acc'
              (lo, hi)
                | signed = (negate (1 `shiftL` (bits - 1)), (1 `shiftL` (bits - 1)) - 1)
                | otherwise = (0, (1 `shiftL` bits) - 1)
          when (value < lo || value > hi) $ fail "integer too large"
          pure value

getU32 :: Get Word32
getU32 = fromInteger <$> getLEB False 32

getS32 :: Get Word32
getS32 = fromInteger <$> getLEB True 32

getS64 :: Get Word64
getS64 = fromInteger <$> getLEB True 64

-- | A count that is also an index into something that is read after it, so it
-- is taken as an 'Int'.
getCount :: Get Int
getCount = fromIntegral <$> getU32

getVec :: Get a -> Get [a]
getVec g = do
  n <- getCount
  replicateM n g

getName :: Get Text
getName = do
  n <- getCount
  bs <- getByteString n
  case decodeUtf8' bs of
    Left _ -> fail "malformed UTF-8 encoding"
    Right t -> pure t

-- * Types

getValType :: Get ValType
getValType = do
  b <- getWord8
  maybe (fail ("unknown value type " ++ show b)) pure (valTypeOf b)

valTypeOf :: Word8 -> Maybe ValType
valTypeOf b = case b of
  0x7F -> Just (NumT I32)
  0x7E -> Just (NumT I64)
  0x7D -> Just (NumT F32)
  0x7C -> Just (NumT F64)
  0x70 -> Just (RefT funcRefType)
  0x6F -> Just (RefT externRefType)
  _ -> Nothing

getRefType :: Get RefType
getRefType = do
  t <- getValType
  case t of
    RefT r -> pure r
    NumT _ -> fail "malformed reference type"

getFuncType :: Get FuncType
getFuncType = do
  tag <- getWord8
  unless (tag == 0x60) $ fail "malformed function type"
  FuncType <$> getVec getValType <*> getVec getValType

getLimits :: Get Limits
getLimits = do
  flag <- getWord8
  case flag of
    0 -> (\mn -> Limits mn Nothing) . fromIntegral <$> getU32
    1 -> do
      mn <- getU32
      mx <- getU32
      pure (Limits (fromIntegral mn) (Just (fromIntegral mx)))
    _ -> fail ("unsupported limits flag " ++ show flag)

getTableType :: Get TableType
getTableType = do
  r <- getRefType
  l <- getLimits
  pure (TableType l r)

getGlobalType :: Get GlobalType
getGlobalType = do
  t <- getValType
  m <- getWord8
  case m of
    0 -> pure (GlobalType False t)
    1 -> pure (GlobalType True t)
    _ -> fail "malformed mutability"

getBlockType :: Get BlockType
getBlockType = do
  b <- lookAhead getWord8
  if b == 0x40
    then getWord8 >> pure BlockEmpty
    else case valTypeOf b of
      Just t -> getWord8 >> pure (BlockValue t)
      Nothing -> do
        i <- getLEB True 33
        when (i < 0) $ fail "malformed block type"
        pure (BlockIndex (fromInteger i))

-- * Instructions

-- | The instructions of a block up to its @end@ (or its @else@, which the flag
-- reports).
getBody :: Get ([Instr], Bool)
getBody = go []
  where
    go acc = do
      op <- getWord8
      case op of
        0x0B -> pure (reverse acc, False)
        0x05 -> pure (reverse acc, True)
        _ -> do
          i <- getInstr op
          go (i : acc)

-- | Instructions that end with @end@.
getExpr :: Get [Instr]
getExpr = do
  (is, isElse) <- getBody
  when isElse $ fail "else without if"
  pure is

getMemArg :: Get MemArg
getMemArg = do
  align <- getU32
  when (align >= 64) $ fail "malformed memop flags"
  when (align >= 32) $ fail "multiple memories are not supported"
  off <- getU32
  pure (MemArg align (fromIntegral off))

getZeroByte :: String -> Get ()
getZeroByte what = do
  b <- getWord8
  unless (b == 0) $ fail ("zero byte expected after " ++ what)

getInstr :: Word8 -> Get Instr
getInstr op = case op of
  0x00 -> pure Unreachable
  0x01 -> pure Nop
  0x02 -> Block <$> getBlockType <*> getExpr
  0x03 -> Loop <$> getBlockType <*> getExpr
  0x04 -> do
    bt <- getBlockType
    (thenBody, hasElse) <- getBody
    elseBody <- if hasElse then getExpr else pure []
    pure (If bt thenBody elseBody)
  0x0C -> Br <$> getU32
  0x0D -> BrIf <$> getU32
  0x0E -> BrTable <$> getVec getU32 <*> getU32
  0x0F -> pure Return
  0x10 -> Call <$> getU32
  0x11 -> do
    ty <- getU32
    tbl <- getU32
    pure (CallIndirect ty tbl)
  0x12 -> ReturnCall <$> getU32
  0x13 -> do
    ty <- getU32
    tbl <- getU32
    pure (ReturnCallIndirect ty tbl)
  0x1A -> pure Drop
  0x1B -> pure (Select Nothing)
  0x1C -> Select . Just <$> getVec getValType
  0x20 -> LocalGet <$> getU32
  0x21 -> LocalSet <$> getU32
  0x22 -> LocalTee <$> getU32
  0x23 -> GlobalGet <$> getU32
  0x24 -> GlobalSet <$> getU32
  0x25 -> TableGet <$> getU32
  0x26 -> TableSet <$> getU32
  _
    | op >= 0x28 && op <= 0x35 -> Load op <$> getMemArg
    | op >= 0x36 && op <= 0x3E -> Store op <$> getMemArg
  0x3F -> getZeroByte "memory.size" >> pure MemorySize
  0x40 -> getZeroByte "memory.grow" >> pure MemoryGrow
  0x41 -> I32Const <$> getS32
  0x42 -> I64Const <$> getS64
  0x43 -> F32Const <$> getWord32le
  0x44 -> F64Const <$> getWord64le
  0xD0 -> do
    t <- getRefType
    pure (RefNull (refHeap t))
  0xD1 -> pure RefIsNull
  0xD2 -> RefFunc <$> getU32
  0xFC -> getU32 >>= getPrefixed
  _
    | op >= 0x45 && op <= 0xC4 -> pure (Numeric (fromIntegral op))
    | otherwise -> fail ("illegal opcode 0x" ++ showHex8 op)

-- | The instructions behind the @0xFC@ prefix.
getPrefixed :: Word32 -> Get Instr
getPrefixed n = case n of
  _
    | n <= 7 -> pure (Numeric (0x100 + fromIntegral n))
  8 -> do
    d <- getU32
    getZeroByte "memory.init"
    pure (MemoryInit d)
  9 -> DataDrop <$> getU32
  10 -> do
    getZeroByte "memory.copy"
    getZeroByte "memory.copy"
    pure MemoryCopy
  11 -> getZeroByte "memory.fill" >> pure MemoryFill
  12 -> do
    e <- getU32
    t <- getU32
    pure (TableInit e t)
  13 -> ElemDrop <$> getU32
  14 -> do
    d <- getU32
    s <- getU32
    pure (TableCopy d s)
  15 -> TableGrow <$> getU32
  16 -> TableSize <$> getU32
  17 -> TableFill <$> getU32
  _ -> fail ("illegal opcode 0xFC " ++ show n)

showHex8 :: Word8 -> String
showHex8 b = [digit (b `div` 16), digit (b `mod` 16)]
  where
    digit d = "0123456789abcdef" !! fromIntegral d

-- * Sections

data Sections = Sections
  { secTypes :: [FuncType],
    secImports :: [Import],
    secFuncs :: [Word32],
    secTables :: [TableType],
    secMems :: [MemType],
    secGlobals :: [Global],
    secExports :: [Export],
    secStart :: Maybe Word32,
    secElems :: [ElemSegment],
    secDataCount :: Maybe Word32,
    secCodes :: Maybe [([ValType], [Instr])],
    secDatas :: [DataSegment]
  }

emptySections :: Sections
emptySections = Sections [] [] [] [] [] [] [] Nothing [] Nothing Nothing []

getModule :: Get Module
getModule = do
  magic <- getByteString 4
  unless (magic == LBS.toStrict (LBS.pack [0x00, 0x61, 0x73, 0x6D])) $ fail "magic header not detected"
  version <- getByteString 4
  unless (version == LBS.toStrict (LBS.pack [0x01, 0x00, 0x00, 0x00])) $ fail "unknown binary version"
  secs <- getSections 0 emptySections
  codes <- pure (fromMaybe [] (secCodes secs))
  when (length (secFuncs secs) /= length codes) $
    fail "function and code section have inconsistent lengths"
  case (secDataCount secs, secDatas secs) of
    (Just n, ds) -> when (fromIntegral n /= length ds) $ fail "data count and data section have inconsistent lengths"
    (Nothing, _) -> pure ()
  let funcs = zipWith (\t (ls, body) -> Func t ls body) (secFuncs secs) codes
  pure
    Module
      { modTypes = secTypes secs,
        modImports = secImports secs,
        modFuncs = funcs,
        modTables = secTables secs,
        modMems = secMems secs,
        modGlobals = secGlobals secs,
        modExports = secExports secs,
        modStart = secStart secs,
        modElems = secElems secs,
        modDatas = secDatas secs,
        modDataCount = secDataCount secs
      }

-- | The position of a section in the order in which sections must appear
-- (the data count section sits between the element and the code section).
sectionRank :: Word8 -> Int
sectionRank i = case i of
  12 -> 10
  10 -> 11
  11 -> 12
  _ -> fromIntegral i

getSections :: Int -> Sections -> Get Sections
getSections lastRank secs = do
  done <- isEmpty
  if done
    then pure secs
    else do
      sid <- getWord8
      size <- getCount
      if sid == 0
        then do
          isolate size (getName >> skipRest)
          getSections lastRank secs
        else do
          when (sid > 12) $ fail "malformed section id"
          let rank = sectionRank sid
          when (rank <= lastRank) $ fail "unexpected content after last section or sections out of order"
          secs' <- isolate size (getSection sid secs)
          getSections rank secs'
  where
    skipRest = do
      empty <- isEmpty
      unless empty (getWord8 >> skipRest)

getSection :: Word8 -> Sections -> Get Sections
getSection sid secs = case sid of
  1 -> (\v -> secs {secTypes = v}) <$> getVec getFuncType
  2 -> (\v -> secs {secImports = v}) <$> getVec getImport
  3 -> (\v -> secs {secFuncs = v}) <$> getVec getU32
  4 -> (\v -> secs {secTables = v}) <$> getVec getTableType
  5 -> (\v -> secs {secMems = v}) <$> getVec (MemType <$> getLimits)
  6 -> (\v -> secs {secGlobals = v}) <$> getVec (Global <$> getGlobalType <*> getExpr)
  7 -> (\v -> secs {secExports = v}) <$> getVec getExport
  8 -> (\v -> secs {secStart = Just v}) <$> getU32
  9 -> (\v -> secs {secElems = v}) <$> getVec getElem
  10 -> (\v -> secs {secCodes = Just v}) <$> getVec getCode
  11 -> (\v -> secs {secDatas = v}) <$> getVec getData
  12 -> (\v -> secs {secDataCount = Just v}) <$> getU32
  _ -> fail "malformed section id"

getImport :: Get Import
getImport = do
  m <- getName
  n <- getName
  k <- getWord8
  d <- case k of
    0 -> ImportFunc <$> getU32
    1 -> ImportTable <$> getTableType
    2 -> ImportMem . MemType <$> getLimits
    3 -> ImportGlobal <$> getGlobalType
    _ -> fail "malformed import kind"
  pure (Import m n d)

getExport :: Get Export
getExport = do
  n <- getName
  k <- getWord8
  i <- getU32
  d <- case k of
    0 -> pure (ExportFunc i)
    1 -> pure (ExportTable i)
    2 -> pure (ExportMem i)
    3 -> pure (ExportGlobal i)
    _ -> fail "malformed export kind"
  pure (Export n d)

getElem :: Get ElemSegment
getElem = do
  flag <- getU32
  case flag of
    0 -> do
      off <- getExpr
      fs <- getVec getU32
      pure (ElemSegment funcRefType (map funcExpr fs) (ElemActive 0 off))
    1 -> do
      getElemKind
      fs <- getVec getU32
      pure (ElemSegment funcRefType (map funcExpr fs) ElemPassive)
    2 -> do
      t <- getU32
      off <- getExpr
      getElemKind
      fs <- getVec getU32
      pure (ElemSegment funcRefType (map funcExpr fs) (ElemActive t off))
    3 -> do
      getElemKind
      fs <- getVec getU32
      pure (ElemSegment funcRefType (map funcExpr fs) ElemDeclarative)
    4 -> do
      off <- getExpr
      es <- getVec getExpr
      pure (ElemSegment funcRefType es (ElemActive 0 off))
    5 -> do
      rt <- getRefType
      es <- getVec getExpr
      pure (ElemSegment rt es ElemPassive)
    6 -> do
      t <- getU32
      off <- getExpr
      rt <- getRefType
      es <- getVec getExpr
      pure (ElemSegment rt es (ElemActive t off))
    7 -> do
      rt <- getRefType
      es <- getVec getExpr
      pure (ElemSegment rt es ElemDeclarative)
    _ -> fail "malformed elements segment kind"
  where
    funcExpr f = [RefFunc f]
    getElemKind = do
      k <- getWord8
      unless (k == 0) $ fail "malformed element kind"

getData :: Get DataSegment
getData = do
  flag <- getU32
  case flag of
    0 -> do
      off <- getExpr
      bs <- getBytes
      pure (DataSegment bs (DataActive 0 off))
    1 -> do
      bs <- getBytes
      pure (DataSegment bs DataPassive)
    2 -> do
      m <- getU32
      off <- getExpr
      bs <- getBytes
      pure (DataSegment bs (DataActive m off))
    _ -> fail "malformed data segment kind"
  where
    getBytes = getCount >>= getByteString

-- | The locals and the body of a function.
getCode :: Get ([ValType], [Instr])
getCode = do
  size <- getCount
  isolate size $ do
    groups <- getVec ((,) <$> getU32 <*> getValType)
    let total = sum (map (fromIntegral . fst) groups) :: Integer
    when (total > fromIntegral maxLocals) $ fail "too many locals"
    let locals = concatMap (\(n, t) -> replicate (fromIntegral n) t) groups
    body <- getExpr
    pure (locals, body)

