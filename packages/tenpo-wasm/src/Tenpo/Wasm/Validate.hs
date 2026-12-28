-- | The validator: the type checking of a module, following the algorithm in
-- the appendix of the specification. The interpreter relies on its result, so
-- 'ValidModule' can only be made here.
module Tenpo.Wasm.Validate
  ( ValidModule,
    validModule,
    validateModule,
    blockSig,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when, zipWithM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, modify', put)
import Data.Bits (shiftL)
import Data.Foldable (toList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word32)
import Tenpo.Wasm.MemOp (MemAccess (maBytes, maType), loadAccess, storeAccess)
import Tenpo.Wasm.Numeric (NumSig (NumSig), numericOp)
import Tenpo.Wasm.Structure
  ( BlockType (BlockEmpty, BlockIndex, BlockValue),
    DataMode (DataActive, DataPassive),
    DataSegment (dsMode),
    ElemMode (ElemActive, ElemDeclarative, ElemPassive),
    ElemSegment (esInit, esMode, esType),
    Export (Export),
    ExportDesc (ExportFunc, ExportGlobal, ExportMem, ExportTable),
    Func (Func),
    FuncType (FuncType),
    Global (Global),
    GlobalType (GlobalType, gtMutable, gtType),
    HeapType (FuncHeap),
    Import (impDesc),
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
    MemArg (maAlign),
    MemType (MemType),
    Module
      ( modDataCount,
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
    RefType (RefType),
    TableType (ttElem, ttLimits),
    ValType (NumT, RefT),
  )

-- | A module that passed validation.
newtype ValidModule = ValidModule Module

-- | The module behind a 'ValidModule'.
validModule :: ValidModule -> Module
validModule (ValidModule m) = m

-- * The context

data Ctx = Ctx
  { cTypes :: Vector FuncType,
    cFuncs :: Vector FuncType,
    cTables :: Vector TableType,
    cMems :: Vector MemType,
    cGlobals :: Vector GlobalType,
    cElems :: Vector RefType,
    cDatas :: Maybe Word32,
    cLocals :: Vector ValType,
    cReturn :: [ValType],
    -- | The functions that a body may take a reference to.
    cRefs :: Set Word32
  }

data Kind = KBlock | KLoop | KIf | KElse | KFunc
  deriving (Eq)

data CtrlFrame = CtrlFrame
  { cfKind :: Kind,
    cfStart :: [ValType],
    cfEnd :: [ValType],
    cfHeight :: !Int,
    cfUnreachable :: !Bool
  }

-- | The operand stack has 'Nothing' for a value of unknown type, which only
-- exists after an instruction that does not return.
data VState = VState
  { vVals :: [Maybe ValType],
    vSize :: !Int,
    vCtrls :: [CtrlFrame]
  }

type V = StateT VState (Either String)

err :: String -> V a
err = lift . Left

at :: String -> Vector a -> Word32 -> V a
at what v i = case v V.!? fromIntegral i of
  Just x -> pure x
  Nothing -> err ("unknown " ++ what ++ " " ++ show i)

-- * The operand stack

push :: Maybe ValType -> V ()
push t = modify' (\s -> s {vVals = t : vVals s, vSize = vSize s + 1})

pushT :: ValType -> V ()
pushT = push . Just

pushes :: [ValType] -> V ()
pushes = mapM_ pushT

popAny :: V (Maybe ValType)
popAny = do
  s <- get
  case vCtrls s of
    [] -> err "no control frame"
    (f : _)
      | vSize s == cfHeight f ->
          if cfUnreachable f then pure Nothing else err "type mismatch: operand stack is empty"
      | otherwise -> case vVals s of
          (v : vs) -> put s {vVals = vs, vSize = vSize s - 1} >> pure v
          [] -> err "type mismatch: operand stack is empty"

pop :: ValType -> V ()
pop t = do
  mv <- popAny
  case mv of
    Just v | v /= t -> err ("type mismatch: expected " ++ show t ++ ", found " ++ show v)
    _ -> pure ()

pops :: [ValType] -> V ()
pops = mapM_ pop . reverse

pushCtrl :: Kind -> [ValType] -> [ValType] -> V ()
pushCtrl k ins outs = do
  s <- get
  put s {vCtrls = CtrlFrame k ins outs (vSize s) False : vCtrls s}
  pushes ins

popCtrl :: V CtrlFrame
popCtrl = do
  s0 <- get
  case vCtrls s0 of
    [] -> err "no control frame"
    (f : _) -> do
      pops (cfEnd f)
      s <- get
      when (vSize s /= cfHeight f) $ err "type mismatch: values left on the stack at the end of a block"
      put s {vCtrls = drop 1 (vCtrls s)}
      pure f

setUnreachable :: V ()
setUnreachable = do
  s <- get
  case vCtrls s of
    [] -> err "no control frame"
    (f : rest) ->
      put
        s
          { vVals = drop (vSize s - cfHeight f) (vVals s),
            vSize = cfHeight f,
            vCtrls = f {cfUnreachable = True} : rest
          }

labelTypes :: CtrlFrame -> [ValType]
labelTypes f = if cfKind f == KLoop then cfStart f else cfEnd f

label :: Word32 -> V CtrlFrame
label l = do
  s <- get
  case drop (fromIntegral l) (vCtrls s) of
    (f : _) -> pure f
    [] -> err ("unknown label " ++ show l)

-- * Instructions

-- | The parameters and the results of a block type.
blockSig :: Vector FuncType -> BlockType -> Either String ([ValType], [ValType])
blockSig _ BlockEmpty = Right ([], [])
blockSig _ (BlockValue t) = Right ([], [t])
blockSig tys (BlockIndex i) = case tys V.!? fromIntegral i of
  Just (FuncType ps rs) -> Right (ps, rs)
  Nothing -> Left ("unknown type " ++ show i)

instrs :: Ctx -> [Instr] -> V ()
instrs ctx = mapM_ (instr ctx)

structured :: Ctx -> Kind -> BlockType -> [Instr] -> V ()
structured ctx k bt body = do
  (ins, outs) <- lift (blockSig (cTypes ctx) bt)
  pops ins
  pushCtrl k ins outs
  instrs ctx body
  f <- popCtrl
  pushes (cfEnd f)

instr :: Ctx -> Instr -> V ()
instr ctx i = case i of
  Unreachable -> setUnreachable
  Nop -> pure ()
  Block bt body -> structured ctx KBlock bt body
  Loop bt body -> structured ctx KLoop bt body
  If bt thenB elseB -> do
    (ins, outs) <- lift (blockSig (cTypes ctx) bt)
    pop (NumT I32)
    pops ins
    pushCtrl KIf ins outs
    instrs ctx thenB
    _ <- popCtrl
    pushCtrl KElse ins outs
    instrs ctx elseB
    f <- popCtrl
    pushes (cfEnd f)
  Br l -> do
    f <- label l
    pops (labelTypes f)
    setUnreachable
  BrIf l -> do
    pop (NumT I32)
    ts <- labelTypes <$> label l
    pops ts
    pushes ts
  BrTable ls d -> do
    pop (NumT I32)
    df <- label d
    let arity = length (labelTypes df)
    forM_ ls $ \l -> do
      ts <- labelTypes <$> label l
      when (length ts /= arity) $ err "type mismatch: br_table targets differ in arity"
      pops ts
      pushes ts
    pops (labelTypes df)
    setUnreachable
  Return -> pops (cReturn ctx) >> setUnreachable
  Call f -> do
    FuncType ps rs <- at "function" (cFuncs ctx) f
    pops ps
    pushes rs
  CallIndirect ty tbl -> do
    checkFuncTable ctx tbl
    FuncType ps rs <- at "type" (cTypes ctx) ty
    pop (NumT I32)
    pops ps
    pushes rs
  ReturnCall f -> do
    FuncType ps rs <- at "function" (cFuncs ctx) f
    when (rs /= cReturn ctx) $ err "type mismatch: return_call results differ from the caller's"
    pops ps
    setUnreachable
  ReturnCallIndirect ty tbl -> do
    checkFuncTable ctx tbl
    FuncType ps rs <- at "type" (cTypes ctx) ty
    when (rs /= cReturn ctx) $ err "type mismatch: return_call_indirect results differ from the caller's"
    pop (NumT I32)
    pops ps
    setUnreachable
  Drop -> void popAny
  Select Nothing -> do
    pop (NumT I32)
    a <- popAny
    b <- popAny
    case (a, b) of
      (Just x, _) | isRef x -> err "type mismatch: untyped select of references"
      (_, Just y) | isRef y -> err "type mismatch: untyped select of references"
      (Just x, Just y) | x /= y -> err "type mismatch: select operands differ"
      _ -> push (a <|> b)
  Select (Just [t]) -> do
    pop (NumT I32)
    pop t
    pop t
    pushT t
  Select (Just _) -> err "invalid result arity"
  LocalGet n -> at "local" (cLocals ctx) n >>= pushT
  LocalSet n -> at "local" (cLocals ctx) n >>= pop
  LocalTee n -> do
    t <- at "local" (cLocals ctx) n
    pop t
    pushT t
  GlobalGet n -> do
    g <- at "global" (cGlobals ctx) n
    pushT (gtType g)
  GlobalSet n -> do
    g <- at "global" (cGlobals ctx) n
    unless (gtMutable g) $ err "global is immutable"
    pop (gtType g)
  TableGet n -> do
    t <- at "table" (cTables ctx) n
    pop (NumT I32)
    pushT (RefT (ttElem t))
  TableSet n -> do
    t <- at "table" (cTables ctx) n
    pop (RefT (ttElem t))
    pop (NumT I32)
  Load op ma -> do
    needMem ctx
    case loadAccess op of
      Nothing -> err "illegal load"
      Just acc -> do
        checkAlign (maBytes acc) (maAlign ma)
        pop (NumT I32)
        pushT (NumT (maType acc))
  Store op ma -> do
    needMem ctx
    case storeAccess op of
      Nothing -> err "illegal store"
      Just acc -> do
        checkAlign (maBytes acc) (maAlign ma)
        pop (NumT (maType acc))
        pop (NumT I32)
  MemorySize -> needMem ctx >> pushT (NumT I32)
  MemoryGrow -> needMem ctx >> pop (NumT I32) >> pushT (NumT I32)
  I32Const _ -> pushT (NumT I32)
  I64Const _ -> pushT (NumT I64)
  F32Const _ -> pushT (NumT F32)
  F64Const _ -> pushT (NumT F64)
  Numeric op -> case numericOp op of
    Nothing -> err "illegal numeric instruction"
    Just (NumSig ins out, _) -> pops (map NumT ins) >> pushT (NumT out)
  RefNull h -> pushT (RefT (RefType True h))
  RefIsNull -> do
    t <- popAny
    case t of
      Just (NumT _) -> err "type mismatch: ref.is_null of a number"
      _ -> pushT (NumT I32)
  RefFunc f -> do
    _ <- at "function" (cFuncs ctx) f
    unless (Set.member f (cRefs ctx)) $ err "undeclared function reference"
    pushT (RefT (RefType True FuncHeap))
  MemoryInit d -> do
    needMem ctx
    needData ctx d
    pops3
  DataDrop d -> needData ctx d
  MemoryCopy -> needMem ctx >> pops3
  MemoryFill -> needMem ctx >> pops3
  TableInit e t -> do
    et <- at "element segment" (cElems ctx) e
    tt <- at "table" (cTables ctx) t
    when (et /= ttElem tt) $ err "type mismatch: table.init element type"
    pops3
  ElemDrop e -> void (at "element segment" (cElems ctx) e)
  TableCopy d s -> do
    dt <- at "table" (cTables ctx) d
    st <- at "table" (cTables ctx) s
    when (ttElem dt /= ttElem st) $ err "type mismatch: table.copy element types"
    pops3
  TableGrow t -> do
    tt <- at "table" (cTables ctx) t
    pop (NumT I32)
    pop (RefT (ttElem tt))
    pushT (NumT I32)
  TableSize t -> do
    _ <- at "table" (cTables ctx) t
    pushT (NumT I32)
  TableFill t -> do
    tt <- at "table" (cTables ctx) t
    pop (NumT I32)
    pop (RefT (ttElem tt))
    pop (NumT I32)
  where
    pops3 = pops [NumT I32, NumT I32, NumT I32]

isRef :: ValType -> Bool
isRef (RefT _) = True
isRef (NumT _) = False

needMem :: Ctx -> V ()
needMem ctx = when (V.null (cMems ctx)) $ err "unknown memory 0"

needData :: Ctx -> Word32 -> V ()
needData ctx d = case cDatas ctx of
  Nothing -> err "data count section required"
  Just n -> when (d >= n) $ err ("unknown data segment " ++ show d)

checkAlign :: Int -> Word32 -> V ()
checkAlign bytes align =
  when ((1 :: Int) `shiftL` fromIntegral (min align 31) > bytes) $
    err "alignment must not be larger than natural"

checkFuncTable :: Ctx -> Word32 -> V ()
checkFuncTable ctx tbl = do
  t <- at "table" (cTables ctx) tbl
  when (ttElem t /= RefType True FuncHeap) $ err "type mismatch: call_indirect needs a table of funcref"

-- * Constant expressions

-- | Check that the instructions are constant and leave one value of the type.
-- Besides constants, the integer @add@, @sub@ and @mul@ of the extended
-- constant expressions proposal are allowed, and @global.get@ of an immutable
-- global.
constExpr :: Ctx -> ValType -> [Instr] -> Either String ()
constExpr ctx t body = do
  mapM_ allowed body
  evalStateT
    ( do
        pushCtrl KFunc [] [t]
        instrs ctx body
        _ <- popCtrl
        pure ()
    )
    (VState [] 0 [])
  where
    allowed i = case i of
      I32Const _ -> Right ()
      I64Const _ -> Right ()
      F32Const _ -> Right ()
      F64Const _ -> Right ()
      RefNull _ -> Right ()
      RefFunc _ -> Right ()
      Numeric op
        | op `elem` [0x6A, 0x6B, 0x6C, 0x7C, 0x7D, 0x7E] -> Right ()
      GlobalGet n -> case cGlobals ctx V.!? fromIntegral n of
        Just g
          | not (gtMutable g) -> Right ()
          | otherwise -> Left "constant expression required: mutable global"
        Nothing -> Left ("unknown global " ++ show n)
      _ -> Left "constant expression required"

-- * Modules

limitsOk :: Word32 -> String -> Limits -> Either String ()
limitsOk bound what (Limits mn mx) = do
  when (mn > fromIntegral bound) $ Left (what ++ " size must be at most " ++ show bound)
  case mx of
    Nothing -> pure ()
    Just m -> do
      when (m > fromIntegral bound) $ Left (what ++ " size must be at most " ++ show bound)
      when (mn > m) $ Left ("size minimum must not be greater than maximum of " ++ what)

validateModule :: Module -> Either String ValidModule
validateModule m = do
  let types = V.fromList (modTypes m)
      imports = modImports m
      importedFuncs = [t | ImportFunc t <- map impDesc imports]
      importedTables = [t | ImportTable t <- map impDesc imports]
      importedMems = [t | ImportMem t <- map impDesc imports]
      importedGlobals = [t | ImportGlobal t <- map impDesc imports]
      typeOf what i = maybe (Left ("unknown " ++ what ++ " " ++ show i)) Right (types V.!? fromIntegral i)
  importedFuncTypes <- mapM (typeOf "type") importedFuncs
  funcTypes <- mapM (\(Func t _ _) -> typeOf "type" t) (modFuncs m)
  let tables = V.fromList (importedTables ++ modTables m)
      mems = V.fromList (importedMems ++ modMems m)
      globalTypes = importedGlobals ++ [g | Global g _ <- modGlobals m]
      allFuncs = V.fromList (importedFuncTypes ++ funcTypes)
      elemTypes = V.fromList (map esType (modElems m))
      nImportedGlobals = length importedGlobals
      refs =
        Set.fromList $
          [f | Export _ (ExportFunc f) <- modExports m]
            ++ [f | e <- modElems m, ex <- esInit e, RefFunc f <- ex]
            ++ [f | Global _ ex <- modGlobals m, RefFunc f <- ex]
      ctx0 =
        Ctx
          { cTypes = types,
            cFuncs = allFuncs,
            cTables = tables,
            cMems = mems,
            cGlobals = V.fromList globalTypes,
            cElems = elemTypes,
            cDatas = modDataCount m,
            cLocals = V.empty,
            cReturn = [],
            cRefs = refs
          }
  -- Tables and memories.
  forM_ (toList tables) $ \t -> limitsOk maxBound "table" (ttLimits t)
  forM_ (toList mems) $ \(MemType l) -> limitsOk 65536 "memory" l
  when (V.length mems > 1) $ Left "multiple memories are not supported"
  -- Globals: a global initializer sees the globals that come before it.
  zipWithM_
    ( \n (Global (GlobalType _ t) ex) ->
        constExpr ctx0 {cGlobals = V.take (nImportedGlobals + n) (cGlobals ctx0)} t ex
    )
    [0 ..]
    (modGlobals m)
  -- Functions.
  forM_ (modFuncs m) $ \(Func tyIdx locals body) -> do
    FuncType ps rs <- typeOf "type" tyIdx
    let ctx = ctx0 {cLocals = V.fromList (ps ++ locals), cReturn = rs}
    evalStateT
      ( do
          pushCtrl KFunc [] rs
          instrs ctx body
          _ <- popCtrl
          pure ()
      )
      (VState [] 0 [])
  -- Elements and data.
  forM_ (modElems m) $ \e -> do
    forM_ (esInit e) (constExpr ctx0 (RefT (esType e)))
    case esMode e of
      ElemPassive -> pure ()
      ElemDeclarative -> pure ()
      ElemActive t off -> do
        tt <- maybe (Left ("unknown table " ++ show t)) Right (tables V.!? fromIntegral t)
        when (ttElem tt /= esType e) $ Left "type mismatch: element segment type"
        constExpr ctx0 (NumT I32) off
  forM_ (modDatas m) $ \d -> case dsMode d of
    DataPassive -> pure ()
    DataActive mi off -> do
      when (fromIntegral mi >= V.length mems) $ Left ("unknown memory " ++ show mi)
      constExpr ctx0 (NumT I32) off
  -- Start and exports.
  case modStart m of
    Nothing -> pure ()
    Just s -> do
      ft <- maybe (Left ("unknown function " ++ show s)) Right (allFuncs V.!? fromIntegral s)
      when (ft /= FuncType [] []) $ Left "start function must have type [] -> []"
  checkExports ctx0 (modExports m)
  pure (ValidModule m)

checkExports :: Ctx -> [Export] -> Either String ()
checkExports ctx = go Set.empty
  where
    go _ [] = Right ()
    go seen (Export n d : rest) = do
      when (Set.member n seen) $ Left ("duplicate export name " ++ show (n :: Text))
      case d of
        ExportFunc i -> inRange "function" (V.length (cFuncs ctx)) i
        ExportTable i -> inRange "table" (V.length (cTables ctx)) i
        ExportMem i -> inRange "memory" (V.length (cMems ctx)) i
        ExportGlobal i -> inRange "global" (V.length (cGlobals ctx)) i
      go (Set.insert n seen) rest
    inRange what n i =
      when (fromIntegral i >= n) $ Left ("unknown " ++ what ++ " " ++ show i)
