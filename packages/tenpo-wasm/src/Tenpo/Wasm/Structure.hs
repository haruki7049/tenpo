-- | The abstract syntax of a WebAssembly module, as the binary reader produces
-- it and the validator and the interpreter consume it.
--
-- Two choices keep later additions cheap. Addresses and sizes are 'Word64'
-- (a 32-bit module is checked down to 32 bits), and a reference type is a
-- nullable flag plus a heap type, of which only @func@ and @extern@ exist yet.
module Tenpo.Wasm.Structure
  ( -- * Types
    NumType (..),
    HeapType (..),
    RefType (..),
    ValType (..),
    funcRefType,
    externRefType,
    FuncType (..),
    Limits (..),
    TableType (..),
    MemType (..),
    GlobalType (..),
    BlockType (..),

    -- * Instructions
    MemArg (..),
    Instr (..),
    ConstExpr,

    -- * Modules
    ElemMode (..),
    ElemSegment (..),
    DataMode (..),
    DataSegment (..),
    ImportDesc (..),
    Import (..),
    ExportDesc (..),
    Export (..),
    Func (..),
    Global (..),
    Module (..),
    emptyModule,
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word16, Word32, Word64, Word8)

data NumType = I32 | I64 | F32 | F64
  deriving (Eq, Show, Enum, Bounded)

-- | What a reference points to. Only the two abstract heap types of the
-- reference types proposal exist; the garbage collection proposal would add
-- more here.
data HeapType = FuncHeap | ExternHeap
  deriving (Eq, Show)

data RefType = RefType
  { refNullable :: !Bool,
    refHeap :: !HeapType
  }
  deriving (Eq, Show)

data ValType = NumT !NumType | RefT !RefType
  deriving (Eq, Show)

-- | @funcref@, a nullable reference to a function.
funcRefType :: RefType
funcRefType = RefType True FuncHeap

-- | @externref@, a nullable reference to a host object.
externRefType :: RefType
externRefType = RefType True ExternHeap

data FuncType = FuncType
  { ftParams :: [ValType],
    ftResults :: [ValType]
  }
  deriving (Eq, Show)

-- | The size limits of a memory (in pages) or of a table (in elements).
data Limits = Limits
  { limMin :: !Word64,
    limMax :: !(Maybe Word64)
  }
  deriving (Eq, Show)

data TableType = TableType
  { ttLimits :: !Limits,
    ttElem :: !RefType
  }
  deriving (Eq, Show)

newtype MemType = MemType {memLimits :: Limits}
  deriving (Eq, Show)

data GlobalType = GlobalType
  { gtMutable :: !Bool,
    gtType :: !ValType
  }
  deriving (Eq, Show)

-- | The type of a block: no value, one value, or a function type by index
-- (the multi-value proposal).
data BlockType = BlockEmpty | BlockValue !ValType | BlockIndex !Word32
  deriving (Eq, Show)

-- | The immediate of a load or a store: the alignment as an exponent, and the
-- offset.
data MemArg = MemArg
  { maAlign :: !Word32,
    maOffset :: !Word64
  }
  deriving (Eq, Show)

-- | An instruction. Plain numeric instructions are 'Numeric' with their
-- opcode; the saturating conversions of the @0xFC@ prefix are @0x100 + n@.
data Instr
  = Unreachable
  | Nop
  | Block BlockType [Instr]
  | Loop BlockType [Instr]
  | If BlockType [Instr] [Instr]
  | Br !Word32
  | BrIf !Word32
  | BrTable [Word32] !Word32
  | Return
  | Call !Word32
  | -- | The type index and the table index.
    CallIndirect !Word32 !Word32
  | ReturnCall !Word32
  | ReturnCallIndirect !Word32 !Word32
  | Drop
  | -- | Without types it is the untyped select; with them, the typed one.
    Select (Maybe [ValType])
  | LocalGet !Word32
  | LocalSet !Word32
  | LocalTee !Word32
  | GlobalGet !Word32
  | GlobalSet !Word32
  | TableGet !Word32
  | TableSet !Word32
  | -- | The opcode (0x28 to 0x35) and the immediate.
    Load !Word8 MemArg
  | -- | The opcode (0x36 to 0x3E) and the immediate.
    Store !Word8 MemArg
  | MemorySize
  | MemoryGrow
  | I32Const !Word32
  | I64Const !Word64
  | -- | The bits, so that the payload of a NaN is kept.
    F32Const !Word32
  | F64Const !Word64
  | Numeric !Word16
  | RefNull !HeapType
  | RefIsNull
  | RefFunc !Word32
  | -- | The data segment index.
    MemoryInit !Word32
  | DataDrop !Word32
  | MemoryCopy
  | MemoryFill
  | -- | The element segment index and the table index.
    TableInit !Word32 !Word32
  | ElemDrop !Word32
  | -- | The destination table and the source table.
    TableCopy !Word32 !Word32
  | TableGrow !Word32
  | TableSize !Word32
  | TableFill !Word32
  deriving (Eq, Show)

-- | A constant expression: the instructions that are allowed where a value
-- is needed before the module runs.
type ConstExpr = [Instr]

data ElemMode
  = ElemPassive
  | -- | The table index and the offset.
    ElemActive !Word32 ConstExpr
  | ElemDeclarative
  deriving (Eq, Show)

data ElemSegment = ElemSegment
  { esType :: !RefType,
    esInit :: [ConstExpr],
    esMode :: ElemMode
  }
  deriving (Eq, Show)

data DataMode
  = DataPassive
  | -- | The memory index and the offset.
    DataActive !Word32 ConstExpr
  deriving (Eq, Show)

data DataSegment = DataSegment
  { dsBytes :: !ByteString,
    dsMode :: DataMode
  }
  deriving (Eq, Show)

data ImportDesc
  = ImportFunc !Word32
  | ImportTable !TableType
  | ImportMem !MemType
  | ImportGlobal !GlobalType
  deriving (Eq, Show)

data Import = Import
  { impModule :: !Text,
    impName :: !Text,
    impDesc :: !ImportDesc
  }
  deriving (Eq, Show)

data ExportDesc
  = ExportFunc !Word32
  | ExportTable !Word32
  | ExportMem !Word32
  | ExportGlobal !Word32
  deriving (Eq, Show)

data Export = Export
  { expName :: !Text,
    expDesc :: !ExportDesc
  }
  deriving (Eq, Show)

-- | A function defined in the module: its type index, the types of its
-- locals (after the parameters), and its body.
data Func = Func
  { funcType :: !Word32,
    funcLocals :: [ValType],
    funcBody :: [Instr]
  }
  deriving (Eq, Show)

data Global = Global
  { globalType :: !GlobalType,
    globalInit :: ConstExpr
  }
  deriving (Eq, Show)

data Module = Module
  { modTypes :: [FuncType],
    modImports :: [Import],
    modFuncs :: [Func],
    modTables :: [TableType],
    modMems :: [MemType],
    modGlobals :: [Global],
    modExports :: [Export],
    modStart :: Maybe Word32,
    modElems :: [ElemSegment],
    modDatas :: [DataSegment],
    -- | The value of the data count section, if there is one.
    modDataCount :: Maybe Word32
  }
  deriving (Eq, Show)

-- | A module with nothing in it.
emptyModule :: Module
emptyModule = Module [] [] [] [] [] [] [] Nothing [] [] Nothing
