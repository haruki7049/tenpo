-- | The types and widths of the load and store instructions.
module Tenpo.Wasm.MemOp
  ( MemAccess (..),
    loadAccess,
    storeAccess,
  )
where

import Data.Word (Word8)
import Tenpo.Wasm.Structure (NumType (F32, F64, I32, I64))

-- | How an access reads or writes memory.
data MemAccess = MemAccess
  { -- | The type of the value on the stack.
    maType :: !NumType,
    -- | The number of bytes in memory.
    maBytes :: !Int,
    -- | Whether a load extends the value with its sign.
    maSigned :: !Bool
  }
  deriving (Eq, Show)

-- | The access of a load opcode, @0x28@ to @0x35@.
loadAccess :: Word8 -> Maybe MemAccess
loadAccess op = case op of
  0x28 -> Just (MemAccess I32 4 False)
  0x29 -> Just (MemAccess I64 8 False)
  0x2A -> Just (MemAccess F32 4 False)
  0x2B -> Just (MemAccess F64 8 False)
  0x2C -> Just (MemAccess I32 1 True)
  0x2D -> Just (MemAccess I32 1 False)
  0x2E -> Just (MemAccess I32 2 True)
  0x2F -> Just (MemAccess I32 2 False)
  0x30 -> Just (MemAccess I64 1 True)
  0x31 -> Just (MemAccess I64 1 False)
  0x32 -> Just (MemAccess I64 2 True)
  0x33 -> Just (MemAccess I64 2 False)
  0x34 -> Just (MemAccess I64 4 True)
  0x35 -> Just (MemAccess I64 4 False)
  _ -> Nothing

-- | The access of a store opcode, @0x36@ to @0x3E@.
storeAccess :: Word8 -> Maybe MemAccess
storeAccess op = case op of
  0x36 -> Just (MemAccess I32 4 False)
  0x37 -> Just (MemAccess I64 8 False)
  0x38 -> Just (MemAccess F32 4 False)
  0x39 -> Just (MemAccess F64 8 False)
  0x3A -> Just (MemAccess I32 1 False)
  0x3B -> Just (MemAccess I32 2 False)
  0x3C -> Just (MemAccess I64 1 False)
  0x3D -> Just (MemAccess I64 2 False)
  0x3E -> Just (MemAccess I64 4 False)
  _ -> Nothing
