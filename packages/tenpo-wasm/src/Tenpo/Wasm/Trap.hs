-- | The traps of a WebAssembly program, and the exception that carries them.
module Tenpo.Wasm.Trap
  ( Trap (..),
  )
where

import Control.Exception (Exception)

-- | Why a program stopped. 'TrapOutOfFuel' and 'TrapCallStackExhausted' are
-- limits that this implementation sets, the others are the traps of the
-- specification.
data Trap
  = TrapUnreachable
  | TrapIntegerDivideByZero
  | TrapIntegerOverflow
  | TrapInvalidConversion
  | TrapOutOfBoundsMemory
  | TrapOutOfBoundsTable
  | TrapUndefinedElement
  | TrapUninitializedElement
  | TrapIndirectCallTypeMismatch
  | TrapCallStackExhausted
  | -- | The fuel of the call ran out.
    TrapOutOfFuel
  | -- | A host function failed.
    TrapHost String
  deriving (Eq, Show)

instance Exception Trap
