{-# OPTIONS_GHC -Wno-missing-import-lists #-}

-- | A sandboxed WebAssembly interpreter. Read a module with 'decodeModule',
-- check it with 'validateModule', run it with 'instantiate' and
-- 'invokeExport'. See "Tenpo.Wasm.Interpreter" for the limits that a program
-- runs under.
module Tenpo.Wasm
  ( module Tenpo.Wasm.Binary,
    module Tenpo.Wasm.Interpreter,
    module Tenpo.Wasm.Structure,
    module Tenpo.Wasm.Trap,
    module Tenpo.Wasm.Validate,
  )
where

import Tenpo.Wasm.Binary
import Tenpo.Wasm.Interpreter
import Tenpo.Wasm.Structure
import Tenpo.Wasm.Trap
import Tenpo.Wasm.Validate
