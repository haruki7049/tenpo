# tenpo-wasm

A sandboxed WebAssembly interpreter, for charts that are programs.

The API and the module layout are modeled on the [wasm](https://hackage.haskell.org/package/wasm) package, but the implementation is original.
It is not connected to the `tenpo` game yet.

A program can reach only what the host puts in its imports, and it runs under three limits that the host chooses:

- **Fuel.** Every executed instruction burns one unit. When the fuel is gone, the call stops with `TrapOutOfFuel`. The fuel is set for each call, so a program that loops forever cannot stop the game.
- **Size.** A memory above `cfgMaxMemoryPages` is refused when the module is instantiated, before anything is allocated, and `memory.grow` stops at the same cap. Tables have `cfgMaxTableSize`.
- **Depth.** Calls may nest `cfgMaxCallDepth` deep. A tail call does not nest.

## Example

```haskell
import Tenpo.Wasm

main :: IO ()
main = do
  store <- newStore defaultConfig
  let Right valid = decodeModule bytes >>= validateModule
  Right inst <- instantiate store mempty valid 1000000
  invokeExport store inst "f" [I32Val 1, I32Val 2] 1000000 >>= print
```

## Modules

| Module | Contents |
| ------------------------ | ------------------------------------------------------------------------------------ |
| `Tenpo.Wasm` | Re-exports the modules below |
| `Tenpo.Wasm.Structure` | The syntax of a module |
| `Tenpo.Wasm.Binary` | `decodeModule`: the binary reader |
| `Tenpo.Wasm.Validate` | `validateModule`, and `ValidModule`, which only the validator can make |
| `Tenpo.Wasm.Interpreter` | `Store`, `instantiate`, `invokeExport`, host functions, memories and globals |
| `Tenpo.Wasm.Trap` | `Trap` |
| `Tenpo.Wasm.Numeric` | The numeric instructions (internal) |
| `Tenpo.Wasm.MemOp` | The loads and stores (internal) |

## Features

Core 1.0 and these proposals:

- mutable globals, sign extension, non-trapping float-to-int conversions, multi-value, bulk memory, reference types (`funcref`, `externref`, several tables), extended constant expressions and tail calls.

Left out, so far:

- SIMD, exception handling and multiple memories. They can be added alone.
- Garbage collection and typed references, so a language that compiles to the GC proposal does not run. Rust, C, C++, Zig and other languages that bring their own memory management do.
- 64-bit addresses and threads.

Two choices keep later additions cheap. Addresses and sizes are `Word64` inside, and a 32-bit module is checked down to 32 bits. A reference type is a nullable flag and a heap type, and the only heap types are `func` and `extern` for now.

The specification's own test suite has not been run against it. The tests in this package build small modules and check them. Once, by a script that is not kept, every numeric instruction (`0x45` to `0xC4` and the saturating conversions) was run on edge values and compared with wasmtime 51.0.1: all results agreed, and all 226 operand sets that trap here trap there too. Control flow, memory, tables and the validator have no such comparison.

## Notes

- The memory is read with the byte order of the host, which must be little-endian.
- An `externref` is an opaque `Word64` handle that the host defines; `maxBound` is reserved for null.
- The default limits are 64 MiB of memory, a million table elements and 1000 nested calls. They are provisional and have no measured basis.
- There is no text format parser and no builder. The tests make their modules with a small emitter of the binary format.

## Development

```console
nix develop
cabal test tenpo-wasm
```

## Benchmarks

```console
cabal bench tenpo-wasm
```

Fuel is not free. With the counting of fuel switched off by hand, the sum loop of 100000 steps took 9.3 ms instead of 12.0 ms, `fib 20` 3.7 ms instead of 4.3 ms and the memory loop 143 us instead of 178 us (one machine, one run each, so about 13 to 25 percent).

They are built in CI but not run. Add `--benchmark-options='+RTS -s -RTS'` to see the garbage collector's pauses.
