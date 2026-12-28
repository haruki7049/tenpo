# tenpo-ecs

A small Entity-Component-System (ECS) for the tenpo game.

The API and the package split follow [aztecs](https://github.com/aztecs-hs/aztecs), but the implementation is original.
The rendering, input and transform parts live in sibling packages: `tenpo-ecs-gl`, `tenpo-ecs-glfw` and `tenpo-ecs-transform`.

## Example

```haskell
import Tenpo.ECS (Component, bundle, queryMap, runAccess_, runQuery, spawn, system)

newtype Position = Position Int

instance (Monad m) => Component m Position

main :: IO ()
main = runAccess_ $ do
  _ <- spawn (bundle (Position 0))
  _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 1))))
  pure ()
```

## Modules

| Module | Contents |
| ------------------------- | ---------------------------------------------------------------------------------- |
| `Tenpo.ECS` | Re-exports `Tenpo.ECS.Core` and `Tenpo.ECS.Hierarchy` |
| `Tenpo.ECS.Core` | Re-exports the modules below |
| `Tenpo.ECS.Entity` | `EntityID` |
| `Tenpo.ECS.Component` | The `Component` class with its hooks, and the primitive operations on components |
| `Tenpo.ECS.Bundle` | `BundleT`, `bundle` |
| `Tenpo.ECS.Query` | `Query`, `query`, `queryMap`, `queryMapWith_`, `with`, `without`, `entity` and so on |
| `Tenpo.ECS.System` | `System`, `runQuery`, `readQuery`, and their filtered and single-entity variants |
| `Tenpo.ECS.Access` | `Access`, `spawn`, `insert`, `lookup`, `remove`, `despawn`, `system` |
| `Tenpo.ECS.Hierarchy` | `Parent` and `Children`; inserting a `Parent` keeps `Children` up to date |
| `Tenpo.ECS.World.Internal` | The `World` and the `Access` monad |

## Component hooks

`Component` has three hooks, `componentOnInsert`, `componentOnChange` and `componentOnRemove`.
They run in `Access` after the world has been updated.
`Tenpo.ECS.Hierarchy` and the window handling in `tenpo-ecs-glfw` are built on them.

## Differences from aztecs

- Components are stored per type in an `IntMap` of `Dynamic` values, not in archetypes.
- Events, observers, dynamic queries, the `queryMapAccum` family and parallel system execution are not implemented.
- `entity` is a plain function, not a method of a query class.

## Development

```console
nix develop
cabal test tenpo-ecs
```

## Benchmarks

```console
cabal bench tenpo-ecs
```

The numbers depend on the machine, so no results are kept in the repository. To compare a change, save the numbers before it and compare after it:

```console
cabal bench tenpo-ecs --benchmark-options='--csv before.csv'
cabal bench tenpo-ecs --benchmark-options='--baseline before.csv'
```
