# tenpo-ecs-transform

Transform components for [`tenpo-ecs`](../tenpo-ecs).
The API follows aztecs-transform, but the implementation is original.

## Contents

- `Transform t s r`: translation, scale and rotation, relative to the parent.
- `Transform2D`: `Transform (V2 Int) (V2 Float) Float`. The rotation is in degrees.
- `transform2d`: the identity `Transform2D`.
- `GlobalTransform` and `Size`, with `GlobalTransform2D` and `Size2D`.
- `V2`, re-exported from `linear`.

## Global transforms

`globalTransform2D :: EntityID -> Access m Transform2D` walks up the `Parent` chain and places each transform inside its parent's with `composeTransform2D`.
An entity without a `Transform2D` counts as the identity.

`GlobalTransform` is only a component type; nothing keeps it up to date.
`globalTransform2D` computes the value on demand.

## Benchmarks

```console
cabal bench tenpo-ecs-transform
```

The numbers depend on the machine, so no results are kept in the repository. To compare a change, save the numbers before it and compare after it:

```console
cabal bench tenpo-ecs-transform --benchmark-options='--csv before.csv'
cabal bench tenpo-ecs-transform --benchmark-options='--baseline before.csv'
```
