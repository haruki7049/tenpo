# tenpo-ecs-gl

2D rendering with fixed-function OpenGL for [`tenpo-ecs`](../tenpo-ecs).
The API follows aztecs-gl, but the implementation is original.

## Example

Spawn an entity with a shape, a `Material` and, optionally, a `Transform2D`. Then call `render` once per frame inside `runAccessGLFW` from [`tenpo-ecs-glfw`](../tenpo-ecs-glfw).

```haskell
import Tenpo.ECS (bundle, runAccess_, spawn)
import Tenpo.ECS.GL.D2 (Rectangle (Rectangle), Transform2D, V2 (V2), color, render, transform2d, transformTranslation)
import Tenpo.ECS.GLFW (Window (Window), runAccessGLFW, withGLFW)

main :: IO ()
main = withGLFW . runAccess_ $ do
  _ <- spawn (bundle (Window "tenpo" 800 600 (pure 0)))
  _ <-
    spawn $
      bundle (Rectangle 80 16)
        <> bundle (color 1 0 0 1)
        <> bundle (transform2d {transformTranslation = V2 400 100} :: Transform2D)
  runAccessGLFW (render >> pure False)
```

## Contents

- Shapes: `Rectangle`, `Circle`, `Triangle`. Rectangles and circles are centered on the origin of their transform.
- `Material`: a solid RGBA color, built with `color`.
- `render`: clears the window and draws every entity that has a shape and a `Material`.
  It does nothing without a window, and it does not swap buffers; `runAccessGLFW` does.

## Coordinates

The origin is the bottom left corner of the window and y points up.
One unit is one pixel of the window size.
Transforms are composed along the `Parent` chain, and the rotation is in degrees.

## Not implemented

Meshes, images, sprites and sprite sheets, and text.
Shapes are drawn grouped by type, so the draw order between types is fixed: rectangles, then circles, then triangles.
