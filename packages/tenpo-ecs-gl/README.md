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
- `render`: clears the window and draws every entity that has a shape or a `Text`, and a `Material`.
  It does nothing without a window, and it does not swap buffers; `runAccessGLFW` does.

## Text

Text is drawn with a TrueType or OpenType font (CFF outlines work too), rasterized with FreeType at a fixed pixel height into one texture.

```haskell
import Data.ByteString qualified as B
import Tenpo.ECS.GL.D2 (Text (Text), color, loadFont, printableAscii)

-- After the Window has been spawned:
bytes <- liftIO (B.readFile "MyFont.ttf")
font <- liftIO (loadFont bytes 32 printableAscii)
_ <- spawn (bundle (Text font "Hello") <> bundle (color 1 1 1 1) <> bundle (transform2d {transformTranslation = V2 10 20} :: Transform2D))
```

- `loadFont bytes pixelHeight characters` creates the glyph texture, so it must run on the thread whose OpenGL context is current: the one that runs the ECS, after the `Window` has been spawned. A character that is not in `characters` or not in the font is drawn as the font's missing glyph.
- The origin of a `Text` is the left end of its baseline and y points up, so descenders go below the origin. The size is the pixel height given to `loadFont`; scale the `Transform2D` for other sizes (the glyphs are then stretched, not re-rasterized).
- Control characters (such as a newline) have no glyph and take no room; there is no line wrapping and no kerning yet.
- The parts that need no window are tested: `Tenpo.ECS.GL.Text.layoutText`, the atlas packing in `Tenpo.ECS.GL.Font.Atlas`, `composeAtlas`, and `rasterizeFont` (the FreeType half of `loadFont`, which needs no OpenGL context; it is tested in the `tenpo` package with the embedded font). Look and feel need a window to check.

## Coordinates

The origin is the bottom left corner of the window and y points up.
One unit is one pixel of the window size.
Transforms are composed along the `Parent` chain, and the rotation is in degrees.

## Not implemented

Meshes, images, and sprites and sprite sheets.
Entities are drawn grouped by type, so the draw order between types is fixed: rectangles, then circles, then triangles, then texts.

## Benchmarks

```console
cabal bench tenpo-ecs-gl
```

The numbers depend on the machine, so no results are kept in the repository. To compare a change, save the numbers before it and compare after it:

```console
cabal bench tenpo-ecs-gl --benchmark-options='--csv before.csv'
cabal bench tenpo-ecs-gl --benchmark-options='--baseline before.csv'
```
