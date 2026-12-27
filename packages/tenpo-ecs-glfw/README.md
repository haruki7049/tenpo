# tenpo-ecs-glfw

A GLFW window, keyboard and cursor for [`tenpo-ecs`](../tenpo-ecs).
The API follows aztecs-glfw, but the implementation is original.

## Example

```haskell
import Tenpo.ECS (bundle, runAccess_, spawn)
import Tenpo.ECS.GLFW (Key (Key'Escape), Window (Window), keyJustPressed, runAccessGLFW)
import Tenpo.ECS qualified as ECS

main :: IO ()
main = runAccess_ $ do
  window <- spawn (bundle (Window "tenpo" 800 600))
  runAccessGLFW $ do
    keys <- ECS.lookup window
    pure (maybe False (keyJustPressed Key'Escape) keys)
```

## How it works

- Spawning an entity with a `Window` creates the GLFW window. The same entity then gets a `RawWindow`, `Keys` and `Cursor`.
- `runAccessGLFW` runs a frame loop: poll events, update `Keys` and `Cursor`, run your action, swap buffers.
  The loop ends when the action returns `True` or the window is asked to close.
- Input is updated before your action runs, so the action sees the key presses of the same frame.
- `Keys` has `keyPressed`, `keyJustPressed` and `keyJustUnpressed`. `Key` is re-exported from GLFW-b.
- `injectKey` hands a key event to the window as if GLFW had reported it (from the key callback onwards), for tests and measurements. It is safe to call from any thread.

## Limits

- Only one window is supported. Its OpenGL context stays current.
- The swap interval is set to 1, so the loop is paced by the vertical blank.
- Key presses are stamped with `windowClock` inside the key callback (`keyPressTime`); the frame that reads them is later than the stamp. How precise the stamp is depends on the clock you pass.
