# tenpo-ecs-glfw

A GLFW window, keyboard and cursor for [`tenpo-ecs`](../tenpo-ecs).
The API follows aztecs-glfw, but the implementation is original.

## Example

```haskell
import Tenpo.ECS (bundle, runAccess_, spawn)
import Tenpo.ECS.GLFW (Key (Key'Escape), Window (Window), keyJustPressed, runAccessGLFW, withGLFW)
import Tenpo.ECS qualified as ECS

main :: IO ()
main = withGLFW . runAccess_ $ do
  window <- spawn (bundle (Window "tenpo" 800 600 (pure 0)))
  runAccessGLFW $ do
    keys <- ECS.lookup window
    pure (maybe False (keyJustPressed Key'Escape) keys)
```

The program has to be linked with `-threaded`.

## How it works

GLFW wants windows and events on the main thread, and a buffer swap that waits for the vertical blank would keep that thread from polling events. So the work is split in two threads:

- `withGLFW` takes the main thread. It creates and destroys windows on request, and polls events: it wakes at least every millisecond, and at once when an event arrives. The key callback runs there.
- The action given to `withGLFW` runs on a second, bound thread. The ECS world and the drawing live there. The OpenGL context is current on that thread, and the buffer swap waits for the vertical blank there.

Then:

- Spawning an entity with a `Window` creates the GLFW window (on the main thread, on request). The same entity then gets a `RawWindow`, `Keys` and `Cursor`.
- `runAccessGLFW` runs a frame loop on the second thread: update `Keys` and `Cursor`, run your action, swap buffers. The loop ends when the action returns `True` or the window is asked to close.
- Vertical sync is always on. It is not configurable yet.
- The action sees the key presses collected up to the start of its frame. `keyPressTime` gives the time at which the key callback ran.
- `Keys` has `keyPressed`, `keyJustPressed`, `keyJustUnpressed` and `keyPressTime`. `Key` is re-exported from GLFW-b.
- `injectKey` hands a key event to the window as if GLFW had reported it (from the key callback onwards), for tests and measurements. It is safe to call from any thread.
- `updateInput` is what `runAccessGLFW` runs for each window at the start of a frame: it folds the events the callbacks collected into `Keys` and `Cursor`. It is exported so that tests can drive it with `injectKey` and no window.
- The cursor position and the framebuffer size are kept up to date by callbacks on the main thread, and read from `RawWindow` (`rawWindowCursor`, `rawWindowFramebufferSize`). Do not call GLFW functions that need the main thread on `rawWindowHandle` from the second thread.

## Limits

- Only one window is supported.
- Creating a window needs `withGLFW`; without it, spawning a `Window` fails.
- Key presses are stamped with `windowClock` inside the key callback. It runs on the main thread (and on the thread that calls `injectKey`), so it must be cheap and safe to call from any thread. How precise the stamp is depends on the clock you pass.

## Benchmarks

```console
cabal bench tenpo-ecs-glfw
```

The numbers depend on the machine, so no results are kept in the repository. To compare a change, save the numbers before it and compare after it:

```console
cabal bench tenpo-ecs-glfw --benchmark-options='--csv before.csv'
cabal bench tenpo-ecs-glfw --benchmark-options='--baseline before.csv'
```
