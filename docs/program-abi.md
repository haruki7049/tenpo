# The interface between the game and a chart program

Status: **draft, version 1. Nothing implements it yet.** It is step 2 of the plan in #37. The game body that loads and runs a program is step 3.

A chart is a program: a compiled WebAssembly module that draws the display of one chart, takes the input, and decides the score. It runs in `tenpo-wasm`, so it can use only what this document lists. Points that were not agreed with the maintainer are marked **(draft)**.

## Who does what

The game body:

- plays the song and keeps its clock;
- receives input and stamps it with the clock;
- loads the images and sounds of the chart package;
- draws what the program asks for and plays the sounds it asks for;
- shows the result after the song.

The program:

- draws every frame, including the score and the combo during play;
- judges each input and keeps the score;
- returns the score when the song ends.

## Conventions

- Time is a song time in seconds, an `f64`. Whether it can be negative before the song starts is not decided.
- Coordinates are in a virtual space of 1280 by 720 units. The origin is the top left, `x` grows to the right and `y` grows downwards. The body maps it to the window and leaves bars where the ratios differ. The program never sees the window size.
- Coordinates, sizes, `rotation`, `alpha`, `volume` and `size` are `f32` **(draft)**. `rotation` is in radians **(draft)**, `alpha` and `volume` run from 0 to 1 **(draft)**.
- A colour is an `i32` that holds `0xRRGGBBAA` **(draft)**.
- A handle is an `i32`. Images and sounds have separate handles.
- A string is passed as a position and a length in bytes in the memory of the program, which the module must export as `memory` **(draft)**. The bytes are UTF-8. The body checks the range and traps the program if it is outside.
- Imports come from the module name `tenpo`.

## What the program exports

| Export | Signature | When the body calls it |
| --- | --- | --- |
| `abi_version` | `() -> i32` | Once, after the module is loaded. It must return 1; otherwise the play does not start. |
| `init` | `() -> ()` | Once, before the song starts. The program asks for its images and sounds here. |
| `on_button` | `(button: i32, pressed: i32, time: f64) -> ()` | For each input. `time` is the song time that the body stamped on it. `pressed` is 1 for a press and 0 for a release **(draft: whether releases are delivered is not decided)**. |
| `frame` | `(time: f64) -> ()` | Once per drawn frame. The program draws here. |
| `result` | `() -> i64` | Once, when the song ends. It returns the score, and the body shows it. |

In one frame the body first calls `on_button` for every input that arrived since the last frame, in the order of their times, and then calls `frame`. A judgement can therefore use the stamped time of the input and not the time of the frame.

## What the program imports

All of them are in the module `tenpo`.

Resources, allowed in `init` only (elsewhere the program traps). `name` is a relative path of a file in the chart package. The layout of the package is step 3. A name that does not exist stops the play **(draft)**.

| Import | Signature |
| --- | --- |
| `image` | `(name_ptr: i32, name_len: i32) -> i32` |
| `sound` | `(name_ptr: i32, name_len: i32) -> i32` |

Drawing, allowed in `frame` only (elsewhere the program traps **(draft)**). It is immediate: the body clears the frame, and the program draws what it wants shown, every frame. Later calls are drawn on top of earlier ones.

| Import | Signature |
| --- | --- |
| `draw_image` | `(image: i32, x: f32, y: f32, w: f32, h: f32, rotation: f32, alpha: f32) -> ()` |
| `draw_rect` | `(x: f32, y: f32, w: f32, h: f32, rgba: i32) -> ()` |
| `draw_text` | `(ptr: i32, len: i32, x: f32, y: f32, size: f32, rgba: i32) -> ()` |

`draw_text` uses the text drawing of the body, so its limits apply: ASCII by default, no kerning, no newline, no HiDPI handling.

Sound:

| Import | Signature |
| --- | --- |
| `play_sound` | `(sound: i32, volume: f32) -> ()` |

The song is played by the body only. The program cannot start, stop or move it.

## Failures

If the program traps, runs out of fuel, or passes a range or a handle that is not valid, the body stops the play, shows the reason, and keeps running. The program never stops the game.

The body sets a fuel for every call into the program (`init`, `on_button`, `frame`, `result`). Its amount is not decided. In the benchmark of `tenpo-wasm`, 100000 steps of a loop took about 12 ms, which is a guide to the order of magnitude and not a figure for a real program.

## Changing this interface

- **Compatible** (the version stays 1): a new import, a new drawing or sound function, a new optional export that the body calls only if it exists, more buttons.
- **Breaking** (the version goes up): a change to the signature of an existing import or export, and a change of meaning that the types do not show, such as the size of the virtual space or the unit of time. A signature mismatch is refused when the module is instantiated. A change of meaning is not noticed by anything, so it counts as breaking.
- The body may support several versions at once. Every version it keeps is code it has to keep.

## Not covered here

- The chart package: the file layout, the size limit, the hash check. (Step 3.)
- The mapping of keys and controllers to button numbers, and how many buttons a chart may use. The default is `F` for button 0 and `J` for button 1.
- The screen flow around the play, and what the result screen shows besides the score.
- Anything that has been run: no program was written against this draft, no real GL call was made through it, and no module from a real compiler was tried in `tenpo-wasm`.
