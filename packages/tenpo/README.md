# tenpo

A 2D rhythm game, written in Haskell on top of [`tenpo-ecs`](../tenpo-ecs).
This is a prototype.

## Play

```console
nix develop
cabal run tenpo
```

- Keys: `D`, `F`, `J` and `K`, one per lane. `Escape` quits.
- The notes fall onto the white judgement line. Each key press plays a hit sound and is judged against the closest note of its lane.
- Judgements are printed to the console: Perfect within 40 ms, Great within 80 ms, Good within 120 ms. A note that passes the window is a Miss.
- The game ends when the song ends.

## How it works

- The playback position of the song (OpenAL `secOffset`) is the game clock. Notes are placed from it, and judged against it.
- The song and the hit sound are embedded in the executable with `file-embed` (`assets/bgm.wav`, `assets/hit.wav`) and decoded by ALUT. The executable does not read `assets/` at run time.
- `src/Chart.hs` holds the chart and the judgement logic. It is pure: it has no IO and no engine types.
- `src/Audio.hs` wraps OpenAL. `app/Main.hs` is the game loop.

## Requirements

OpenAL and freealut are in the Nix dev shell.
An audio device and an OpenGL-capable display are needed to play.

## Limits

- The chart is written in `Chart.hs`; there is no chart file format yet.
- The song is a generated test tone.
- There is no score, combo or on-screen text.
