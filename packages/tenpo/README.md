# tenpo

A 2D rhythm game, written in Haskell on top of [`tenpo-ecs`](../tenpo-ecs).
This is a prototype.

## Play

```console
nix develop
cabal run tenpo
```

- `cabal run tenpo` and `cabal run tenpo -- play` play the chart that is embedded in the executable. `cabal run tenpo -- play CHART.json` plays a chart file (see below).
- Keys: `F` and `J`, one per lane. `Escape` quits.
- The notes fall onto the white judgement line. Each key press plays a hit sound and is judged against the closest note of its lane.
- Judgements are printed to the console: Perfect within 40 ms, Great within 80 ms, Good within 120 ms. A note that passes the window is a Miss.
- The score, the combo and the last judgement are drawn on the screen. A Perfect is worth 300 points, a Great 200, a Good 100 and a Miss nothing. A Perfect or a Great continues the combo; a Good or a Miss ends it. The last judgement fades out in half a second.
- The game ends when the song ends.

## Chart files

A chart is a JSON file. Notes are placed on beats; the game turns them into seconds of song time when it reads the file.

```json
{
  "title": "Prototype",
  "bpm": 120,
  "offset": 1.5,
  "lanes": 2,
  "notes": [
    { "beat": 0, "lane": 0 },
    { "beat": 1, "lane": 1 }
  ]
}
```

- `title`, `bpm`, `offset`, `lanes` and `notes` are required. `song` is optional.
- `offset` is the song time of beat 0, in seconds (it may be negative). A note is at `offset + beat * 60 / bpm` seconds.
- `bpm` is above 0. `lanes` is at least 1, and `lane` is in `0` to `lanes - 1`. `beat` is 0 or more and may have a fraction. The notes need not be in order: they are sorted by time.
- A note gives its position as `beat`. A `time` field is not read; like any other field that is not listed, it is ignored.
- `song` is the audio file of the chart: a path relative to the directory of the chart file, for example `"song": "song.wav"`. It must stay inside that directory: an empty path, an absolute path and a path that climbs out with `..` are refused (only the names are checked; a link inside the directory may still point out of it). Without `song`, the embedded song is played. If the file cannot be read, the game says so and exits before it starts. The audio is decoded by ALUT (WAV with PCM or u-law samples, and AU, as far as freealut 1.1.0 reads them); the game does not check the file beyond that.
- JSON has no comments. Fields that are not listed above are ignored, so a `"comment"` field can carry a note.
- A chart that is not valid is refused before the game starts, with a message that says what is wrong and, for a note, which one (`notes[1]: ...`).

The embedded chart is `assets/charts/chart.json`. `songs/sample/` is a sample of a song directory, a chart next to its audio file (a copy of the generated test tone): `cabal run tenpo -- play songs/sample/chart.json`.

## Calibrate the input

```console
cabal run tenpo -- calibrate
```

A click track plays. Press any lane key along with each click, then read the report:

- Press time minus click time: mean and standard deviation, in milliseconds. A positive value is late.
  The standard deviation is the jitter; the mean is the latency of the whole chain, including the player.
- Frame interval of the loop, and the step size of the audio clock (the playback position).

The click times are listed in `src/Calibrate.hs`, and `assets/audio/metronome.wav` is generated to match them.
Escape ends the run early.

### Automatic measurement

The manual numbers include the player's own timing noise. To measure the code from the key callback on, run

```console
cabal run tenpo -- calibrate --auto
```

No user is needed. Key events for `d` are handed to the window with `injectKey` (from `tenpo-ecs-glfw`) 40 times at known times. They take the same path as real events, from the key callback onwards. The report compares the recorded times with the sending times:

- Input latency: when a frame saw the press, minus when the event was injected.
- Audio clock error: the playback position minus a line fitted through all readings.
- What the game sees: the recorded song position minus the fitted position of the key press.

The operating system and the compositor are not part of this path, so their delay is not measured. It works on every platform GLFW supports and needs no focus or extra tool.

## How it works

- The game clock is the song clock of `src/Clock.hs`: a monotonic clock anchored to the audio start, with its offset to the OpenAL playback position (`secOffset`) averaged over many readings. The raw position moves in steps of about 5.33 ms; the song clock does not. Notes are placed from it, and judged against it.
- The font (`assets/fonts/MPLUS2-Regular.ttf`, SIL OFL 1.1) and its license (`assets/fonts/OFL.txt`) are embedded too (`src/Assets.hs`); `tenpo license` prints the license. The game draws the fixed text `tenpo` with it at the top left.
- The default song and the hit sound are embedded in the executable with `file-embed` (`assets/audio/bgm.wav`, `assets/audio/hit.wav`) and decoded by ALUT. The executable does not read `assets/` at run time. A chart file can name another song, which is read from disk when the chart is played.
- `src/Chart.hs` holds the notes and the judgement logic, `src/ChartFile.hs` reads a chart file into notes, and `src/Stats.hs` holds the statistics of the calibration. They are pure: no IO and no engine types.
- `src/Audio.hs` wraps OpenAL. `app/Main.hs` is the game loop.

## Requirements

OpenAL and freealut are in the Nix dev shell.
An audio device and an OpenGL-capable display are needed to play.

## Limits

- A chart with more than two lanes is refused, because the game has two lane keys.
- The notes are not checked against the length of the song: a note after the end of the audio is never played.
- The song is a generated test tone.
- There is no score or combo, and the only on-screen text is a fixed `tenpo`.

## About the numbers of `calibrate --auto`

Since the song clock is built from the monotonic clock, "Audio clock error" and "What the game sees" are small by construction (below 0.2 ms). They no longer say how close the song clock is to what is actually audible: the offset to the audio is an average of the raw readings, so it carries their mean lag, and the audio device latency is not part of it. "Song clock minus raw audio position" and "Raw audio position step" show how the song clock relates to the raw readings.
