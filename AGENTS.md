# AGENTS.md

Guidance for AI coding agents working in this repository.

## Overview

tenpo is a Godot 4.5 game whose game logic is written in Haskell. The Haskell code is built as a native shared library
(a GDExtension) with [gdext-hs](https://github.com/haruki7049/gdext-hs), and Godot loads it through
`godot/tenpo.gdextension`.

## Layout

- `haskell/` — the Cabal package `tenpo` (GHC 9.12, `GHC2024`, `-Wall`).
  - `src/` — the `tenpo` library (`Game`, `Game.Font`, `Game.Internal`). Pure functions live in `Game.Internal` and
    `Game.Font`; engine-facing actions live in `Game`.
  - `test/` — the hspec test suite `tenpo-test`, which covers the pure functions.
  - `plugin/Extension.hs` — the entry point of the `tenpo-plugin` foreign library.
- `godot/` — the Godot project (scenes, `project.godot`, export presets). The built plugin is installed into
  `godot/bin/linux` or `godot/bin/macos`, which are git-ignored.
- `scripts/bundle-macos.sh` — copies the plugin and the dylibs it needs into `godot/bin/macos` and signs them.
- `flake.nix` — dev shell, formatters (treefmt) and checks. `Justfile` — task runner.

## Environment

Use the Nix dev shell (`nix develop`, or direnv through `.envrc`). It provides GHC, Cabal, Godot, `just`, `hlint`, and
the formatters. Supported systems: `x86_64-linux`, `aarch64-linux`, `aarch64-darwin`.

## Commands

Run these through `just`:

- `just build` — `cabal build tenpo`, then install the plugin into `godot/bin/<os>`.
- `just run` — build and run the game.
- `just editor` — build and open the Godot editor.
- `just import` — import the Godot project; required once after a fresh checkout.
- `just test` — run the test suite (`cabal test tenpo-test`).
- `just clean` — remove the installed plugin libraries.
- `just watch` — `ghcid` on the multi-repl of the plugin and the library.

Verification (also run by CI on Ubuntu and macOS): `nix flake check --print-build-logs`.

## Conventions

- Format with treefmt (`nix fmt`): ormolu and cabal-fmt for Haskell, nixfmt for Nix, shfmt and shellcheck for shell,
  actionlint for GitHub Actions, mdformat for Markdown. `.editorconfig` applies: LF, UTF-8, two-space indentation, final
  newline.
- Keep the code free of `-Wall` warnings.
- Keep decisions about what to show in pure functions, and keep the actions that read or write state and call the engine
  separate from them, as `haskell/src/Game.hs` does. Add tests for new pure functions under `haskell/test/`.
- Put new Haskell modules under `haskell/src/` and list them in `exposed-modules` of `haskell/tenpo.cabal`.
- Keep macOS and Linux behavior in sync; platform-specific steps are marked in the `Justfile` (`[linux]`, `[macos]`).
