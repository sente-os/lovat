# AGENTS.md

Lovat is in OCaml: an engine that plays Commandos: Behind Enemy Lines from the
original game's files. It is named after Lord Lovat, who led commandos ashore on
D-Day: the game's name is its owners', so the engine has one of its own, and
says the game's only to name what it plays.

## Commands

```sh
make setup    # once
make test
make lint
```

It is made for Haiku: build it, test it and look at it in the guest. `make
lint` runs wherever litany does. To play a mission from the source:

```sh
dune exec bin/lovat.exe -- <the game's folder> --mission 0
```

The folder holds `WARGAME.DIR` and `DATOS`. The free demo of 1998 has two
missions, 0 and 3, and shows their maps alone, with nobody on them.

## Layout

```
formats/  the original's files: its archive, pictures, maps, animations, scripts,
          letters and words
picture/  a map drawn from its tiles, who is on it, behind what hides them, and
          the panel round it, with its notebook
play/     a mission: who is in it, the ways they walk, where one can, and
          whom a guard sees; what soldiers do about it, and what the player's
          men can do; how it is won and lost
party/    a game together: what its computers tell each other, the host's say in
          it, and the lines between them
window/   SDL2, in C: a window that shows a picture, and its input
sound/    SDL2, in C: sounds, several at once
bin/      the program: game.ml is the mission, desk.ml the screen's pictures and
          words, screen.ml what the mouse and the keys do on it
docs/     rules.md: how the original behaves, in words
test/     tests, on files they make themselves
```

Its Haiku package is made in Games, as its other engines' are, from a release
here: its recipe and the page Games shows of it are in `sente-os/games`, in
`package/ports/lovat/`, and the SDL2 it is linked with is the one there. CI here
builds it on Linux alone.

## A release

1. Here: its entry in `CHANGES.md`, merged, then a release of that commit,
   tagged with the version alone, with the entry as its notes:
   `gh release create 0.2.0 --target main --title 0.2.0 --notes-file <entry>`.
2. In Games: the version and the archive's SHA-256 in
   `package/ports/lovat/`, its `build.sh`, `source` and `Lovat.rdef`, merged, then
   *Release a port* with `lovat`, which publishes it.

A change to the package alone, such as to SDL2, is the second step alone, with
the next `REVISION`.

## Rules

- Nothing of the game's is in the engine, its tests or its package: no file,
  picture, sound or text of it. A test makes the bytes it reads. Only the
  README's two pictures in `docs/`, which this engine drew, show the game, and
  its page in Games, as every game's does.
- The original's program is studied apart from this code: what is learnt is
  written in words, in `docs/rules.md`, and the engine is written from them.
  Neither its machine code nor a decompiler's output is copied or translated
  here.
- The copy studied is one we may have: the free demo of 1998, or a bought game.
- A number guessed, and not read from the game's files, says so where it
  stands, until it is checked against the original.
- The game's folder holds names in capitals, small letters and both, and Haiku
  tells them apart: a file in it is looked for whatever its letters' case.
- A project with no licence, as mourulez/commandos, is not a source of code.
