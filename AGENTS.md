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
lint` runs wherever litany does.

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
page/     what Games shows of it before it is installed: its details and pictures
package/  its Haiku package's recipe, which sente-os/packages builds, and that of
          the SDL2 it is linked with, the same as Games'
docs/     rules.md: how the original behaves, in words
test/     tests, on files they make themselves
```

## Rules

- Nothing of the game's is in the engine, its tests or its package: no file,
  picture, sound or text of it. A test makes the bytes it reads. Only `page/`
  shows the game, with its cover and pictures of it being played, as the page
  of every game in Games does, and the README's two pictures in `docs/`, which
  this engine drew.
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
