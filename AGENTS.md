# AGENTS.md

Commandos is in OCaml: an engine that plays Commandos: Behind Enemy Lines from
the original game's files. Its name is a stand-in.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system with SDL2.

## Layout

```
formats/  the original's files: its archive, its pictures, its maps
picture/  a map drawn from its tiles
window/   SDL2, in C: a window that shows part of a picture, and its input
bin/      the program
test/     tests, on files they make themselves
```

## Rules

- Nothing of the game's is in this repository: no file, picture, sound or
  text of it, in a test either. A test makes the bytes it reads.
- The original's program is studied apart from this code: what is learnt is
  written in words, and the engine is written from the words. Neither its
  machine code nor a decompiler's output is copied or translated here.
- The copy studied is one we may have: the free demo of 1998, or a bought game.
- A project with no licence, as mourulez/commandos, is not a source of code.
