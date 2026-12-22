# Lovat

**A Commandos: Behind Enemy Lines engine for [Haiku](https://www.haiku-os.org).**

Lovat plays the files of your own copy of the game, and has nothing of the
game's in it.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/lovat/ci.yml?branch=main&label=ci)](https://github.com/sente-os/lovat/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/lovat?label=release)](https://github.com/sente-os/lovat/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="docs/snow.jpg" width="820" alt="A guard's view, in green, by a house and a truck in the snow"></p>

<p align="center"><img src="docs/desert.jpg" width="820" alt="Soldiers on guard among the walls of a fort in the desert"></p>

## Features

- **The whole game**: its twenty missions, its training, its briefings and films.
- **Its menus**: options, saved games, passwords and users.
- **Playing together**: up to six in one mission, each on a computer of their own.
- **More of the map**: a larger window shows more, not larger dots.

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install lovat
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install lovat
```

Lovat is played from [Games](https://github.com/sente-os/games), where it is
listed as Commandos: Behind Enemy Lines. Games asks once for the folder that has
the game's files. How to play it, alone or together, and how far it is, are
in [docs/playing.md](docs/playing.md).

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

Commandos: Behind Enemy Lines was made by Pyro Studios and published by Eidos
Interactive. Lovat is no work of theirs or of its present owners', who have no
part in it.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
