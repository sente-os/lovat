# Lovat

**A Commandos engine for [Haiku](https://www.haiku-os.org).**

Lovat is here to play the original Commandos on Haiku, in full and as you
remember it. The whole campaign of Behind Enemy Lines is there. Beyond the Call
of Duty, which ran on the same engine, cannot be played yet. You need the game's
files from your own copy, which [GOG](https://www.gog.com/game/commandos_ammo_pack)
still sells.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/lovat/ci.yml?branch=main&label=ci)](https://github.com/sente-os/lovat/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/lovat?label=release)](https://github.com/sente-os/lovat/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="docs/snow.jpg" width="820" alt="A guard's view, in green, by a house and a truck in the snow"></p>

<p align="center"><img src="docs/desert.jpg" width="820" alt="Soldiers on guard among the walls of a fort in the desert"></p>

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

You start it from [Games](https://github.com/sente-os/games), where it is listed
as Commandos: Behind Enemy Lines, so install that as well. Games asks once for
the game's files: the folder it is installed in, or the installer from GOG. The
keys, how to play together and how far Lovat is are in
[docs/playing.md](docs/playing.md).

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

Commandos: Behind Enemy Lines was made by Pyro Studios and published by Eidos
Interactive. Lovat is no work of theirs or of its present owners', who have no
part in it.

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
