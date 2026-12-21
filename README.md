# Lovat

**A Commandos: Behind Enemy Lines engine for [Haiku](https://www.haiku-os.org).**

Lovat plays the files of your own copy of the game, and has nothing of the
game's in it.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/lovat/ci.yml?branch=main&label=ci)](https://github.com/sente-os/lovat/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/lovat?label=release)](https://github.com/sente-os/lovat/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="docs/snow.jpg" width="820" alt="Two commandos on a roof in the snow, with soldiers walking below"></p>

<p align="center"><img src="docs/desert.jpg" width="820" alt="Five commandos behind a rock in the desert, by a guarded gate and an oil derrick"></p>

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
the game's files.

## How far it is

Every mission is there and can be finished, but only the first two have been
won with their guards awake, and it has been played little by hand. What is not
as in the original, or not known, is in [docs/rules.md](docs/rules.md).

## Playing

The first mission is won when the radio station has blown up and all three of
your men are alive. A shot sets off a barrel of fuel, and the Green Beret can
carry one.

A mission begins with the Colonel's notes. F1 opens the game's own help, which
names every key.

| To | Do this |
|---|---|
| look around | the arrow keys, or the mouse at an edge; or click the notebook at the side, then a place on it |
| see more of the map | make the window larger |
| see it from nearer or further | hold + or -, and * for its own size, on the number pad or not; Control makes it slower, Shift faster |
| read the notes again | click the notebook's folded corner, or Ctrl+B |
| keep the game as it stands | Ctrl+S; or Save game in the menu, to give it a name |
| go back to it | Ctrl+L, or Q once a mission is lost; or Load game in the menu |
| go on from a password | New game ▸ Password; each mission won gives one for the next |
| play as somebody else, with settings and kept games of their own | Options ▸ User profile name, between missions |
| choose a man | click him or his face, or press his number, and the view goes to him if he is out of sight: 1 the Green Beret, 3 the Marine, 5 the Driver; 0 chooses nobody |
| choose several | Control-click their faces, or drag round them with the right button |
| walk somewhere | click there; double-click to run |
| lie down, and crawl | C, or the man lying on the bar |
| stand up | S, or the man standing there |
| see what a guard sees | click the eye, then him; or Shift-click him, and again to stop |
| learn who sees a place | Shift-click the ground there: the first whose eye passes over the mark is shown |
| look at several places at once | F3 to F7 for two to six views, and again for another way to lay them out; F2 for one. Click a view to play in it |
| follow somebody | click the camera, then him; or Alt-click him. Click the small camera at the lower left to stop |
| learn what something is called | click the question mark, then point at it |
| take something in hand | click it in the knapsack, or press its key |
| use it | click who or what it is for; double-click to run there |
| put it away, put down what he carries, come out of hiding | click with the right button |
| climb a wall, with the Green Beret | click its side, where the pointer turns into an ice axe; or click on top of it |
| hide in a house | click its door; then click outside to come out. One who was seen going in is followed |
| get into the dinghy or the truck | click it; the Marine rows and the Driver drives, faster after a double click |
| fold the dinghy, and put it out | `H`, then click it; from shallow water, click it in the knapsack |
| get out of it, or of a house | click his photograph by the knapsack |
| move the knapsack to the other side | Tab |
| pause | P |
| begin again, once it is over | Enter |

| Key | What it takes | Key | What it takes |
|---|---|---|---|
| X | the knife | K | the first-aid kit |
| G | the pistol | F | the spade, to hide in snow |
| M | the submachine gun | D | the diving gear |
| J | the harpoon | Q | the decoy, to put it down |
| H | the hand, for bodies, barrels and the decoy | I | the decoy's switch |

Where a guard's view is bright he sees you even lying down; where it is faint,
only standing. It turns red while he watches someone.

## Playing together

Everybody opens New game ▸ Multiplayer game, and writes a name there. One
chooses Host a game, and tells the others the address it shows; they write it
under the name, and choose Connect to game server.

The host chooses the mission. Then each clicks the men they want to lead, until
somebody leads every one of them, and the host goes on. Nobody can give orders
to another's man. During the mission Escape opens the same list, where a man is
left or taken; P holds the mission for all, and Ctrl+S and Ctrl+L keep it and
take it up again, for the host alone. Where somebody leaves, it waits until the
others have taken the men they led.

All have to have the same version of this program. The host's computer is found
at TCP port 21998, which its firewall has to let through, if it has one.

## From the source

```sh
dune exec bin/lovat.exe -- <the game's folder> --mission 0
```

The folder is the one the game is installed in, which holds `WARGAME.DIR` and
`DATOS`. The free demo of 1998 has two missions, 0 and 3, and shows their maps
alone, with nobody on them.

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

Commandos: Behind Enemy Lines was made by Pyro Studios and published by Eidos
Interactive. Lovat is no work of theirs or of its present owners', who have no
part in it.
