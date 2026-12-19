# Commandos

Plays Commandos: Behind Enemy Lines, from the files of your own copy. It is
begun: the first mission can be played and won, and the others open but have
rules of their own that are not there yet. There are no menus and no saved
games.

The first mission is won when the radio station has blown up and all three of
your men are alive. A shot sets off a barrel of fuel, and the Green Beret can
carry one.

| To | Do this |
|---|---|
| look around | the arrow keys, or the mouse at an edge |
| choose a man | click him or his face, or press its number from the left; 0 chooses nobody |
| choose several | drag round them with the right button |
| walk somewhere | click there; double-click to run |
| lie down, and crawl | C |
| stand up | S |
| see what a guard sees | Shift-click him, and again to stop |
| take something in hand | click it at the right, or press its key |
| use it | click who or what it is for; double-click to run there |
| put it away, put down what he carries, come out of hiding | click with the right button |
| climb a wall, with the Green Beret | click on top of it |
| get into the dinghy | click it; the Marine rows |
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

```sh
dune exec bin/commandos.exe -- <the game's folder> --mission 0
```

The folder is the one the game is installed in, which holds `WARGAME.DIR` and
`DATOS`. The free demo of 1998 has two missions, 0 and 3, and shows their maps
alone, with nobody on them.
