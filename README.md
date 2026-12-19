# Commandos

Plays Commandos: Behind Enemy Lines, from the files of your own copy. It is
begun: it shows a mission, its soldiers walking their patrols and looking
about, and your men go where you send them. A guard who sees one follows him
with his eyes and does nothing more yet, so nothing can be won or lost.

| To | Do this |
|---|---|
| look around | the arrow keys, or the mouse at an edge |
| choose a man | click him or his face, or press its number from the left; 0 chooses nobody |
| choose several | drag round them with the right button |
| walk somewhere | click there; double-click to run |
| lie down, and crawl | C |
| stand up | S |
| see what a guard sees | Shift-click him, and again to stop |

Where a guard's view is bright he sees you even lying down; where it is faint,
only standing. It turns red while he watches someone.

```sh
dune exec bin/commandos.exe -- <the game's folder> --mission 0
```

The folder is the one the game is installed in, which holds `WARGAME.DIR` and
`DATOS`. The free demo of 1998 has two missions, 0 and 3, and shows their maps
alone, with nobody on them.
