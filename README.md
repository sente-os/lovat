# Commandos

Plays Commandos: Behind Enemy Lines, from the files of your own copy. It is
begun: it shows a mission, its soldiers walking their patrols, and your men go
where you send them. Nobody sees them yet, so nothing can be won or lost.

| To | Do this |
|---|---|
| look around | the arrow keys, or the mouse at an edge |
| choose a man | click him, or press his number; 0 chooses nobody |
| choose several | drag round them with the right button |
| walk somewhere | click there; double-click to run |
| lie down, and crawl | C |
| stand up | S |

```sh
dune exec bin/commandos.exe -- <the game's folder> --mission 0
```

The folder is the one the game is installed in, which holds `WARGAME.DIR` and
`DATOS`. The free demo of 1998 has two missions, 0 and 3, and shows their maps
alone, with nobody on them.
