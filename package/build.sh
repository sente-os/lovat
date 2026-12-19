#!/bin/bash
NAME=commandos VERSION=0.1.0 REVISION=1
SUMMARY="An engine for Commandos: Behind Enemy Lines"
DESCRIPTION="Plays Commandos: Behind Enemy Lines, with its training, films and \
saved games, from the files of an installed copy: in a window or full screen. A \
game of Games', which starts it with the files it copied into its own folder."
CATEGORIES="games"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from a repository of packages, which has lib.sh: this folder is its
# packages/commandos, and this repository its src/commandos.
#
# Built on Linux, where no pkg-config knows of Haiku's libraries, it takes SDL
# from what that has for it: a static library, part of which is in C++.
if [ -n "${TARGET:-}" ]; then
	develop=/sysroot$PREFIX/develop
	export SDL2_CFLAGS="-I$develop/headers -I$develop/headers/SDL2"
	SDL2_LIBS="-L$develop/lib $(sed -n 's/^Libs\(.private\)\{0,1\}://p' \
		"$develop/lib/pkgconfig/sdl2.pc" | sed 's/-L[^ ]*//g; s/-Wl,-rpath[^ ]*//g' | tr '\n' ' ') -lstdc++"
	export SDL2_LIBS
fi

# Where Games looks for its native games: it is in no menu of its own.
PROGRAM=data/Games/games/commandos/Commandos
ocaml_program bin/commandos.exe $PROGRAM Commandos.rdef Icon.rdef

# SDL 2 is within it where its library is static, and a package where it isn't.
if objdump -p "$STAGE$PREFIX/$PROGRAM" | grep -q 'NEEDED.*SDL2'; then
	create_package games libsdl2
else
	create_package games
fi
