#!/bin/bash
NAME=libsdl2 VERSION=2.32.10 REVISION=11
SUMMARY="SDL 2, to build Games' native games with"
DESCRIPTION="The library their screen, sound and controls go through, static: \
each game is linked with it, and needs nothing of this package to run."
LICENSE="Zlib" COPYRIGHT="1997-2025 Sam Lantinga"
HOMEPAGE="https://www.libsdl.org"
. "$(dirname "$0")/../lib.sh"

# Static, as HaikuPorts has a libsdl2 of its own, which another would replace
# for every program on the computer.
#
# Our patch: OpenGL through the GL kit's BGLView, on the GPU where there is
# one, and SDL's software renderer where the processor would draw it; frames
# put straight into the screen, before the program draws the next; the
# display's modes in points, as air/OS's scaled windows are measured; and a
# window kept on the screen, its framebuffer never smaller than the screen. A
# window also closes on its own thread, as Haiku R1/beta6 can hang a program
# that closes it from another.
git apply "$REPO/packages/$NAME/haiku.patch"
cmake_library -DSDL_SHARED=OFF -DSDL_STATIC=ON -DSDL_STATIC_PIC=ON -DSDL_TEST=OFF \
	-DSDL_OPENGL=ON -DSDL_OPENGLES=OFF -DSDL_VULKAN=OFF
create_package
