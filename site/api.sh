#!/bin/sh
# public/api/: miso's API reference, as miso docs writes it.
#
# The miso tool carries the source of the miso it builds with
# (mhs-VERSION/miso-sources/), so this documents the same miso that
# miso build compiles apps against.  That source has a miso.cabal and no
# miso.yml, so one is written here: the library's modules with the native
# flag on, as the lynx template has it.  miso docs needs emcc the first
# time, to build its viewer.
set -eu
out=$PWD/public/api
tool=$(dirname "$(dirname "$(readlink -f "$(command -v miso)")")")
src=$(ls "$tool"/mhs-*/miso-sources/miso-*.tar.gz)
work=$PWD/.miso/api
rm -rf "$work"
mkdir -p "$work"
tar -xzf "$src" -C "$work"
cd "$work"/miso-*
# the modules of miso.cabal that need no flag but native
modules=$(awk '
  /c-sources:/ { exit }
  /exposed-modules:/ { on = 1; next }
  on && /^ +[A-Z][A-Za-z.]*$/ { print $1; next }
  { on = 0 }' miso.cabal | paste -sd, -)
cat > miso.yml <<EOF
name: miso
version: $(awk '/^version:/ { print $2 }' miso.cabal)
synopsis: $(sed -n 's/^synopsis: *//p' miso.cabal)
library:
  source-dirs: [src, ffi/mhs, ffi/jsstring]
  exposed-modules: [$modules]
  cpp-options: [-DNATIVE, -DMHS]
EOF
miso docs --out "$out"
