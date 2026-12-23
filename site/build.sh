#!/bin/sh
# The website, in site/public/: the pages (app/, rendered by miso run, with
# the code samples of samples/), static/, and miso's API reference in
# public/api/ (api.sh).  Needs the miso CLI, a C compiler and emcc; then
# `miso serve` in site/ serves it.
set -eu
cd "$(dirname "$0")"
rm -rf public
mkdir -p public
cp -R static/. public/
miso run
./api.sh
