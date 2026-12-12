#!/usr/bin/env bash
# Build the static assets (Tailwind CSS + javascript) into an output directory.
# Run inside `nix develop` (needs node and static/src/node_modules).
#
#   ./build-css.sh [OUTDIR]   # default OUTDIR = static/out
#
# Produces:
#   OUTDIR/css/styles.css
#   OUTDIR/js/*
set -euo pipefail

cd "$(dirname "$0")/src"
out="${1:-$(cd .. && pwd)/out}"

mkdir -p "$out/css" "$out/js"

# tailwind.config.js scans ../../frontend/**/*.hs to purge unused classes.
npx postcss css/styles.css -o "$out/css/styles.css"

cp --no-preserve=mode js/* "$out/js/"

echo "static assets built into $out"
