#!/usr/bin/env bash
# CI script to check that the config loads and byte-compiles without errors
# or warnings, with every package it sets up loaded; see check-config.el.
#
# That runs the configuration of every package, which reads and writes their
# state. So this works on a copy of the config, with an empty home directory
# and a clean environment, and leaves the real ones alone.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
mkdir "$WORK/home" "$WORK/emacs.d"

# The files Git tracks, and new ones it does not ignore.
git -C "$SCRIPT_DIR" ls-files -z --cached --others --exclude-standard |
    tar -C "$SCRIPT_DIR" --null --ignore-failed-read -T - -cf - |
    tar -C "$WORK/emacs.d" -xf -

echo "Checking that the config loads and compiles..."
env -i HOME="$WORK/home" PATH="$PATH" TERM=dumb LANG=C.UTF-8 \
    emacs --batch \
    --eval "(setq user-emacs-directory \"$WORK/emacs.d/\")" \
    --load "$WORK/emacs.d/check-config.el" </dev/null
