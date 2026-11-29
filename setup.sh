#!/usr/bin/env bash
set -euo pipefail
pkgs=$(cat deps.txt | tr '\n' ' ')
cabal install --lib --package-env . $pkgs
