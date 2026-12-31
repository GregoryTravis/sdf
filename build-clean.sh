#!/bin/bash
# Deletes the extra Haskell compilers that were installed for sdf:
#   ~/.ghc-wasm     compiles the generator to WebAssembly, for android/build.sh
#   ~/.ghc-x86_64   Intel GHC, once used for the screensaver; no longer needed
# Leaves your normal GHC, stack, and everything already built alone.
#
#   ./build-clean.sh       shows what it would delete, and asks first
#   ./build-clean.sh -y    does not ask
set -euo pipefail

found=()
# Only accept a folder that has the compiler we expect in it.
check() { # folder, a file that must be inside it
  if [ -L "$1" ]; then echo "Skipping $1: it is a link"
  elif [ ! -e "$1" ]; then echo "Not there: $1"
  elif [ ! -e "$1/$2" ]; then echo "Skipping $1: it does not look like the compiler (no $2)"
  else
    echo "Found $(du -sh "$1" | cut -f1 | tr -d ' ') $1"
    found+=("$1")
  fi
}
check "${HOME:?}/.ghc-wasm" wasm32-wasi-ghc/bin/wasm32-wasi-ghc
check "${HOME:?}/.ghc-x86_64" bin/ghc

if [ ${#found[@]} -eq 0 ]; then echo "Nothing to delete."; exit 0; fi

if [ "${1:-}" != -y ]; then
  read -r -p "Delete ${found[*]}? [y/N] " answer || answer=
  case "$answer" in y|Y|yes) ;; *) echo "Nothing deleted."; exit 0 ;; esac
fi
for folder in "${found[@]}"; do
  rm -rf -- "$folder"
  echo "Deleted $folder"
done
