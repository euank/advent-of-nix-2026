#!/usr/bin/env bash

set -eu
set -o pipefail

die () {
  1>&2 echo "$@"
  exit 1
}

# we need more stack
ulimit -s unlimited

mkdir -p inputs

if ! [[ -f  "./inputs/day$1" ]]; then
  # we need input
  aoc --version || die "The 'aoc' cli must be installed https://github.com/scarvalhojr/aoc-cli"
  aoc download -y 2026 -I -d "$1" -i "./inputs/day$1"
fi

# impure for access to ./inputs
nix eval --extra-experimental-features "flakes nix-command pipe-operators" --impure --max-call-depth 2147483648 ".#day$1"
