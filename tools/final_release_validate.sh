#!/usr/bin/env sh
set -eu
ROOT="${1:-$(pwd)}"
Rscript "$ROOT/tools/final_release_validate.R" "$ROOT"
